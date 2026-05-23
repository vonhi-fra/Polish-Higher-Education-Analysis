.libPaths("~/R/library")
library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)

norm_r  <- function(x) str_squish(as.character(x))
cap1    <- function(x) ifelse(is.na(x)|x=="", x,
                               paste0(toupper(substr(x,1,1)), substr(x,2,nchar(x))))

# -------------------------------------------------------
# 1. Pobieranie instytucji z RAD-on API
# -------------------------------------------------------
cat("Pobieram instytucje z RAD-on API...\n")

base_url  <- "https://radon.nauka.gov.pl/opendata/polon/institutions"
page_size <- 100

fetch_page <- function(token = NULL) {
  q <- list(resultNumbers = page_size)
  if (!is.null(token)) q$token <- token
  resp <- GET(base_url, query = q)
  stop_for_status(resp)
  content(resp, as = "text", encoding = "UTF-8") |>
    fromJSON(flatten = TRUE)
}

first   <- fetch_page()
max_n   <- first[["pagination"]][["maxCount"]]
pages   <- max(1, ceiling(max_n / page_size))
results <- list(first[["results"]])
token   <- first[["pagination"]][["token"]]

cat(sprintf("  Stron do pobrania: %d (max %d rekordów)\n", pages, max_n))

pb <- txtProgressBar(min=1, max=pages, style=3)
for (i in seq_len(pages - 1)) {
  p     <- fetch_page(token)
  token <- p[["pagination"]][["token"]]
  results[[i + 1]] <- p[["results"]]
  setTxtProgressBar(pb, i + 1)
}
close(pb)

inst_raw <- bind_rows(results)
cat(sprintf("\nPobrano %d instytucji. Kolumny:\n", nrow(inst_raw)))
print(names(inst_raw))

# -------------------------------------------------------
# 2. Wyciąganie województwa (API zwraca nested addresses)
# -------------------------------------------------------
woj_col <- intersect(
  c("voivodeship", "addresses.voivodeship",
    "addresses[[1]]$voivodeship", "headquartersVoivodeship"),
  names(inst_raw)
)

if (length(woj_col) > 0) {
  inst_map <- inst_raw %>%
    transmute(instytucja_id    = norm_r(institutionUuid),
              nazwa_instytucji = norm_r(name),
              wojewodztwo      = norm_r(.data[[woj_col[1]]]),
              woj_label        = cap1(norm_r(.data[[woj_col[1]]])))
} else if ("addresses" %in% names(inst_raw) && is.list(inst_raw$addresses)) {
  # addresses jest list-column: wyciągnij voivodeship z pierwszego elementu
  inst_map <- inst_raw %>%
    mutate(
      instytucja_id    = norm_r(institutionUuid),
      nazwa_instytucji = norm_r(name),
      wojewodztwo = map_chr(addresses, function(a) {
        if (is.null(a) || !is.data.frame(a) || nrow(a)==0) return(NA_character_)
        v <- a[["voivodeship"]]
        if (is.null(v) || length(v)==0) return(NA_character_)
        norm_r(v[[1]])
      }),
      woj_label = cap1(wojewodztwo)
    ) %>%
    select(instytucja_id, nazwa_instytucji, wojewodztwo, woj_label)
} else {
  stop("Nie znaleziono kolumny z województwem w danych API. Kolumny dostępne:\n",
       paste(names(inst_raw), collapse=", "))
}

inst_map <- inst_map %>%
  filter(!is.na(instytucja_id), instytucja_id != "") %>%
  distinct(instytucja_id, .keep_all = TRUE)

cat(sprintf("\nTabela instytucji: %d wierszy\n", nrow(inst_map)))
cat(sprintf("Instytucje z województwem: %d\n",
            sum(!is.na(inst_map$wojewodztwo) & inst_map$wojewodztwo != "")))

# -------------------------------------------------------
# 3. Dane z employees.rds – pracownicy i dyscypliny per instytucja
# -------------------------------------------------------
cat("\nWczytuję employees.rds...\n")
df <- readRDS("employees.rds")

pracownicy <- df %>%
  mutate(row_id = row_number()) %>%
  unnest(employments, names_sep = "_work") %>%
  filter(employments_workbasicPlaceOfWork == "Tak") %>%
  transmute(
    id_prac       = id,
    instytucja_id = norm_r(employments_workemployingInstitutionUuid),
    dyscyplina1   = norm_r(employments_workdeclaredDisciplines.firstDisciplineName),
    dyscyplina2   = norm_r(employments_workdeclaredDisciplines.secondDisciplineName)
  ) %>%
  filter(!is.na(instytucja_id), instytucja_id != "")

# n_pracownicy i n_dyscyplin per instytucja
disc_long <- pracownicy %>%
  select(id_prac, instytucja_id, dyscyplina1, dyscyplina2) %>%
  pivot_longer(c(dyscyplina1, dyscyplina2), values_to = "dyscyplina") %>%
  select(-name) %>%
  filter(!is.na(dyscyplina), dyscyplina != "")

per_inst <- pracownicy %>%
  distinct(id_prac, instytucja_id) %>%
  count(instytucja_id, name = "n_pracownicy") %>%
  left_join(
    disc_long %>%
      distinct(instytucja_id, dyscyplina) %>%
      count(instytucja_id, name = "n_dyscyplin"),
    by = "instytucja_id"
  ) %>%
  mutate(n_dyscyplin = coalesce(n_dyscyplin, 0L))

cat(sprintf("Instytucje w employees.rds: %d\n", nrow(per_inst)))

# -------------------------------------------------------
# 4. Łączenie i zapis
# -------------------------------------------------------
profile_inst <- inst_map %>%
  inner_join(per_inst, by = "instytucja_id") %>%
  filter(!is.na(wojewodztwo), wojewodztwo != "") %>%
  arrange(woj_label, desc(n_pracownicy))

cat(sprintf("\nGotowe: %d instytucji w %d województwach\n",
            nrow(profile_inst),
            n_distinct(profile_inst$woj_label)))

saveRDS(profile_inst, "profile_inst.rds")
cat("Zapisano: profile_inst.rds\n")
print(head(profile_inst, 10))
