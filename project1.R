# Project 1: download POL-ON staff data and draw two static plots from the poster
# (degrees and titles by discipline, years in which they were granted).

library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)
library(ggplot2)
library(viridis)
library(scales)

# The download is about 1,500 requests of 100 records each, so the result
# is stored in data/employees.rds and this step is skipped when it exists.
if (!file.exists("data/employees.rds")) {
  url <- "https://radon.nauka.gov.pl/opendata/polon/employees"

  req <- GET(url) %>%
    content(as = "text", encoding = "UTF-8") %>%
    fromJSON()
  pages <- ceiling(req$pagination$maxCount / 100)
  datalist <- list()
  token <- NULL
  pb <- txtProgressBar(min = 0, max = pages, initial = 0)

  for (i in 1:pages) {
    response <- GET(url, query = list(resultNumbers = 100, token = token)) %>%
      content(as = "text", encoding = "UTF-8") %>%
      fromJSON(flatten = TRUE)

    token <- response$pagination$token
    datalist[[i]] <- response$results
    setTxtProgressBar(pb, i)
  }
  close(pb)

  saveRDS(bind_rows(datalist), "data/employees.rds")
}

df <- readRDS("data/employees.rds")

persons <- df %>%
  select(
    employee_id = id,
    professionalTitles,
    employeeInInstitutionUuids,
    employments,
    academicDegrees,
    academicTitles
  )

long_df <- persons %>%
  unnest(professionalTitles,          names_sep = "_pt") %>%
  unnest(employeeInInstitutionUuids,   names_sep = "_emp") %>%
  unnest(employments,                 names_sep = "_work") %>%
  unnest(academicDegrees,  keep_empty = TRUE, names_sep = "_deg") %>%
  unnest(academicTitles,   keep_empty = TRUE, names_sep = "_title")

PROFESOR_CODES <- c(1L, 2L)

final_df <- long_df %>%
  filter(employments_workbasicPlaceOfWork == "Tak") %>%
  transmute(
    employee_id,
    institution_name     = employments_workemployingInstitutionName,
    institution_id       = employments_workemployingInstitutionUuid,
    academic_degree      = academicDegrees_degacademicDegreeName,
    academic_degree_year = academicDegrees_deggrantingYear,
    professional_title   = professionalTitles_ptprofessionalTitleName,
    course_name          = professionalTitles_ptcourseName,
    discipline           = employments_workdeclaredDisciplines.firstDisciplineName,
    prof_title_name      = academicTitles_titleacademicTitleName,
    prof_title_code      = academicTitles_titleacademicTitleCode,
    prof_granting_year   = academicTitles_titlegrantingYear,
    is_profesor          = coalesce(
      academicTitles_titleacademicTitleCode %in% PROFESOR_CODES, FALSE
    )
  ) %>%
  distinct()

# Heatmap: degree or title across the 20 largest disciplines

heat_data <- final_df %>%
  mutate(degree_cat = case_when(
    is_profesor ~ "Profesor",
    academic_degree %in% c("Doktor habilitowany", "Doktor habilitowany sztuki") ~ "Doktor hab.",
    academic_degree %in% c("Doktor", "Doktor sztuki") ~ "Doktor"
  )) %>%
  filter(!is.na(degree_cat), !is.na(discipline)) %>%
  count(discipline, degree_cat) %>%
  filter(discipline %in% (final_df %>% count(discipline, sort = TRUE) %>% slice_head(n = 20) %>% pull(discipline))) %>%
  mutate(
    degree_cat = factor(degree_cat, levels = c("Profesor", "Doktor hab.", "Doktor")),
    discipline_short = str_wrap(discipline, 32),
    n_bin = cut(n, breaks = c(50, 200, 500, 1000, 2000, 5000, Inf),
                labels = c("51–200", "201–500", "501–1 000", "1 001–2 000", "2 001–5 000", "5 001+"))
  )

cols <- setNames(viridis(6, option = "mako", begin = 0.12, end = 0.92),
                 c("51–200", "201–500", "501–1 000", "1 001–2 000", "2 001–5 000", "5 001+"))

p_heat <- ggplot(heat_data, aes(degree_cat, fct_reorder(discipline_short, n, sum), fill = n_bin)) +
  geom_tile() +
  geom_text(aes(label = number(n)), color = "white") +
  scale_fill_manual(values = cols, guide = guide_legend(reverse = TRUE)) +
  scale_x_discrete(position = "top") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(color = "white"),
    legend.text = element_text(color = "white"),
    legend.title = element_text(color = "white"),
    plot.background = element_blank(),
    legend.background = element_blank(),
    plot.title = element_text(color = "white"),
    plot.subtitle = element_text(color = "white")
  ) +
  labs(title = "Stopnie i tytuły naukowe w top 20 dyscyplinach",
       subtitle = "Według liczby pracowników", fill = "Przedziały:")

ggsave("heatmap.png", plot = p_heat, bg = "transparent", width = 10, height = 7)

# Years in which degrees and titles were granted

density_df <- bind_rows(
  final_df %>%
    filter(academic_degree %in% c("Doktor", "Doktor sztuki", "Doktor habilitowany", "Doktor habilitowany sztuki"),
           !is.na(academic_degree_year)) %>%
    transmute(employee_id, degree_cat = "Doktor", rok = as.integer(academic_degree_year)),

  final_df %>%
    filter(academic_degree %in% c("Kwalifikacje I stopnia", "Kwalifikacje II stopnia"),
           !is.na(academic_degree_year)) %>%
    transmute(employee_id, degree_cat = "Kwalifikacje niższe", rok = as.integer(academic_degree_year)),

  final_df %>%
    filter(is_profesor, !is.na(prof_granting_year)) %>%
    transmute(employee_id, degree_cat = "Profesor", rok = as.integer(prof_granting_year))
) %>%
  distinct() %>%
  filter(rok >= 1960, rok <= 2025) %>%
  mutate(degree_cat = factor(degree_cat, levels = c("Profesor", "Doktor", "Kwalifikacje niższe")))

pal <- c("Profesor" = "purple", "Doktor" = "violet", "Kwalifikacje niższe" = "lavender")

p_density <- ggplot(density_df, aes(rok, fill = degree_cat, color = degree_cat)) +
  geom_density(alpha = 0.4) +
  scale_fill_manual(values = pal, name = "Stopień/Tytuł naukowy:") +
  scale_color_manual(values = pal, name = "Stopień/Tytuł naukowy:") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(color = "white"),
    legend.text = element_text(color = "white"),
    legend.title = element_text(color = "white"),
    legend.background = element_blank(),
    plot.background = element_blank(),
    plot.title = element_text(color = "white"),
    plot.subtitle = element_text(color = "white")
  ) +
  labs(
    title = "Rozkład lat nadania tytułów i stopni naukowych",
    subtitle = "wśród pracowników naukowych"
  )

ggsave("density.png", plot = p_density, bg = "transparent", width = 10, height = 7)
