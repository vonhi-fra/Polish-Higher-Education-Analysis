knitr::opts_chunk$set(warning = FALSE, message = FALSE) 
library(httr)
library(dplyr)
library(jsonlite)
library(utils)
library(purrr)
library(rjson)
library(ggplot2)
library(tidyr)
library(stringr)
library(ggtext)
library(forcats)
library(viridis)
library(scales)

req <-
  httr::GET( url = "https://radon.nauka.gov.pl/opendata/polon/employees", 
             query = list()) %>% 
  httr::content(as = "text", encoding="UTF-8") %>% 
  rjson::fromJSON()
maxCount <- req[["pagination"]][["maxCount"]]
pages <- round(maxCount / 100,0)
datalist = list()
token <- NULL
pb = txtProgressBar(min = 0, max = pages, initial = 0) 

for(i in 1:pages){
  
  response <- httr::GET( url = "https://radon.nauka.gov.pl/opendata/polon/employees",
                         query = list(resultNumbers = 100,
                                      token = token)) %>% 
    httr::content(as = "text",
                  encoding="UTF-8") %>% 
    jsonlite::fromJSON(flatten = TRUE)
  
  token <- response[["pagination"]][["token"]]
  datalist[[i]] <- response[["results"]]
  
  setTxtProgressBar(pb,i)
  
}
close(pb)

df <- readRDS("C:/Users/Franciszek/Downloads/employees.rds")



persons <- df %>%
  mutate(
    full_name = str_squish(paste(
      personalData.firstName,
      personalData.middleName,
      personalData.lastName
    ))
  ) %>%
  select(
    employee_id = id,
    full_name,
    professionalTitles,
    employeeInInstitutionUuids,
    employments,
    academicDegrees,
    academicTitles
  )

long_df <- persons %>%
  mutate(row_id = row_number()) %>%
  unnest(professionalTitles,          names_sep = "_pt") %>%
  unnest(employeeInInstitutionUuids,   names_sep = "_emp") %>%
  unnest(employments,                 names_sep = "_work") %>%
  unnest(academicDegrees,  keep_empty = TRUE, names_sep = "_deg") %>%
  unnest(academicTitles,   keep_empty = TRUE, names_sep = "_title")

PROFESOR_CODES <- c(1L, 2L)

final_df <- long_df %>%
  filter(employments_workbasicPlaceOfWork == "Tak") %>%
  transmute(
    full_name,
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

heat_data <- final_df %>%
  mutate(degree_cat = case_when(
    is_profesor ~ "Profesor",
    academic_degree %in% c("Doktor habilitowany", "Doktor habilitowany sztuki") ~ "Doktor hab.",
    academic_degree %in% c("Doktor", "Doktor sztuki") ~ "Doktor"
  )) %>%
  filter(!is.na(degree_cat), !is.na(discipline)) %>%
  count(discipline, degree_cat) %>%
  filter(discipline %in% (final_df %>% count(discipline, sort = TRUE) %>% slice_head(n=20) %>% pull(discipline))) %>%
  mutate(
    degree_cat = factor(degree_cat, levels = c("Profesor","Doktor hab.","Doktor")),
    discipline_short = str_wrap(discipline, 32),
    n_bin = cut(n, breaks = c(50,200,500,1000,2000,5000,Inf),
                labels = c("51–200","201–500","501–1 000","1 001–2 000","2 001–5 000","5 001+"))
  )

cols <- setNames(viridis(6, option="mako", begin=0.12, end=0.92),
                 c("51–200","201–500","501–1 000","1 001–2 000","2 001–5 000","5 001+"))

# Wykres
ggplot(heat_data, aes(degree_cat, fct_reorder(discipline_short, n, sum), fill = n_bin)) +
  geom_tile() +
  geom_text(aes(label = number(n)), color="white") +
  scale_fill_manual(values = cols, guide = guide_legend(reverse = TRUE)) +
  scale_x_discrete(position="top") +
  theme_minimal() +
  theme(
    panel.grid=element_blank(),
    axis.title=element_blank(),
    axis.text=element_text(color="white"),
    legend.text=element_text(color="white"),
    legend.title=element_text(color="white"),
    plot.background=element_blank(),
    legend.background=element_blank(),
    plot.title=element_text(color="white"),
    plot.subtitle=element_text(color="white"),
    plot.caption=element_text(color="white")
  ) +
  labs(title="Stopnie i tytuły naukowe w top 20 dyscyplinach",
       subtitle="Według liczby pracowników", fill = "Przedziały:") -> X
X

ggsave("heat_final9.png", plot = X, bg = "transparent", width = 10, height = 7)
?number













density_df <- bind_rows(
  final_df %>%
    filter(academic_degree %in% c("Doktor","Doktor sztuki","Doktor habilitowany","Doktor habilitowany sztuki"),
           !is.na(academic_degree_year)) %>%
    transmute(employee_id, degree_cat="Doktor", rok=as.integer(academic_degree_year)),
  
  final_df %>%
    filter(academic_degree %in% c("Kwalifikacje I stopnia","Kwalifikacje II stopnia"),
           !is.na(academic_degree_year)) %>%
    transmute(employee_id, degree_cat="Kwalifikacje niższe", rok=as.integer(academic_degree_year)),
  
  final_df %>%
    filter(is_profesor, !is.na(prof_granting_year)) %>%
    transmute(employee_id, degree_cat="Profesor", rok=as.integer(prof_granting_year))
) %>%
  distinct() %>%
  filter(rok >= 1960, rok <= 2025) %>%
  mutate(degree_cat = factor(degree_cat, levels=c("Profesor","Doktor","Kwalifikacje niższe")))

pal <- c("Profesor"="purple","Doktor"="violet","Kwalifikacje niższe"="lavender")

ggplot(density_df, aes(rok, fill=degree_cat, color=degree_cat)) +
  geom_density(alpha=0.4) +
  scale_fill_manual(values=pal, name = "Stopień/Tytuł naukowy:") +
  scale_color_manual(values=pal, name = "Stopień/Tytuł naukowy:") +
  theme_minimal() +
  theme(
    panel.grid=element_blank(),
    axis.title=element_blank(),
    axis.text=element_text(color="white"),
    legend.text=element_text(color="white"),
    legend.title=element_text(color="white"),
    legend.background=element_blank(),
    plot.background=element_blank(),
    plot.title=element_text(color="white"),
    plot.subtitle=element_text(color="white"),
    plot.caption=element_text(color="white")
  ) +
  labs(
    title="Rozkład lat nadania tytułów i stopni naukowych",
    subtitle = "wśród pracowników naukowych"
  ) -> X

X

ggsave("density_finalnga.png", plot = X, bg = "transparent", width = 10, height = 7)
