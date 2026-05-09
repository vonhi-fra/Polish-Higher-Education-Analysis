# ============================================================
# Pracownicy Nauki w Polsce – Shiny App
# Projekt 2: Interaktywna eksploracja danych (WDED 2026L)
# ============================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(plotly)
library(viridis)
library(scales)
library(forcats)
library(DT)
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "stringr",
                   "ggplot2", "plotly", "viridis", "scales", "forcats", "DT"))
# ============================================================
# ŁADOWANIE I PRZETWARZANIE DANYCH
# ============================================================

# Ścieżka do pliku danych (katalog nadrzędny względem app.R)
DATA_PATH <- "../employees.rds"
if (!file.exists(DATA_PATH)) {
  DATA_PATH <- "employees.rds"
}

df <- readRDS(DATA_PATH)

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
  unnest(professionalTitles,        names_sep = "_pt") %>%
  unnest(employeeInInstitutionUuids, names_sep = "_emp") %>%
  unnest(employments,               names_sep = "_work") %>%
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

# Dane do wykresu gęstości (przetwarzane raz)
density_df_base <- bind_rows(
  final_df %>%
    filter(
      academic_degree %in% c("Doktor", "Doktor sztuki",
                             "Doktor habilitowany", "Doktor habilitowany sztuki"),
      !is.na(academic_degree_year)
    ) %>%
    transmute(employee_id, degree_cat = "Doktor", rok = as.integer(academic_degree_year)),

  final_df %>%
    filter(
      academic_degree %in% c("Kwalifikacje I stopnia", "Kwalifikacje II stopnia"),
      !is.na(academic_degree_year)
    ) %>%
    transmute(employee_id, degree_cat = "Kwalifikacje niższe", rok = as.integer(academic_degree_year)),

  final_df %>%
    filter(is_profesor, !is.na(prof_granting_year)) %>%
    transmute(employee_id, degree_cat = "Profesor", rok = as.integer(prof_granting_year))
) %>%
  distinct() %>%
  filter(rok >= 1960, rok <= 2025) %>%
  mutate(degree_cat = factor(degree_cat, levels = c("Profesor", "Doktor", "Kwalifikacje niższe")))

# Top 30 dyscyplin (do suwaka mapy ciepła)
all_top_disciplines <- final_df %>%
  count(discipline, sort = TRUE) %>%
  filter(!is.na(discipline)) %>%
  slice_head(n = 30) %>%
  pull(discipline)

# Paleta kolorów (fioletowa, spójna z poprzednim projektem)
DEGREE_PAL <- c(
  "Profesor"           = "#9b59b6",
  "Doktor"             = "#b39ddb",
  "Kwalifikacje niższe" = "#e8daef"
)

DARK_BG  <- "#1e1e2e"
CARD_BG  <- "#2a2a3e"
TEXT_COL <- "#cdd6f4"

# ============================================================
# UI
# ============================================================

ui <- page_navbar(
  title = tags$span(
    tags$b("Pracownicy Nauki w Polsce"),
    tags$small(" | POLON 2026", style = "color: #a78bfa; font-size: 0.75em;")
  ),
  theme = bs_theme(
    bootswatch  = "darkly",
    primary     = "#7c3aed",
    secondary   = "#a78bfa",
    base_font   = font_google("Inter")
  ),
  bg = DARK_BG,

  # ── Zakładka 1: Mapa Ciepła ─────────────────────────────
  nav_panel(
    title = tagList(icon("th"), " Mapa ciepła"),
    layout_sidebar(
      sidebar = sidebar(
        bg = CARD_BG,
        title = tags$b("Ustawienia"),
        sliderInput(
          "n_disciplines",
          "Liczba top dyscyplin:",
          min = 5, max = 30, value = 20, step = 1
        ),
        hr(style = "border-color: #444;"),
        tags$p(
          "Wykres pokazuje, ile pracowników z danym stopniem lub tytułem naukowym",
          " jest zatrudnionych w poszczególnych dyscyplinach. Im ciemniejszy kolor,",
          " tym większa liczba pracowników.",
          style = "font-size: 0.82rem; color: #aaa; line-height: 1.5;"
        )
      ),
      card(
        full_screen = TRUE,
        card_header(
          tagList(icon("fire"), " Stopnie i tytuły naukowe według dyscypliny")
        ),
        card_body(
          plotlyOutput("heatmap_plot", height = "580px")
        )
      )
    )
  ),

  # ── Zakładka 2: Rozkład Czasowy ─────────────────────────
  nav_panel(
    title = tagList(icon("chart-area"), " Rozkład czasowy"),
    layout_sidebar(
      sidebar = sidebar(
        bg = CARD_BG,
        title = tags$b("Ustawienia"),
        sliderInput(
          "year_range",
          "Zakres lat:",
          min = 1960, max = 2025,
          value = c(1975, 2025),
          sep = ""
        ),
        checkboxGroupInput(
          "degree_types",
          "Typy stopni / tytułów:",
          choices  = c("Profesor", "Doktor", "Kwalifikacje niższe"),
          selected = c("Profesor", "Doktor", "Kwalifikacje niższe")
        ),
        hr(style = "border-color: #444;"),
        tags$p(
          "Gęstość rozkładu lat, w których pracownicy uzyskali swoje tytuły i stopnie.",
          " Możesz zawęzić przedział lat i wybrać interesujące kategorie.",
          style = "font-size: 0.82rem; color: #aaa; line-height: 1.5;"
        )
      ),
      layout_columns(
        col_widths = c(12),
        card(
          full_screen = TRUE,
          card_header(
            tagList(icon("wave-square"), " Rozkład lat nadania tytułów i stopni naukowych")
          ),
          card_body(
            plotlyOutput("density_plot", height = "380px")
          )
        ),
        card(
          card_header(
            tagList(icon("bar-chart"), " Histogram liczby nadań w wybranym przedziale")
          ),
          card_body(
            plotlyOutput("hist_plot", height = "280px")
          )
        )
      )
    )
  ),

  # ── Zakładka 3: Top Instytucje ──────────────────────────
  nav_panel(
    title = tagList(icon("university"), " Top instytucje"),
    layout_sidebar(
      sidebar = sidebar(
        bg = CARD_BG,
        title = tags$b("Ustawienia"),
        sliderInput(
          "n_institutions",
          "Liczba instytucji:",
          min = 5, max = 30, value = 15, step = 1
        ),
        selectInput(
          "inst_degree_filter",
          "Filtruj według stopnia:",
          choices = c(
            "Wszyscy pracownicy" = "all",
            "Profesorowie"       = "prof",
            "Doktorzy hab."      = "dr_hab",
            "Doktorzy"           = "dr"
          ),
          selected = "all"
        ),
        hr(style = "border-color: #444;"),
        tags$p(
          "Ranking polskich instytucji naukowych według liczby zatrudnionych pracowników",
          " w wybranej kategorii stopnia/tytułu.",
          style = "font-size: 0.82rem; color: #aaa; line-height: 1.5;"
        )
      ),
      layout_columns(
        col_widths = c(12, 12),
        card(
          full_screen = TRUE,
          card_header(
            tagList(icon("ranking-star"), " Ranking instytucji")
          ),
          card_body(
            plotlyOutput("institutions_plot", height = "540px")
          )
        ),
        card(
          card_header(
            tagList(icon("table"), " Tabela danych")
          ),
          card_body(
            DTOutput("institutions_table")
          )
        )
      )
    )
  ),

  # ── Zakładka 4: O projekcie ─────────────────────────────
  nav_panel(
    title = tagList(icon("circle-info"), " O projekcie"),
    card(
      card_header(tagList(icon("database"), " Pracownicy Nauki w Polsce — opis projektu")),
      card_body(
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("Źródło danych"),
            card_body(
              tags$p("Dane pobrano z rejestru POLON – Systemu Informacji o Nauce i Szkolnictwie Wyższym."),
              tags$p("API: ",
                tags$a("radon.nauka.gov.pl/opendata/polon/employees",
                       href = "https://radon.nauka.gov.pl/opendata/polon/employees",
                       target = "_blank", style = "color: #a78bfa;")),
              tags$p(
                "Zbiór obejmuje pracowników zarejestrowanych w POLON, ",
                "którzy zadeklarowali daną instytucję jako główne miejsce pracy."
              )
            )
          ),
          card(
            card_header("Zawartość aplikacji"),
            card_body(
              tags$ul(
                style = "line-height: 2;",
                tags$li(tags$b("Mapa ciepła"),
                        " – interaktywna macierz stopień × dyscyplina, ",
                        "liczba pracowników w top N dyscyplinach."),
                tags$li(tags$b("Rozkład czasowy"),
                        " – krzywe gęstości i histogram lat nadania ",
                        "stopni i tytułów naukowych."),
                tags$li(tags$b("Top instytucje"),
                        " – ranking i tabela instytucji według liczby ",
                        "zatrudnionych w wybranej kategorii.")
              )
            )
          )
        ),
        card(
          card_header("Statystyki zbioru danych"),
          card_body(
            layout_columns(
              col_widths = c(3, 3, 3, 3),
              value_box(
                title = "Pracownicy",
                value = scales::number(n_distinct(final_df$employee_id)),
                showcase = icon("users"),
                theme = "primary"
              ),
              value_box(
                title = "Instytucje",
                value = scales::number(n_distinct(final_df$institution_name, na.rm = TRUE)),
                showcase = icon("building-columns"),
                theme = "secondary"
              ),
              value_box(
                title = "Dyscypliny",
                value = scales::number(n_distinct(final_df$discipline, na.rm = TRUE)),
                showcase = icon("flask"),
                theme = value_box_theme(bg = "#4c1d95", fg = "#ede9fe")
              ),
              value_box(
                title = "Profesorów",
                value = scales::number(
                  final_df %>% filter(is_profesor) %>% distinct(employee_id) %>% nrow()
                ),
                showcase = icon("graduation-cap"),
                theme = value_box_theme(bg = "#1e3a5f", fg = "#bfdbfe")
              )
            )
          )
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(tags$small("Dane: POLON API", style = "color: #666; padding-right: 1rem;"))
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {

  # ── Reaktywne dane: mapa ciepła ────────────────────────
  heat_data <- reactive({
    top_disc <- all_top_disciplines[seq_len(input$n_disciplines)]

    final_df %>%
      mutate(degree_cat = case_when(
        is_profesor ~ "Profesor",
        academic_degree %in% c("Doktor habilitowany", "Doktor habilitowany sztuki") ~ "Doktor hab.",
        academic_degree %in% c("Doktor", "Doktor sztuki") ~ "Doktor"
      )) %>%
      filter(!is.na(degree_cat), !is.na(discipline), discipline %in% top_disc) %>%
      count(discipline, degree_cat) %>%
      mutate(
        degree_cat       = factor(degree_cat, levels = c("Profesor", "Doktor hab.", "Doktor")),
        discipline_short = str_wrap(discipline, width = 35)
      )
  })

  # ── Reaktywne dane: gęstość / histogram ────────────────
  density_data <- reactive({
    req(length(input$degree_types) > 0)
    density_df_base %>%
      filter(
        rok >= input$year_range[1],
        rok <= input$year_range[2],
        as.character(degree_cat) %in% input$degree_types
      )
  })

  # ── Reaktywne dane: instytucje ──────────────────────────
  inst_data <- reactive({
    tmp <- final_df
    if (input$inst_degree_filter == "prof") {
      tmp <- tmp %>% filter(is_profesor)
    } else if (input$inst_degree_filter == "dr_hab") {
      tmp <- tmp %>% filter(
        academic_degree %in% c("Doktor habilitowany", "Doktor habilitowany sztuki")
      )
    } else if (input$inst_degree_filter == "dr") {
      tmp <- tmp %>% filter(
        academic_degree %in% c("Doktor", "Doktor sztuki")
      )
    }
    tmp %>%
      filter(!is.na(institution_name)) %>%
      count(institution_name, sort = TRUE) %>%
      slice_head(n = input$n_institutions) %>%
      mutate(institution_short = str_trunc(institution_name, 55))
  })

  # ── Wykres: mapa ciepła ─────────────────────────────────
  output$heatmap_plot <- renderPlotly({
    data <- heat_data()
    validate(need(nrow(data) > 0, "Brak danych dla wybranych ustawień."))

    disc_order <- data %>%
      group_by(discipline_short) %>%
      summarise(total = sum(n), .groups = "drop") %>%
      arrange(total) %>%
      pull(discipline_short)

    data <- data %>%
      mutate(discipline_short = factor(discipline_short, levels = disc_order))

    p <- ggplot(data, aes(
      x    = degree_cat,
      y    = discipline_short,
      fill = n,
      text = paste0(
        "<b>", discipline, "</b><br>",
        "Stopień: ", degree_cat, "<br>",
        "Liczba pracowników: ", number(n)
      )
    )) +
      geom_tile(color = DARK_BG, linewidth = 0.5) +
      geom_text(aes(label = number(n)), color = "white", size = 2.8, fontface = "bold") +
      scale_fill_viridis_c(option = "mako", begin = 0.12, end = 0.92, name = "Liczba") +
      scale_x_discrete(position = "top") +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid        = element_blank(),
        axis.title        = element_blank(),
        axis.text         = element_text(color = TEXT_COL),
        legend.text       = element_text(color = TEXT_COL),
        legend.title      = element_text(color = TEXT_COL),
        plot.background   = element_rect(fill = CARD_BG,  color = NA),
        panel.background  = element_rect(fill = CARD_BG,  color = NA),
        legend.background = element_blank()
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = CARD_BG,
        plot_bgcolor  = CARD_BG,
        font          = list(color = TEXT_COL),
        xaxis         = list(side = "top")
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ── Wykres: gęstość ─────────────────────────────────────
  output$density_plot <- renderPlotly({
    data <- density_data()
    validate(need(nrow(data) > 0, "Brak danych dla wybranych ustawień."))

    p <- ggplot(data, aes(rok, fill = degree_cat, color = degree_cat)) +
      geom_density(alpha = 0.45, linewidth = 0.8) +
      scale_fill_manual(values  = DEGREE_PAL, name = "Stopień / Tytuł:") +
      scale_color_manual(values = DEGREE_PAL, name = "Stopień / Tytuł:") +
      scale_x_continuous(
        breaks = seq(1960, 2025, by = 5),
        limits = c(input$year_range[1] - 1, input$year_range[2] + 1)
      ) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.major.x = element_line(color = "#444", linewidth = 0.3),
        panel.grid.minor   = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.title         = element_blank(),
        axis.text          = element_text(color = TEXT_COL),
        legend.text        = element_text(color = TEXT_COL),
        legend.title       = element_text(color = TEXT_COL),
        legend.background  = element_blank(),
        plot.background    = element_rect(fill = CARD_BG, color = NA),
        panel.background   = element_rect(fill = CARD_BG, color = NA)
      )

    ggplotly(p) %>%
      layout(
        paper_bgcolor = CARD_BG,
        plot_bgcolor  = CARD_BG,
        font          = list(color = TEXT_COL),
        legend        = list(orientation = "h", x = 0, y = -0.15)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ── Wykres: histogram ───────────────────────────────────
  output$hist_plot <- renderPlotly({
    data <- density_data()
    validate(need(nrow(data) > 0, "Brak danych."))

    p <- ggplot(data, aes(rok, fill = degree_cat, color = degree_cat)) +
      geom_histogram(alpha = 0.6, binwidth = 2, position = "identity") +
      scale_fill_manual(values  = DEGREE_PAL, name = "Stopień / Tytuł:") +
      scale_color_manual(values = DEGREE_PAL, name = "Stopień / Tytuł:") +
      scale_x_continuous(breaks = seq(1960, 2025, by = 5)) +
      theme_minimal(base_size = 10) +
      theme(
        panel.grid.major.x = element_line(color = "#444", linewidth = 0.3),
        panel.grid.minor   = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.title         = element_blank(),
        axis.text          = element_text(color = TEXT_COL),
        legend.position    = "none",
        plot.background    = element_rect(fill = CARD_BG, color = NA),
        panel.background   = element_rect(fill = CARD_BG, color = NA)
      )

    ggplotly(p) %>%
      layout(
        paper_bgcolor = CARD_BG,
        plot_bgcolor  = CARD_BG,
        font          = list(color = TEXT_COL)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ── Wykres: instytucje ──────────────────────────────────
  output$institutions_plot <- renderPlotly({
    data <- inst_data()
    validate(need(nrow(data) > 0, "Brak danych dla wybranych ustawień."))

    data <- data %>%
      mutate(institution_short = factor(institution_short, levels = rev(institution_short)))

    p <- ggplot(data, aes(
      x    = n,
      y    = institution_short,
      fill = n,
      text = paste0("<b>", institution_name, "</b><br>Liczba pracowników: ", number(n))
    )) +
      geom_col(show.legend = FALSE) +
      geom_text(
        aes(label = number(n)),
        hjust  = -0.15,
        color  = "white",
        size   = 3,
        fontface = "bold"
      ) +
      scale_fill_viridis_c(option = "mako", begin = 0.25, end = 0.85) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#444", linewidth = 0.3),
        axis.title         = element_blank(),
        axis.text.y        = element_text(color = TEXT_COL, size = 9),
        axis.text.x        = element_text(color = TEXT_COL),
        plot.background    = element_rect(fill = CARD_BG, color = NA),
        panel.background   = element_rect(fill = CARD_BG, color = NA)
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = CARD_BG,
        plot_bgcolor  = CARD_BG,
        font          = list(color = TEXT_COL)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ── Tabela: instytucje (DT) ─────────────────────────────
  output$institutions_table <- renderDT({
    data <- inst_data() %>%
      transmute(
        `Instytucja`            = institution_name,
        `Liczba pracowników`    = n
      )

    datatable(
      data,
      options = list(
        pageLength  = 10,
        dom         = "ftp",
        language    = list(
          search      = "Szukaj:",
          lengthMenu  = "Pokaż _MENU_ wierszy",
          info        = "Wyniki _START_–_END_ z _TOTAL_",
          paginate    = list(previous = "«", `next` = "»")
        )
      ),
      rownames = FALSE,
      class    = "table-dark table-striped table-hover compact"
    ) %>%
      formatStyle(
        "Liczba pracowników",
        background       = styleColorBar(range(inst_data()$n), "#7c3aed"),
        backgroundSize   = "98% 70%",
        backgroundRepeat = "no-repeat",
        backgroundPosition = "center"
      )
  })
}

# ============================================================
shinyApp(ui = ui, server = server)
