# Projekt 2 – Uczelnie Wyższe w Polsce
# Rozmieszczenie instytucji, profil naukowy województw oraz struktura stopni naukowych
# Dane: RAD-ON / POL-ON (rad-on.nauka.gov.pl, polon.nauka.gov.pl)
# Autorzy: Franciszek Bernat, Paweł Korczagin, Jan Antoniewicz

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

# -------------------------------------------------------
# WCZYTYWANIE DANYCH
# -------------------------------------------------------

sciezka <- "../employees.rds"
if (!file.exists(sciezka)) sciezka <- "employees.rds"

df <- readRDS(sciezka)

persons <- df %>%
  mutate(
    imie_nazwisko = str_squish(paste(
      personalData.firstName,
      personalData.middleName,
      personalData.lastName
    ))
  ) %>%
  select(
    id_prac = id,
    imie_nazwisko,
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

KOD_PROF <- c(1L, 2L)

dane <- long_df %>%
  filter(employments_workbasicPlaceOfWork == "Tak") %>%
  transmute(
    imie_nazwisko,
    id_prac,
    instytucja     = employments_workemployingInstitutionName,
    instytucja_id  = employments_workemployingInstitutionUuid,
    stopien        = academicDegrees_degacademicDegreeName,
    rok_stopnia    = academicDegrees_deggrantingYear,
    tytul_zaw      = professionalTitles_ptprofessionalTitleName,
    dyscyplina     = employments_workdeclaredDisciplines.firstDisciplineName,
    tytul_naukowy  = academicTitles_titleacademicTitleName,
    kod_tytulu     = academicTitles_titleacademicTitleCode,
    rok_profesury  = academicTitles_titlegrantingYear,
    jest_profesorem = coalesce(
      academicTitles_titleacademicTitleCode %in% KOD_PROF, FALSE
    )
  ) %>%
  distinct()

# dane do wykresu gestosci - przetworzone raz globalnie
df_gestosci <- bind_rows(
  dane %>%
    filter(
      stopien %in% c("Doktor", "Doktor sztuki", "Doktor habilitowany", "Doktor habilitowany sztuki"),
      !is.na(rok_stopnia)
    ) %>%
    transmute(id_prac, kategoria = "Doktor", rok = as.integer(rok_stopnia)),
  
  dane %>%
    filter(stopien %in% c("Kwalifikacje I stopnia", "Kwalifikacje II stopnia"),
           !is.na(rok_stopnia)) %>%
    transmute(id_prac, kategoria = "Kwalifikacje niższe", rok = as.integer(rok_stopnia)),
  
  dane %>%
    filter(jest_profesorem, !is.na(rok_profesury)) %>%
    transmute(id_prac, kategoria = "Profesor", rok = as.integer(rok_profesury))
) %>%
  distinct() %>%
  filter(rok >= 1960, rok <= 2025) %>%
  mutate(kategoria = factor(kategoria, levels = c("Profesor", "Doktor", "Kwalifikacje niższe")))

# top 30 dyscyplin
top_dyscypliny <- dane %>%
  count(dyscyplina, sort = TRUE) %>%
  filter(!is.na(dyscyplina)) %>%
  slice_head(n = 30) %>%
  pull(dyscyplina)

# kolory – takie same jak w projekcie 1
KOLORY <- c(
  "Profesor"            = "#9b59b6",
  "Doktor"              = "#b39ddb",
  "Kwalifikacje niższe" = "#e8daef"
)

TLO <- "#222236"
TLO_KARTY <- "#2a2a3e"
TEKST <- "#cdd6f4"

# -------------------------------------------------------
# WCZYTYWANIE DANYCH – Profil naukowy województw
# -------------------------------------------------------

profil_woj <- NULL
profil_ok  <- FALSE

profil_path <- "profile.rds"
if (!file.exists(profil_path)) profil_path <- "../profile.rds"

if (file.exists(profil_path)) {
  tryCatch({
    profil_woj <- readRDS(profil_path)
    profil_ok  <- TRUE
  }, error = function(e) {
    warning("Błąd ładowania profile.rds: ", conditionMessage(e))
  })
}

# dane na poziomie instytucji – potrzebne do boxplotów
profil_inst <- NULL
profil_inst_ok <- FALSE

profil_inst_path <- "profile_inst.rds"
if (!file.exists(profil_inst_path)) profil_inst_path <- "../profile_inst.rds"

if (file.exists(profil_inst_path)) {
  tryCatch({
    profil_inst    <- readRDS(profil_inst_path)
    profil_inst_ok <- TRUE
  }, error = function(e) {
    warning("Błąd ładowania profile_inst.rds: ", conditionMessage(e))
  })
}

# -------------------------------------------------------
# UI
# -------------------------------------------------------

ui <- page_navbar(
  title = "Uczelnie Wyższe w Polsce",
  theme = bs_theme(
    bootswatch = "darkly",
    primary    = "#7c3aed",
    base_font  = font_google("Inter")
  ),
  bg = TLO,

  # === Zakładka 1 – mapa ciepła ===
  nav_panel(
    "Mapa ciepła",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        sliderInput(
          "ile_dyscyplin",
          "Ile dyscyplin pokazać (top N):",
          min = 5, max = 30, value = 20
        ),
        hr(),
        p("Mapa pokazuje liczbę pracowników z danym stopniem/tytułem
          w wybranych dyscyplinach. Kolor = liczba osób.",
          style = "font-size:0.83rem; color:#aaa;")
      ),
      card(
        full_screen = TRUE,
        card_header("Stopnie i tytuły naukowe wg dyscypliny"),
        card_body(plotlyOutput("wykres_heatmap", height = "560px"))
      )
    )
  ),

  # === Zakładka 2 – rozkład czasowy ===
  nav_panel(
    "Kiedy uzyskano tytuły",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        sliderInput(
          "zakres_lat",
          "Lata:",
          min = 1960, max = 2025,
          value = c(1975, 2025), sep = ""
        ),
        checkboxGroupInput(
          "typy_stopni",
          "Kategorie:",
          choices  = c("Profesor", "Doktor", "Kwalifikacje niższe"),
          selected = c("Profesor", "Doktor", "Kwalifikacje niższe")
        )
      ),
      layout_columns(
        col_widths = 12,
        card(
          full_screen = TRUE,
          card_header("Rozkład lat nadania stopni i tytułów"),
          card_body(plotlyOutput("wykres_gestosci", height = "360px"))
        ),
        card(
          card_header("Histogram"),
          card_body(plotlyOutput("wykres_hist", height = "260px"))
        )
      )
    )
  ),

  # === Zakładka 3 – instytucje ===
  nav_panel(
    "Ranking instytucji",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        sliderInput(
          "ile_instytucji",
          "Liczba instytucji:",
          min = 5, max = 30, value = 15
        ),
        selectInput(
          "filtr_stopnia",
          "Filtruj wg stopnia:",
          choices = c(
            "Wszyscy"       = "wszyscy",
            "Profesorowie"  = "prof",
            "Dr hab."       = "dr_hab",
            "Doktorzy"      = "dr"
          )
        )
      ),
      layout_columns(
        col_widths = 12,
        card(
          full_screen = TRUE,
          card_header("Top instytucje"),
          card_body(plotlyOutput("wykres_instytucji", height = "500px"))
        ),
        card(
          card_header("Tabela"),
          card_body(DTOutput("tabela_instytucji"))
        )
      )
    )
  ),

  # === Zakładka 4 – Mapa rozmieszczenia (Paweł Korczagin) ===
  nav_panel(
    "Mapa uczelni",
    card(
      card_header("Rozmieszczenie uczelni wyższych w Polsce – Paweł Korczagin"),
      card_body(
        p("Tu będą wykresy:"),
        tags$ul(
          tags$li("Mapa Polski z kołówkami – rozmieszczenie uczelni wg województwa"),
          tags$li("Podział na typy uczelni: akademickie / zawodowe / inne")
        ),
        p("[placeholder – Paweł dodaje wykresy tutaj]",
          style = "color:#888; font-style:italic;")
      )
    )
  ),

  # === Zakładka 5 – Profil naukowy województw (Jan Antoniewicz) ===
  nav_panel(
    "Profile województw",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        selectInput(
          "woj_wskaznik",
          "Sortuj ranking według:",
          choices = c(
            "Indeks naukowy"           = "indeks_naukowy",
            "Projekty / instytucję"    = "proj_na_inst",
            "Dyscypliny / instytucję"  = "disc_na_inst",
            "Mocne ewaluacje / inst."  = "eval_na_inst"
          )
        ),
        hr(),
        p(
          tags$b("Indeks naukowy"),
          " to średnia ze znormalizowanych wartości trzech wskaźników:",
          tags$ul(
            tags$li("aktywności projektowej"),
            tags$li("szerokości profilu dyscyplin"),
            tags$li("jakości ewaluacji (oceny A+ i A)")
          ),
          style = "font-size:0.83rem; color:#aaa;"
        ),
        if (profil_ok && !is.null(profil_woj)) {
          tagList(
            hr(),
            p(paste0("Dane: ", nrow(profil_woj), " województw"),
              style = "font-size:0.83rem; color:#aaa;")
          )
        } else {
          tagList(
            hr(),
            p(
              tags$b("Brak danych profilu."),
              " Umieść plik ",
              tags$code("profile.rds"),
              " w katalogu aplikacji i uruchom ponownie.",
              style = "font-size:0.83rem; color:#f87171;"
            )
          )
        }
      ),
      layout_columns(
        col_widths = 12,
        card(
          full_screen = TRUE,
          card_header("Ranking województw"),
          card_body(plotlyOutput("wykres_woj_ranking", height = "440px"))
        ),
        layout_columns(
          col_widths = c(4, 4, 4),
          card(
            full_screen = TRUE,
            card_header("Projekty / instytucję"),
            card_body(plotlyOutput("wykres_woj_proj", height = "380px"))
          ),
          card(
            full_screen = TRUE,
            card_header("Dyscypliny / instytucję"),
            card_body(plotlyOutput("wykres_woj_disc", height = "380px"))
          ),
          card(
            full_screen = TRUE,
            card_header("Mocne ewaluacje / inst."),
            card_body(plotlyOutput("wykres_woj_eval", height = "380px"))
          )
        ),
        card(
          full_screen = TRUE,
          card_header("Rozkład wskaźników wewnątrz województw – boxploty"),
          card_body(
            if (profil_inst_ok) {
              navset_card_tab(
                nav_panel("Projekty / inst.",
                          plotlyOutput("box_proj", height = "420px")),
                nav_panel("Dyscypliny / inst.",
                          plotlyOutput("box_disc", height = "420px")),
                nav_panel("Mocne ewaluacje / inst.",
                          plotlyOutput("box_eval", height = "420px"))
              )
            } else {
              p("Boxploty wymagają pliku ",
                tags$code("profile_inst.rds"),
                " z danymi na poziomie instytucji.",
                tags$br(),
                "Wygeneruj go skryptem i umieść w katalogu aplikacji.",
                style = "color:#aaa; font-size:0.9rem; padding:1rem;")
            }
          )
        )
      )
    )
  ),

  # === Zakładka 6 – o projekcie ===
  nav_panel(
    "O projekcie",
    card(
      card_header("Informacje o projekcie"),
      card_body(
        p(tags$b("Uczelnie Wyższe w Polsce"),
          " – rozmieszczenie instytucji, profil naukowy województw oraz struktura stopni naukowych."),
        p("Dane pochodzą z rejestrów:",
          tags$a("RAD-ON", href = "https://radon.nauka.gov.pl", target = "_blank"),
          " / ",
          tags$a("POL-ON", href = "https://polon.nauka.gov.pl", target = "_blank")
        ),
        hr(),
        h5("Podział pracy:"),
        tags$table(
          class = "table table-dark table-sm",
          style = "max-width:600px;",
          tags$thead(
            tags$tr(
              tags$th("Autor"),
              tags$th("Zakładka"),
              tags$th("Zawartość")
            )
          ),
          tags$tbody(
            tags$tr(
              tags$td("Franciszek Bernat"),
              tags$td("Mapa ciepła, Kiedy uzyskano tytuły, Ranking instytucji"),
              tags$td("Stopnie/tytuły × dyscypliny, rozkład czasowy, ranking uczelni wg pracowników")
            ),
            tags$tr(
              tags$td("Paweł Korczagin"),
              tags$td("Mapa uczelni"),
              tags$td("Mapa rozmieszczenia uczelni wyższych w Polsce wg województwa i typu")
            ),
            tags$tr(
              tags$td("Jan Antoniewicz"),
              tags$td("Profile województw"),
              tags$td("Profil naukowy województw – projekty, dyscypliny, mocne wskaźniki na instytucję")
            )
          )
        ),
        hr(),
        h5("Statystyki zbioru (pracownicy POL-ON):"),
        layout_columns(
          col_widths = c(4, 4, 4),
          value_box(
            title = "Liczba pracowników",
            value = n_distinct(dane$id_prac),
            theme = "primary"
          ),
          value_box(
            title = "Instytucje",
            value = n_distinct(dane$instytucja, na.rm = TRUE),
            theme = "secondary"
          ),
          value_box(
            title = "Profesorów",
            value = dane %>% filter(jest_profesorem) %>% distinct(id_prac) %>% nrow(),
            theme = value_box_theme(bg = "#4c1d95", fg = "#ede9fe")
          )
        )
      )
    )
  )
)

# -------------------------------------------------------
# SERVER
# -------------------------------------------------------

server <- function(input, output, session) {

  # -- dane reaktywne: mapa ciepła --
  r_heatmap <- reactive({
    wybrane_dysc <- top_dyscypliny[seq_len(input$ile_dyscyplin)]
    
    dane %>%
      mutate(kategoria = case_when(
        jest_profesorem ~ "Profesor",
        stopien %in% c("Doktor habilitowany", "Doktor habilitowany sztuki") ~ "Doktor hab.",
        stopien %in% c("Doktor", "Doktor sztuki") ~ "Doktor"
      )) %>%
      filter(!is.na(kategoria), !is.na(dyscyplina), dyscyplina %in% wybrane_dysc) %>%
      count(dyscyplina, kategoria) %>%
      mutate(
        kategoria  = factor(kategoria, levels = c("Profesor", "Doktor hab.", "Doktor")),
        dysc_kr    = str_wrap(dyscyplina, 35)
      )
  })

  # -- dane reaktywne: rozkład czasowy --
  r_gestosci <- reactive({
    req(length(input$typy_stopni) > 0)
    df_gestosci %>%
      filter(
        rok >= input$zakres_lat[1],
        rok <= input$zakres_lat[2],
        as.character(kategoria) %in% input$typy_stopni
      )
  })

  # -- dane reaktywne: instytucje --
  r_instytucje <- reactive({
    tmp <- dane
    if (input$filtr_stopnia == "prof") {
      tmp <- tmp %>% filter(jest_profesorem)
    } else if (input$filtr_stopnia == "dr_hab") {
      tmp <- tmp %>% filter(stopien %in% c("Doktor habilitowany", "Doktor habilitowany sztuki"))
    } else if (input$filtr_stopnia == "dr") {
      tmp <- tmp %>% filter(stopien %in% c("Doktor", "Doktor sztuki"))
    }
    tmp %>%
      filter(!is.na(instytucja)) %>%
      count(instytucja, sort = TRUE) %>%
      slice_head(n = input$ile_instytucji) %>%
      mutate(inst_kr = str_trunc(instytucja, 55))
  })

  # -- wykres: mapa ciepła --
  output$wykres_heatmap <- renderPlotly({
    d <- r_heatmap()
    validate(need(nrow(d) > 0, "Brak danych."))

    kolejnosc <- d %>%
      group_by(dysc_kr) %>%
      summarise(suma = sum(n)) %>%
      arrange(suma) %>%
      pull(dysc_kr)

    d <- d %>% mutate(dysc_kr = factor(dysc_kr, levels = kolejnosc))

    p <- ggplot(d, aes(kategoria, dysc_kr, fill = n,
                       text = paste0(dyscyplina, "\n", kategoria, ": ", n))) +
      geom_tile(color = TLO) +
      geom_text(aes(label = n), color = "white", size = 2.8) +
      scale_fill_viridis_c(option = "mako", begin = 0.1, end = 0.9) +
      scale_x_discrete(position = "top") +
      theme_minimal() +
      theme(
        panel.grid       = element_blank(),
        axis.title       = element_blank(),
        axis.text        = element_text(color = TEKST),
        legend.text      = element_text(color = TEKST),
        legend.title     = element_text(color = TEKST),
        plot.background  = element_rect(fill = TLO_KARTY, color = NA),
        panel.background = element_rect(fill = TLO_KARTY, color = NA),
        legend.background = element_blank()
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor  = TLO_KARTY,
        font = list(color = TEKST)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # -- wykres: gęstość --
  output$wykres_gestosci <- renderPlotly({
    d <- r_gestosci()
    validate(need(nrow(d) > 0, "Wybierz co najmniej jedną kategorię."))

    p <- ggplot(d, aes(rok, fill = kategoria, color = kategoria)) +
      geom_density(alpha = 0.45) +
      scale_fill_manual(values  = KOLORY) +
      scale_color_manual(values = KOLORY) +
      scale_x_continuous(limits = c(input$zakres_lat[1], input$zakres_lat[2])) +
      theme_minimal() +
      theme(
        axis.title       = element_blank(),
        axis.text        = element_text(color = TEKST),
        legend.text      = element_text(color = TEKST),
        legend.title     = element_blank(),
        legend.background = element_blank(),
        plot.background  = element_rect(fill = TLO_KARTY, color = NA),
        panel.background = element_rect(fill = TLO_KARTY, color = NA)
      )

    ggplotly(p) %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor  = TLO_KARTY,
        font = list(color = TEKST)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # -- wykres: histogram --
  output$wykres_hist <- renderPlotly({
    d <- r_gestosci()
    validate(need(nrow(d) > 0, "Brak danych."))

    p <- ggplot(d, aes(rok, fill = kategoria)) +
      geom_histogram(binwidth = 2, alpha = 0.7, position = "identity") +
      scale_fill_manual(values = KOLORY) +
      scale_x_continuous(limits = c(input$zakres_lat[1], input$zakres_lat[2])) +
      theme_minimal() +
      theme(
        axis.title       = element_blank(),
        axis.text        = element_text(color = TEKST),
        legend.position  = "none",
        plot.background  = element_rect(fill = TLO_KARTY, color = NA),
        panel.background = element_rect(fill = TLO_KARTY, color = NA)
      )

    ggplotly(p) %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor  = TLO_KARTY,
        font = list(color = TEKST)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # -- wykres: instytucje (bar chart) --
  output$wykres_instytucji <- renderPlotly({
    d <- r_instytucje()
    validate(need(nrow(d) > 0, "Brak danych."))

    d <- d %>% mutate(inst_kr = factor(inst_kr, levels = rev(inst_kr)))

    p <- ggplot(d, aes(n, inst_kr, fill = n,
                       text = paste0(instytucja, "\n", n, " pracowników"))) +
      geom_col(show.legend = FALSE) +
      scale_fill_viridis_c(option = "mako", begin = 0.2, end = 0.85) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
      theme_minimal() +
      theme(
        panel.grid.major.y = element_blank(),
        axis.title         = element_blank(),
        axis.text          = element_text(color = TEKST, size = 9),
        plot.background    = element_rect(fill = TLO_KARTY, color = NA),
        panel.background   = element_rect(fill = TLO_KARTY, color = NA)
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor  = TLO_KARTY,
        font = list(color = TEKST)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # -- tabela: instytucje (DT) --
  output$tabela_instytucji <- renderDT({
    d <- r_instytucje() %>%
      transmute(
        Instytucja         = instytucja,
        `Liczba pracowników` = n
      )

    datatable(
      d,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        dom = "ftp",
        language = list(
          search     = "Szukaj:",
          info       = "Wyniki _START_–_END_ z _TOTAL_",
          paginate   = list(previous = "«", `next` = "»")
        )
      ),
      class = "table-dark table-striped compact"
    ) %>%
      formatStyle(
        "Liczba pracowników",
        background       = styleColorBar(range(r_instytucje()$n), "#7c3aed"),
        backgroundSize   = "98% 60%",
        backgroundRepeat = "no-repeat",
        backgroundPosition = "center"
      )
  })

  # -------------------------------------------------------
  # Profile województw – wykresy
  # -------------------------------------------------------

  # Shared helper: buduje poziomy wykres lollipop z podaną kolumną wartości.
  .woj_lollipop <- function(df, col, x_label, dot_color = "#7c3aed") {
    d <- df %>%
      arrange(.data[[col]]) %>%
      mutate(woj_ord = factor(woj_label, levels = woj_label),
             val_    = .data[[col]],
             tooltip = paste0(woj_label, ": ", round(.data[[col]], 2)))

    p <- ggplot(d, aes(x = val_, y = woj_ord, text = tooltip)) +
      geom_segment(
        aes(x = 0, xend = val_, y = woj_ord, yend = woj_ord),
        color = "grey45", linewidth = 0.7
      ) +
      geom_point(size = 3.5, color = dot_color) +
      labs(x = x_label, y = NULL) +
      theme_minimal() +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank(),
        axis.title.x       = element_text(color = TEKST, size = 9),
        axis.text          = element_text(color = TEKST, size = 9),
        plot.background    = element_rect(fill = TLO_KARTY, color = NA),
        panel.background   = element_rect(fill = TLO_KARTY, color = NA)
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor  = TLO_KARTY,
        font  = list(color = TEKST),
        xaxis = list(color = TEKST, gridcolor = "#3a3a52"),
        yaxis = list(color = TEKST)
      ) %>%
      config(displayModeBar = FALSE)
  }

  profil_msg <- "Brak danych profilu województw.\n\nUpewnij się, że plik profile.rds jest w katalogu aplikacji."

  # Ranking (sortowany przez selectInput)
  output$wykres_woj_ranking <- renderPlotly({
    validate(need(profil_ok && !is.null(profil_woj), profil_msg))

    col <- input$woj_wskaznik
    lab <- c(
      indeks_naukowy = "Indeks naukowy (0–1)",
      proj_na_inst   = "Projekty / instytucję",
      disc_na_inst   = "Dyscypliny / instytucję",
      eval_na_inst   = "Mocne ewaluacje / inst."
    )[[col]]

    .woj_lollipop(profil_woj, col, lab, dot_color = "#7c3aed")
  })

  # Projekty / instytucję
  output$wykres_woj_proj <- renderPlotly({
    validate(need(profil_ok && !is.null(profil_woj), profil_msg))
    .woj_lollipop(profil_woj, "proj_na_inst", "Projekty / instytucję", dot_color = "#2C7FB8")
  })

  # Dyscypliny / instytucję
  output$wykres_woj_disc <- renderPlotly({
    validate(need(profil_ok && !is.null(profil_woj), profil_msg))
    .woj_lollipop(profil_woj, "disc_na_inst", "Dyscypliny / instytucję", dot_color = "#41B6C4")
  })

  # Mocne ewaluacje / instytucję
  output$wykres_woj_eval <- renderPlotly({
    validate(need(profil_ok && !is.null(profil_woj), profil_msg))
    .woj_lollipop(profil_woj, "eval_na_inst", "Mocne ewaluacje / inst.", dot_color = "#9b59b6")
  })

  # -------------------------------------------------------
  # Boxploty – rozkład wewnątrz województw
  # -------------------------------------------------------

  # Buduje poziomy boxplot z instytucji, posortowany wg mediany.
  .woj_boxplot <- function(col, x_label, fill_color) {
    validate(need(profil_inst_ok && !is.null(profil_inst),
                  "Brak pliku profile_inst.rds."))

    mediany <- profil_inst %>%
      group_by(woj_label) %>%
      summarise(med = median(.data[[col]], na.rm = TRUE), .groups = "drop") %>%
      arrange(med)

    d <- profil_inst %>%
      mutate(woj_ord = factor(woj_label, levels = mediany$woj_label),
             val_    = .data[[col]],
             tooltip = paste0(woj_label, "\nwartość: ", round(.data[[col]], 2)))

    p <- ggplot(d, aes(x = val_, y = woj_ord, text = tooltip)) +
      geom_boxplot(
        fill    = fill_color,
        color   = TEKST,
        alpha   = 0.65,
        outlier.colour = TEKST,
        outlier.size   = 1.8,
        linewidth      = 0.5
      ) +
      labs(x = x_label, y = NULL) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank(),
        axis.title.x       = element_text(color = TEKST, size = 11),
        axis.text          = element_text(color = TEKST, size = 10),
        plot.background    = element_rect(fill = TLO_KARTY, color = NA),
        panel.background   = element_rect(fill = TLO_KARTY, color = NA)
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor  = TLO_KARTY,
        font  = list(color = TEKST, size = 12),
        xaxis = list(color = TEKST, gridcolor = "#3a3a52"),
        yaxis = list(color = TEKST)
      ) %>%
      config(displayModeBar = FALSE)
  }

  output$box_proj <- renderPlotly({
    .woj_boxplot("n_proj", "Liczba projektów (instytucja)", "#2C7FB8")
  })

  output$box_disc <- renderPlotly({
    .woj_boxplot("n_disc", "Liczba dyscyplin (instytucja)", "#41B6C4")
  })

  output$box_eval <- renderPlotly({
    .woj_boxplot("n_eval_mocne", "Mocne ewaluacje A+/A (instytucja)", "#9b59b6")
  })
}

# -------------------------------------------------------
shinyApp(ui = ui, server = server)
