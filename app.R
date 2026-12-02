library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(plotly)
library(scales)
library(forcats)
library(DT)
library(leaflet)
library(sf)

# POL-ON staff: one row per person, with nested degrees, titles and jobs
df <- readRDS("data/employees.rds")

persons <- df %>%
  select(
    id_prac = id,
    professionalTitles,
    employeeInInstitutionUuids,
    employments,
    academicDegrees,
    academicTitles
  )

long_df <- persons %>%
  unnest(professionalTitles, names_sep = "_pt") %>%
  unnest(employeeInInstitutionUuids, names_sep = "_emp") %>%
  unnest(employments, names_sep = "_work") %>%
  unnest(academicDegrees, keep_empty = TRUE, names_sep = "_deg") %>%
  unnest(academicTitles, keep_empty = TRUE, names_sep = "_title")

KOD_PROF <- c(1, 2)

dane <- long_df %>%
  filter(employments_workbasicPlaceOfWork == "Tak") %>%
  transmute(
    id_prac,
    instytucja = employments_workemployingInstitutionName,
    instytucja_id = employments_workemployingInstitutionUuid,
    stopien = academicDegrees_degacademicDegreeName,
    rok_stopnia = academicDegrees_deggrantingYear,
    tytul_zaw = professionalTitles_ptprofessionalTitleName,
    dyscyplina = employments_workdeclaredDisciplines.firstDisciplineName,
    tytul_naukowy = academicTitles_titleacademicTitleName,
    kod_tytulu = academicTitles_titleacademicTitleCode,
    rok_profesury = academicTitles_titlegrantingYear,
    jest_profesorem = coalesce(
      academicTitles_titleacademicTitleCode %in% KOD_PROF, FALSE
    )
  ) %>%
  distinct()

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

top_dyscypliny <- dane %>%
  count(dyscyplina, sort = TRUE) %>%
  filter(!is.na(dyscyplina)) %>%
  slice_head(n = 30) %>%
  pull(dyscyplina)

df_droga <- {
  rok_dr <- dane %>%
    filter(stopien %in% c("Doktor", "Doktor sztuki"), !is.na(rok_stopnia)) %>%
    group_by(id_prac) %>%
    summarise(rok_dr = min(as.integer(rok_stopnia)), .groups = "drop")
  rok_prof <- dane %>%
    filter(jest_profesorem, !is.na(rok_profesury)) %>%
    group_by(id_prac) %>%
    summarise(rok_prof = min(as.integer(rok_profesury)), .groups = "drop")
  inner_join(rok_dr, rok_prof, by = "id_prac") %>%
    mutate(lata = rok_prof - rok_dr) %>%
    filter(lata >= 0, lata <= 60, rok_dr >= 1960, rok_dr <= 2025)
}

KOLORY <- c(
  "Profesor" = "#fb923c",
  "Doktor" = "#a78bfa",
  "Kwalifikacje niższe" = "#22d3ee"
)

TLO <- "#222236"
TLO_KARTY <- "#2a2a3e"
TEKST <- "#cdd6f4"

motyw_ciemny <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      axis.title = element_blank(),
      axis.text = element_text(color = TEKST),
      legend.text = element_text(color = TEKST),
      legend.title = element_text(color = TEKST),
      legend.background = element_blank(),
      plot.background = element_rect(fill = TLO_KARTY, color = NA),
      panel.background = element_rect(fill = TLO_KARTY, color = NA)
    )
}

plotly_ciemny <- function(p, tooltip = "all") {
  ggplotly(p, tooltip = tooltip) %>%
    layout(
      paper_bgcolor = TLO_KARTY,
      plot_bgcolor = TLO_KARTY,
      font = list(color = TEKST)
    ) %>%
    config(displayModeBar = FALSE)
}

# RAD-ON institution register (active institutions only)
dane_inst <- read.csv("data/institutions.csv") %>%
  filter(Historia.zmian.statusu...Status == "Działająca") %>%
  select(Id, Nazwa.instytucji, Rodzaj.instytucji, Typ.uczelni, Województwo) %>%
  distinct(Id, .keep_all = TRUE) %>%
  mutate(
    Województwo = tolower(trimws(Województwo)),
    Typ.uczelni = tolower(trimws(Typ.uczelni)),
    Typ.uczelni = ifelse(is.na(Typ.uczelni) | Typ.uczelni == "", "inny / brak", Typ.uczelni)
  )

ludnosc_woj <- data.frame(
  Województwo = c("mazowieckie", "śląskie", "wielkopolskie", "małopolskie",
                  "dolnośląskie", "łódzkie", "pomorskie", "lubelskie",
                  "podkarpackie", "kujawsko-pomorskie", "zachodniopomorskie",
                  "warmińsko-mazurskie", "świętokrzyskie", "podlaskie",
                  "lubuskie", "opolskie"),
  ludnosc = c(5500000, 4370000, 3500000, 3430000, 2890000, 2370000, 2350000, 2030000,
              2080000, 2000000, 1640000, 1360000, 1170000, 1140000, 970000, 940000)
)

polska_sf <- st_read("data/voivodeships.geojson", quiet = TRUE) %>%
  mutate(nazwa = tolower(nazwa))

# Per-region and per-institution aggregates (disciplines, research index).
# Professor counts and institution types are recomputed from POL-ON and RAD-ON.
profil_woj <- readRDS("data/profile_regions.rds")
profil_inst <- readRDS("data/profile_institutions.rds")

profesorzy_inst <- dane %>%
  filter(jest_profesorem) %>%
  distinct(id_prac, instytucja_id) %>%
  count(instytucja_id, name = "n_profesorzy")

typy_inst <- dane_inst %>%
  transmute(
    instytucja_id = as.character(Id),
    typ = case_when(
      Typ.uczelni == "akademicka" ~ "Akademicka",
      Typ.uczelni == "zawodowa" ~ "Zawodowa",
      grepl("pan", tolower(Rodzaj.instytucji)) ~ "Instytut PAN",
      TRUE ~ "Inna instytucja naukowa"
    )
  )

profil_inst <- profil_inst %>%
  select(-n_profesorzy, -typ) %>%
  left_join(profesorzy_inst, by = "instytucja_id") %>%
  left_join(typy_inst, by = "instytucja_id") %>%
  mutate(
    n_profesorzy = coalesce(n_profesorzy, 0L),
    typ = coalesce(typ, "Inna instytucja naukowa")
  )

sumy_woj <- profil_inst %>%
  group_by(woj_label) %>%
  summarise(
    n_pracownicy = sum(n_pracownicy, na.rm = TRUE),
    n_profesorzy = sum(n_profesorzy, na.rm = TRUE),
    n_inst = n(),
    .groups = "drop"
  ) %>%
  mutate(
    prac_na_inst = n_pracownicy / n_inst,
    prof_na_inst = n_profesorzy / n_inst
  )

profil_woj <- profil_woj %>%
  select(-n_inst, -n_pracownicy, -n_profesorzy, -prac_na_inst, -prof_na_inst) %>%
  left_join(sumy_woj, by = "woj_label")

ui <- page_navbar(
  title = "Uczelnie Wyższe w Polsce",
  theme = bs_theme(
    bootswatch = "darkly",
    primary = "#7c3aed",
    base_font = font_google("Inter")
  ),
  bg = TLO,

  nav_panel(
    "O projekcie",
    card(
      card_header("Informacje o projekcie"),
      card_body(
        div(
          style = "max-width: 1100px; margin: 0 auto;",

          p(tags$b("Uczelnie Wyższe w Polsce"),
            " – rozmieszczenie instytucji, profil naukowy województw oraz struktura
            stopni i tytułów naukowych."),
          p("Dane pochodzą z rejestrów: ",
            tags$a("RAD-ON", href = "https://radon.nauka.gov.pl", target = "_blank"),
            " / ",
            tags$a("POL-ON", href = "https://polon.nauka.gov.pl", target = "_blank"), "."),

          layout_columns(
            col_widths = c(6, 6),
            class = "mt-2",
            card(
              card_header("Jak korzystać z aplikacji"),
              card_body(
                p("Aplikacja pozwala interaktywnie eksplorować dane o polskich uczelniach
                   i kadrze naukowej – od rozmieszczenia instytucji na mapie, przez profil
                   naukowy województw, po strukturę stopni i tytułów."),
                tags$ul(
                  class = "mb-0",
                  tags$li(tags$b("Przełączanie widoków: "),
                          "klikaj nazwy zakładek na górnym pasku."),
                  tags$li(tags$b("Tryb pełnoekranowy: "),
                          "najedź na kartę z wykresem i kliknij ikonę rozwijania
                           w jej prawym dolnym rogu."),
                  tags$li(tags$b("Interaktywność: "),
                          "kontrolki w panelu po lewej filtrują dane na bieżąco,
                           a najechanie kursorem pokazuje szczegóły.")
                )
              )
            ),
            card(
              card_header("Co znajdziesz w zakładkach"),
              card_body(
                tags$ul(
                  class = "mb-0",
                  tags$li(tags$b("Mapa uczelni"), " – uczelnie wg województwa i typu."),
                  tags$li(tags$b("Skala województw"), " – koncentracja kadry i instytucji."),
                  tags$li(tags$b("Profil naukowy"), " – wskaźniki na instytucję i indeks naukowy."),
                  tags$li(tags$b("Mapa ciepła"), " – pracownicy wg stopnia/tytułu i dyscypliny."),
                  tags$li(tags$b("Kiedy uzyskano tytuły"), " – lata nadania stopni i tytułów."),
                  tags$li(tags$b("Ranking instytucji"), " – tabela uczelni wg liczby pracowników."),
                  tags$li(tags$b("Droga do profesury"), " – lata od doktoratu do tytułu profesora.")
                )
              )
            )
          ),

          card(
            class = "mt-2",
            card_header("Podział pracy"),
            card_body(
              tags$table(
                class = "table table-dark table-sm align-middle mb-0",
                tags$thead(
                  tags$tr(
                    tags$th("Autor"),
                    tags$th("Zakładki"),
                    tags$th("Zawartość")
                  )
                ),
                tags$tbody(
                  tags$tr(
                    tags$td("Franciszek Bernat"),
                    tags$td("Mapa ciepła, Kiedy uzyskano tytuły, Ranking instytucji, Droga do profesury"),
                    tags$td("Stopnie/tytuły × dyscypliny, rozkład czasowy, ranking uczelni, ścieżka kariery do profesury")
                  ),
                  tags$tr(
                    tags$td("Paweł Korczagin"),
                    tags$td("Mapa uczelni"),
                    tags$td("Rozmieszczenie uczelni wg województwa i typu")
                  ),
                  tags$tr(
                    tags$td("Jan Antoniewicz"),
                    tags$td("Skala województw, Profil naukowy"),
                    tags$td("Koncentracja szkolnictwa, wskaźniki na instytucję, rozkład wielkości placówek")
                  )
                )
              )
            )
          ),

          h5("Statystyki zbioru (pracownicy POL-ON)", class = "mt-3"),
          layout_columns(
            col_widths = c(4, 4, 4),
            value_box(
              title = "Liczba pracowników",
              value = scales::number(n_distinct(dane$id_prac), big.mark = " "),
              theme = "primary", max_height = "120px"
            ),
            value_box(
              title = "Instytucje",
              value = scales::number(n_distinct(dane$instytucja, na.rm = TRUE), big.mark = " "),
              theme = "secondary", max_height = "120px"
            ),
            value_box(
              title = "Profesorów",
              value = scales::number(dane %>% filter(jest_profesorem) %>% distinct(id_prac) %>% nrow(),
                                     big.mark = " "),
              theme = value_box_theme(bg = "#4c1d95", fg = "#ede9fe"), max_height = "120px"
            )
          )
        )
      )
    )
  ),

  nav_panel(
    "Mapa uczelni",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        checkboxGroupInput(
          "mapa_typy",
          "Wybierz typy uczelni:",
          choices = c("Akademicka" = "akademicka",
                      "Zawodowa" = "zawodowa",
                      "Inna / brak" = "inny / brak"),
          selected = c("akademicka", "zawodowa", "inny / brak")
        ),
        radioButtons(
          "mapa_zmienna",
          "Do wyświetlenia na mapie:",
          choices = c("Bezwzględna liczba instytucji" = "liczba_uczelni",
                      "Wskaźnik nasycenia (na 100 tys. mieszk.)" = "na_100k"),
          selected = "na_100k"),
        hr(),
        h6("Jak czytać?", style = "color:#cdd6f4;"),
        p("Najedź kursorem lub naciśnij na województwo, aby zobaczyć szczegółowe informacje.",
          style = "font-size:0.82rem; color:#aaa;"),
        hr(),
        h6("Wnioski", style = "color:#cdd6f4;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li("Największa koncentracja uczelni widoczna jest w województwach z dużymi ośrodkami akademickimi, szczególnie w Mazowieckiem i Małopolskiem."),
          tags$li("Po przełączeniu na wskaźnik na 100 tys. mieszkańców lepiej widać regiony mniejsze ludnościowo, ale relatywnie dobrze nasycone instytucjami."),
          tags$li("Filtr typów pozwala oddzielić klasyczne uczelnie akademickie od zawodowych i pozostałych jednostek.")
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Rozmieszczenie uczelni wyższych w Polsce na mapie według województw"),
        card_body(leafletOutput("mapa_polski", height = "560px"))
      )
    )
  ),

  nav_panel(
    "Skala województw",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        width = 320,
        radioButtons(
          "skala_metryka",
          "Sortuj wg:",
          choices = c(
            "Liczby pracowników" = "n_pracownicy",
            "Liczby instytucji" = "n_inst"
          ),
          selected = "n_pracownicy"
        ),
        hr(),
        h6("Jak czytać", style = "color:#cdd6f4;"),
        p("Lewy wykres to suma pracowników (lub instytucji) w każdym województwie. ",
          "Prawy wykres rozkłada tę sumę na typy uczelni: akademickie, zawodowe, instytuty PAN i pozostałe.",
          style = "font-size:0.82rem; color:#aaa;"),
        hr(),
        h6("Wnioski", style = "color:#cdd6f4;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li("Mazowieckie dominuje – ok. ", tags$b("¼ wszystkich pracowników"),
                  " skupia się w Warszawie."),
          tags$li("Trzy największe ośrodki (Mazowieckie, Małopolskie, Dolnośląskie) to razem mniej więcej połowa kadry naukowej w kraju."),
          tags$li("Instytuty PAN są niemal wyłącznie w największych ośrodkach – w wielu województwach nie ma ich wcale.")
        )
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(
          full_screen = TRUE,
          card_header("Województwa wg wybranej miary"),
          card_body(plotlyOutput("wykres_skala", height = "560px"))
        ),
        card(
          full_screen = TRUE,
          card_header("Struktura typów instytucji"),
          card_body(plotlyOutput("wykres_typy", height = "560px"))
        )
      )
    )
  ),

  nav_panel(
    "Profil naukowy",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        width = 320,
        selectInput(
          "woj_wskaznik",
          "Ranking wg:",
          choices = c(
            "Indeks naukowy (0–1)" = "indeks_naukowy",
            "Profesorowie / inst." = "prof_na_inst",
            "Dyscypliny / inst." = "disc_na_inst",
            "Pracownicy / inst." = "prac_na_inst"
          )
        ),
        selectInput(
          "woj_podswietl",
          "Podświetl województwo:",
          choices = c("(żadne)" = "", sort(profil_woj$woj_label))
        ),
        hr(),
        h6("Jak czytać", style = "color:#cdd6f4;"),
        p("Lewy wykres szereguje województwa według wybranego wskaźnika przeliczonego na ",
          tags$b("jedną instytucję"), ", dzięki czemu można porównywać charakter regionów
          niezależnie od samej liczby uczelni.",
          tags$br(), tags$br(),
          "Prawy wykres pokazuje relację między średnią liczbą dyscyplin i profesorów na
          instytucję. Wielkość punktu odpowiada liczbie instytucji w województwie, a kolor
          pokazuje ", tags$b("indeks naukowy"), " (0–1), czyli średnią z trzech
          znormalizowanych składowych.",
          tags$br(), tags$br(),
          "Lista „Podświetl województwo” zaznacza wybrany region na obu wykresach, co ułatwia
          śledzenie jego pozycji w rankingu i na wykresie punktowym.",
          style = "font-size:0.82rem; color:#aaa;"),
        hr(),
        h6("Wnioski", style = "color:#cdd6f4;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li("Po przeliczeniu na instytucję ranking się odwraca – Mazowieckie traci dominację, bo wśród jego instytucji jest też dużo małych jednostek zawodowych."),
          tags$li("Województwa z mniejszą, ale silnie akademicką siecią (Lubelskie, Pomorskie, Małopolskie) wypadają wysoko."),
          tags$li("Wykres punktowy pokazuje korelację: więcej dyscyplin na inst. zwykle idzie w parze z większą liczbą profesorów.")
        )
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(
          full_screen = TRUE,
          card_header("Ranking województw"),
          card_body(plotlyOutput("wykres_woj_ranking", height = "560px"))
        ),
        card(
          full_screen = TRUE,
          card_header("Dyscypliny vs. profesorowie (na instytucję)"),
          card_body(plotlyOutput("wykres_woj_scatter", height = "560px"))
        )
      )
    )
  ),

  nav_panel(
    "Mapa ciepła",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        width = 320,
        sliderInput(
          "ile_dyscyplin",
          "Ile dyscyplin pokazać (top N):",
          min = 5, max = 30, value = 20
        ),
        radioButtons(
          "heat_metryka",
          "Pokaż jako:",
          choices = c(
            "Liczbę pracowników" = "liczba",
            "Udział % w dyscyplinie" = "udzial"
          ),
          selected = "liczba"
        ),
        hr(),
        h6("Jak czytać", style = "color:#cdd6f4;"),
        p("Każde pole pokazuje ", tags$b("liczbę pracowników"), " o danym stopniu lub
          tytule (profesor, doktor habilitowany, doktor) w danej ", tags$b("dyscyplinie"),
          ". Im jaśniejszy kolor, tym więcej osób. Dyscypliny są ułożone wg łącznej
          liczby pracowników, a suwak ustala, ile czołowych dyscyplin pokazać.
          Przełącznik pozwala zamiast liczb pokazać ", tags$b("udział %"), " danej
          kategorii w obrębie dyscypliny – czyli jej strukturę.",
          style = "font-size:0.82rem; color:#aaa;"),
        hr(),
        h6("Wnioski", style = "color:#cdd6f4;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li("Trzon kadry w każdej dyscyplinie stanowią ", tags$b("doktorzy"),
                  " – jest ich wielokrotnie więcej niż profesorów."),
          tags$li("Profesorów i doktorów habilitowanych jest wyraźnie mniej, ale są
                  obecni we wszystkich czołowych dyscyplinach."),
          tags$li("Najliczniejsze dyscypliny to nauki medyczne, inżynieryjno-techniczne
                  oraz społeczne.")
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Stopnie i tytuły naukowe wg dyscypliny"),
        card_body(plotlyOutput("wykres_heatmap", height = "560px"))
      )
    )
  ),

  nav_panel(
    "Kiedy uzyskano tytuły",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        width = 320,
        sliderInput(
          "zakres_lat",
          "Lata:",
          min = 1960, max = 2025,
          value = c(1975, 2025), sep = ""
        ),
        checkboxGroupInput(
          "typy_stopni",
          "Kategorie:",
          choices = c("Profesor", "Doktor", "Kwalifikacje niższe"),
          selected = c("Profesor", "Doktor", "Kwalifikacje niższe")
        ),
        radioButtons(
          "dens_tryb",
          "Pokaż jako:",
          choices = c(
            "Gęstość rozkładu" = "gestosc",
            "Liczbę nadań rocznie" = "liczba"
          ),
          selected = "gestosc"
        ),
        hr(),
        h6("Jak czytać", style = "color:#cdd6f4;"),
        p("Wykres ", tags$b("gęstości"), " pokazuje, w których latach najczęściej
          nadawano poszczególne stopnie i tytuły. Pole pod każdą krzywą sumuje się do 1,
          więc porównujemy ", tags$b("kształt rozkładu w czasie"), ", a nie bezwzględną
          liczbę osób. Przełącznik zmienia widok na ", tags$b("liczbę nadań rocznie"),
          " (realne wartości), a pionowe linie przerywane oznaczają ", tags$b("medianę
          roku"), " dla każdej kategorii. Suwak zawęża przedział lat, a pola wyboru
          decydują, które kategorie nałożyć na siebie.",
          style = "font-size:0.82rem; color:#aaa;"),
        hr(),
        h6("Wnioski", style = "color:#cdd6f4;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li("Liczba nadawanych doktoratów wyraźnie ", tags$b("rośnie po 2000 r."),
                  " – to efekt rozwoju szkolnictwa wyższego."),
          tags$li("Tytuł profesora uzyskuje się później w karierze, dlatego jego rozkład
                  jest przesunięty względem doktoratów."),
          tags$li("Kwalifikacje niższe pojawiają się głównie w najnowszych latach.")
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Rozkład lat nadania stopni i tytułów"),
        card_body(plotlyOutput("wykres_gestosci", height = "560px"))
      )
    )
  ),

  nav_panel(
    "Ranking instytucji",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        width = 320,
        radioButtons(
          "tabela_tryb",
          "Poziom analizy:",
          choices = c(
            "Instytucje" = "inst",
            "Województwa" = "woj"
          ),
          selected = "inst"
        ),
        conditionalPanel(
          condition = "input.tabela_tryb == 'inst'",
          selectInput(
            "filtr_stopnia",
            "Filtruj wg stopnia:",
            choices = c(
              "Wszyscy" = "wszyscy",
              "Profesorowie" = "prof",
              "Dr hab." = "dr_hab",
              "Doktorzy" = "dr"
            )
          ),
          selectInput(
            "filtr_woj",
            "Województwo:",
            choices = c("Wszystkie" = "", sort(unique(str_to_title(profil_inst$woj_label))))
          ),
          selectInput(
            "filtr_typ",
            "Typ uczelni:",
            choices = c("Wszystkie" = "", sort(unique(profil_inst$typ)))
          ),
          actionLink(
            "reset_filtry",
            "Wyczyść filtry (pokaż wszystkie)",
            style = "font-size:0.8rem; color:#a78bfa;"
          )
        ),
        hr(),
        h6("Jak czytać", style = "color:#cdd6f4;"),
        p("Przełącznik ", tags$b("Poziom analizy"), " decyduje, czy tabela pokazuje
          pojedyncze ", tags$b("instytucje"), ", czy dane zagregowane do ",
          tags$b("województw"), ".",
          style = "font-size:0.82rem; color:#aaa;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li(tags$b("Instytucje:"), " wszystkie uczelnie ze zbioru wraz z
                  województwem i typem, uszeregowane wg liczby pracowników; lista
                  rozwijana filtruje kadrę wg stopnia/tytułu."),
          tags$li(tags$b("Województwa:"), " sumy i wskaźniki dla regionów – liczba
                  instytucji, pracowników, profesorów oraz indeks naukowy.")
        ),
        p("Liczbę wierszy na stronie zmienisz nad tabelą, a pole „Szukaj” pozwala
          odnaleźć konkretny wpis.",
          style = "font-size:0.82rem; color:#aaa;"),
        hr(),
        h6("Wnioski", style = "color:#cdd6f4;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li("Czołówkę instytucji zajmują ", tags$b("duże uniwersytety i uczelnie
                  techniczne"), " z największych ośrodków akademickich."),
          tags$li("W ujęciu wojewódzkim widać silną ", tags$b("koncentrację kadry"),
                  " w kilku regionach (mazowieckie, małopolskie, dolnośląskie)."),
          tags$li("Rozkład jest mocno skośny – zarówno wśród instytucji, jak i
                  województw kilka jednostek skupia większość pracowników.")
        )
      ),
      card(
        full_screen = TRUE,
        card_header(textOutput("tabela_naglowek", inline = TRUE)),
        card_body(
          layout_columns(
            col_widths = c(6, 6),
            fill = FALSE,
            value_box(
              title = textOutput("vb_jedn_label", inline = TRUE),
              value = textOutput("vb_jedn"),
              theme = "primary"
            ),
            value_box(
              title = "Łącznie pracowników (w wyborze)",
              value = textOutput("vb_prac"),
              theme = value_box_theme(bg = "#4c1d95", fg = "#ede9fe")
            )
          ),
          DTOutput("tabela_instytucji")
        )
      )
    )
  ),

  nav_panel(
    "Droga do profesury",
    layout_sidebar(
      sidebar = sidebar(
        bg = TLO_KARTY,
        width = 320,
        sliderInput(
          "droga_rok_dr",
          "Rok uzyskania doktoratu:",
          min = 1960, max = 2025,
          value = c(1970, 2015), sep = ""
        ),
        radioButtons(
          "droga_tryb",
          "Pokaż jako:",
          choices = c(
            "Histogram" = "hist",
            "Gęstość rozkładu" = "gestosc"
          ),
          selected = "hist"
        ),
        hr(),
        h6("Jak czytać", style = "color:#cdd6f4;"),
        p("Dla każdego profesora liczymy, ", tags$b("ile lat minęło od doktoratu do
          uzyskania tytułu profesora"), ". Wykres pokazuje rozkład tej różnicy, a
          pomarańczowa przerywana linia – ", tags$b("medianę"), ". Suwak ogranicza analizę do osób,
          które doktorat uzyskały w danym okresie – pozwala porównać starsze i nowsze
          roczniki.",
          style = "font-size:0.82rem; color:#aaa;"),
        hr(),
        h6("Wnioski", style = "color:#cdd6f4;"),
        tags$ul(
          style = "font-size:0.82rem; color:#aaa; padding-left:1rem;",
          tags$li("Typowa droga od doktoratu do profesury trwa ", tags$b("ok. 19 lat"),
                  " (mediana)."),
          tags$li("Większość profesorów uzyskuje tytuł w przedziale ",
                  tags$b("15–25 lat"), " po doktoracie."),
          tags$li("Ścieżki bardzo krótkie (poniżej 10 lat) i bardzo długie (powyżej
                  30 lat) należą do rzadkości.")
        )
      ),
      card(
        full_screen = TRUE,
        card_header(textOutput("droga_naglowek", inline = TRUE)),
        card_body(plotlyOutput("wykres_droga", height = "500px"))
      )
    )
  )
)

server <- function(input, output, session) {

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
      group_by(dyscyplina) %>%
      mutate(udzial = n / sum(n) * 100) %>%
      ungroup() %>%
      mutate(
        kategoria = factor(kategoria, levels = c("Profesor", "Doktor hab.", "Doktor")),
        dysc_kr = str_wrap(dyscyplina, 35)
      )
  })

  r_gestosci <- reactive({
    req(length(input$typy_stopni) > 0)
    df_gestosci %>%
      filter(
        rok >= input$zakres_lat[1],
        rok <= input$zakres_lat[2],
        as.character(kategoria) %in% input$typy_stopni
      )
  })

  r_instytucje <- reactive({
    filtr <- if (is.null(input$filtr_stopnia)) "wszyscy" else input$filtr_stopnia

    tmp <- dane
    if (filtr == "prof") {
      tmp <- tmp %>% filter(jest_profesorem)
    } else if (filtr == "dr_hab") {
      tmp <- tmp %>% filter(stopien %in% c("Doktor habilitowany", "Doktor habilitowany sztuki"))
    } else if (filtr == "dr") {
      tmp <- tmp %>% filter(stopien %in% c("Doktor", "Doktor sztuki"))
    }

    wynik <- tmp %>%
      filter(!is.na(instytucja)) %>%
      count(instytucja, instytucja_id, sort = TRUE, name = "n")

    lookup <- profil_inst %>%
      select(instytucja_id, woj_label, typ) %>%
      distinct(instytucja_id, .keep_all = TRUE)
    wynik <- wynik %>%
      left_join(lookup, by = "instytucja_id") %>%
      mutate(
        woj_label = ifelse(is.na(woj_label) | woj_label == "", "—", str_to_title(woj_label)),
        typ = ifelse(is.na(typ) | typ == "", "—", typ)
      )

    fw <- if (is.null(input$filtr_woj)) "" else input$filtr_woj
    ft <- if (is.null(input$filtr_typ)) "" else input$filtr_typ
    if (nzchar(fw)) wynik <- wynik %>% filter(woj_label == fw)
    if (nzchar(ft)) wynik <- wynik %>% filter(typ == ft)

    wynik
  })

  r_woj_tabela <- reactive({
    profil_woj %>%
      arrange(desc(n_pracownicy)) %>%
      transmute(
        Województwo = str_to_title(woj_label),
        Instytucje = n_inst,
        Pracownicy = n_pracownicy,
        Profesorowie = n_profesorzy,
        `Pracownicy / inst.` = round(prac_na_inst, 1),
        `Indeks naukowy` = round(indeks_naukowy, 2)
      )
  })

  r_mapa_dane <- reactive({

    d <- dane_inst %>%
      filter(Nazwa.instytucji != "Biuro Promocji Nauki PolSCA") %>%
      filter(Typ.uczelni %in% input$mapa_typy) %>%
      group_by(Województwo) %>%
      summarise(liczba_uczelni = n(), .groups = 'drop')

    d_full <- ludnosc_woj %>%
      left_join(d, by = "Województwo") %>%
      mutate(
        liczba_uczelni = replace_na(liczba_uczelni, 0),
        na_100k = round((liczba_uczelni / ludnosc) * 100000, 2)
      )
    d_full
  })

  output$mapa_polski <- renderLeaflet({
    validate(need(length(input$mapa_typy) > 0,
                  "Mapa nic nie przedstawia - wybierz przynajmniej jeden typ uczelni."))

    d <- r_mapa_dane()

    mapa_dane <- polska_sf %>%
      left_join(d, by = c("nazwa" = "Województwo"))

    formatuj_populacje <- function(x) {
      ifelse(x >= 1e6,
             paste(round(x / 1e6, 1), "mln"),
             paste(round(x / 1e3, 0), "tys."))
    }

    populacja_tekst <- formatuj_populacje(mapa_dane$ludnosc)

    wybrana_zmienna <- input$mapa_zmienna

    if (wybrana_zmienna == "liczba_uczelni") {
      vals <- mapa_dane$liczba_uczelni
      tytul_legendy <- "Liczba<br/>uczelni"
    } else {
      vals <- mapa_dane$na_100k
      tytul_legendy <- "Uczelnie<br/>na 100 tys.<br/>mieszk."
    }

    if (all(is.na(vals) | vals == 0)) { vals <- c(0, 1) }

    pal <- colorNumeric(palette = "viridis", domain = vals, na.color = "#333333")

    labels <- sprintf(
      "<strong>%s</strong><br/>
    Liczba mieszkańców: %s<br/>
    Liczba uczelni (wg filtru): %g<br/>
    Liczba uczelni na 100 tys. mieszk.: %g",
      str_to_title(mapa_dane$nazwa),
      populacja_tekst,
      mapa_dane$liczba_uczelni,
      mapa_dane$na_100k
    ) %>% lapply(htmltools::HTML)

    leaflet(mapa_dane, options = leafletOptions(
      zoomControl = FALSE,
      scrollWheelZoom = FALSE,
      doubleClickZoom = FALSE,
      touchZoom = FALSE,
      boxZoom = FALSE,
      maxBoundsViscosity = 1.0
    )) %>%
      addProviderTiles(providers$CartoDB.DarkMatter) %>%
      setMaxBounds(lng1 = 11, lat1 = 47, lng2 = 26, lat2 = 56.5) %>%
      addPolygons(
        fillColor = if (wybrana_zmienna == "liczba_uczelni") {
          ~pal(liczba_uczelni)
        } else {
          ~pal(na_100k)
        },
        weight = 1,
        opacity = 1,
        color = "white",
        dashArray = "3",
        fillOpacity = 0.7,
        highlightOptions = highlightOptions(
          weight = 3,
          color = "#fbbf24",
          dashArray = "",
          fillOpacity = 0.9,
          bringToFront = TRUE
        ),
        label = labels,
        popup = labels,
        labelOptions = labelOptions(
          style = list("font-weight" = "normal", padding = "3px 8px"),
          textsize = "13px",
          direction = "auto"
        )
      ) %>%
      addLegend(pal = pal, values = vals, opacity = 0.7,
                title = tytul_legendy, position = "bottomright")
  })

  output$wykres_heatmap <- renderPlotly({
    d <- r_heatmap()
    validate(need(nrow(d) > 0, "Brak danych."))

    metryka <- if (is.null(input$heat_metryka)) "liczba" else input$heat_metryka

    kolejnosc <- d %>%
      group_by(dysc_kr) %>%
      summarise(suma = sum(n), .groups = "drop") %>%
      arrange(suma) %>%
      pull(dysc_kr)
    d <- d %>% mutate(dysc_kr = factor(dysc_kr, levels = kolejnosc))

    if (metryka == "udzial") {
      d <- d %>% mutate(
        wartosc = udzial,
        etykieta = paste0(round(udzial), "%"),
        tip = paste0(dyscyplina, "\n", kategoria, ": ", round(udzial, 1), "%")
      )
      legenda <- "Udział %"
    } else {
      d <- d %>% mutate(
        wartosc = n,
        etykieta = as.character(n),
        tip = paste0(dyscyplina, "\n", kategoria, ": ", n)
      )
      legenda <- "Liczba"
    }

    rng <- range(d$wartosc, na.rm = TRUE)
    d <- d %>% mutate(
      norm_val = if (diff(rng) == 0) 0 else (wartosc - rng[1]) / diff(rng),
      txt_col = ifelse(norm_val > 0.5, "#10243a", "white")
    )

    p <- ggplot(d, aes(kategoria, dysc_kr, fill = wartosc, text = tip)) +
      geom_tile(color = TLO) +
      geom_text(aes(label = etykieta), color = d$txt_col, size = 2.8, fontface = "bold") +
      scale_fill_viridis_c(option = "mako", begin = 0.08, end = 0.82, name = legenda) +
      scale_x_discrete(position = "top") +
      motyw_ciemny() +
      theme(panel.grid = element_blank())

    plotly_ciemny(p, tooltip = "text")
  })

  output$wykres_gestosci <- renderPlotly({
    d <- r_gestosci()
    validate(need(nrow(d) > 0, "Wybierz co najmniej jedną kategorię."))

    tryb <- if (is.null(input$dens_tryb)) "gestosc" else input$dens_tryb

    if (tryb == "liczba") {
      dd <- d %>% count(kategoria, rok, name = "liczba")
      p <- ggplot(dd, aes(rok, liczba, color = kategoria, fill = kategoria)) +
        geom_area(alpha = 0.3, position = "identity") +
        geom_line(linewidth = 0.9)
    } else {
      p <- ggplot(d, aes(rok, fill = kategoria, color = kategoria)) +
        geom_density(alpha = 0.4, linewidth = 0.9)
    }

    med_df <- d %>%
      group_by(kategoria) %>%
      summarise(mediana = median(rok), .groups = "drop")

    p <- p +
      scale_fill_manual(values = KOLORY) +
      scale_color_manual(values = KOLORY) +
      scale_x_continuous(limits = c(input$zakres_lat[1], input$zakres_lat[2])) +
      motyw_ciemny() +
      theme(
        legend.title = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank()
      )

    linie_mediany <- lapply(seq_len(nrow(med_df)), function(i) {
      list(
        type = "line", xref = "x", yref = "paper",
        x0 = med_df$mediana[i], x1 = med_df$mediana[i], y0 = 0, y1 = 1,
        layer = "above",
        line = list(
          color = KOLORY[[as.character(med_df$kategoria[i])]],
          dash = "dash", width = 2.5
        )
      )
    })

    plotly_ciemny(p, tooltip = "all") %>%
      layout(shapes = linie_mediany)
  })

  output$tabela_naglowek <- renderText({
    tryb <- if (is.null(input$tabela_tryb)) "inst" else input$tabela_tryb
    if (tryb == "woj") "Województwa – skala i wskaźniki naukowe"
    else "Instytucje uszeregowane wg liczby pracowników"
  })

  r_podsumowanie <- reactive({
    tryb <- if (is.null(input$tabela_tryb)) "inst" else input$tabela_tryb
    if (tryb == "woj") {
      d <- r_woj_tabela()
      list(label = "Województwa", jedn = nrow(d), prac = sum(d$Pracownicy, na.rm = TRUE))
    } else {
      d <- r_instytucje()
      list(label = "Instytucje", jedn = nrow(d), prac = sum(d$n, na.rm = TRUE))
    }
  })

  output$vb_jedn_label <- renderText(r_podsumowanie()$label)
  output$vb_jedn <- renderText(scales::number(r_podsumowanie()$jedn, big.mark = " "))
  output$vb_prac <- renderText(scales::number(r_podsumowanie()$prac, big.mark = " "))

  observeEvent(input$reset_filtry, {
    updateSelectInput(session, "filtr_stopnia", selected = "wszyscy")
    updateSelectInput(session, "filtr_woj", selected = "")
    updateSelectInput(session, "filtr_typ", selected = "")
  })

  r_droga <- reactive({
    df_droga %>%
      filter(rok_dr >= input$droga_rok_dr[1], rok_dr <= input$droga_rok_dr[2])
  })

  output$droga_naglowek <- renderText({
    paste0("Lata od doktoratu do tytułu profesora (doktorat ",
           input$droga_rok_dr[1], "–", input$droga_rok_dr[2], ")")
  })

  output$wykres_droga <- renderPlotly({
    d <- r_droga()
    validate(need(nrow(d) > 0, "Brak danych dla wybranego okresu."))
    med <- median(d$lata)

    if (input$droga_tryb == "gestosc") {
      p <- ggplot(d, aes(lata)) +
        geom_density(fill = "#a78bfa", color = "#a78bfa", alpha = 0.4, linewidth = 0.9)
    } else {
      p <- ggplot(d, aes(lata)) +
        geom_histogram(binwidth = 2, fill = "#a78bfa", color = TLO_KARTY)
    }

    p <- p +
      geom_vline(xintercept = med, color = "#fb923c", linetype = "dashed", linewidth = 1.1) +
      scale_x_continuous(breaks = seq(0, 60, 5)) +
      labs(x = "Lata od doktoratu do profesury") +
      motyw_ciemny() +
      theme(
        axis.title.x = element_text(color = TEKST, size = 10),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank()
      )

    plotly_ciemny(p, tooltip = "all") %>%
      layout(
        margin = list(t = 70),
        annotations = list(list(
          x = med, y = 1, xref = "x", yref = "paper",
          xanchor = "left", yanchor = "top",
          yshift = 28,
          text = paste0("mediana: ", round(med), " lat"),
          showarrow = FALSE, font = list(color = "#fb923c", size = 12)
        ))
      )
  })

  output$tabela_instytucji <- renderDT({
    tryb <- if (is.null(input$tabela_tryb)) "inst" else input$tabela_tryb

    if (tryb == "woj") {
      d <- r_woj_tabela() %>%
        mutate(Lp = row_number()) %>%
        select(Lp, everything())
      kol_bar <- "Pracownicy"
    } else {
      d <- r_instytucje() %>%
        transmute(
          Lp = row_number(),
          Instytucja = instytucja,
          Województwo = woj_label,
          Typ = typ,
          `Liczba pracowników` = n
        )
      kol_bar <- "Liczba pracowników"
    }

    datatable(
      d,
      rownames = FALSE,
      options = list(
        pageLength = 50,
        lengthMenu = list(c(25, 50, 100, -1), c("25", "50", "100", "Wszystkie")),
        dom = "lftp",
        columnDefs = list(list(className = "dt-center", targets = 0L)),
        language = list(
          search = "Szukaj:",
          lengthMenu = "Pokaż _MENU_ wierszy",
          info = "Wyniki _START_–_END_ z _TOTAL_",
          paginate = list(previous = "«", `next` = "»")
        )
      ),
      class = "table-dark table-striped compact"
    ) %>%
      formatStyle(
        kol_bar,
        background = styleColorBar(range(d[[kol_bar]], na.rm = TRUE), "#7c3aed"),
        backgroundSize = "98% 55%",
        backgroundRepeat = "no-repeat",
        backgroundPosition = "center"
      )
  })

  output$wykres_skala <- renderPlotly({
    col <- input$skala_metryka
    lab <- c(n_pracownicy = "Liczba pracowników naukowych",
             n_inst = "Liczba instytucji")[[col]]

    d <- profil_woj %>%
      mutate(
        val_ = .data[[col]],
        woj_ord = fct_reorder(woj_label, val_),
        tooltip = paste0(
          "<b>", woj_label, "</b><br>",
          "Instytucji: ", n_inst, "<br>",
          "Pracowników: ", format(n_pracownicy, big.mark = " "), "<br>",
          "Profesorów: ", format(n_profesorzy, big.mark = " ")
        )
      )

    p <- ggplot(d, aes(x = val_, y = woj_ord, text = tooltip)) +
      geom_col(fill = "#7c3aed", width = 0.7) +
      geom_text(
        aes(label = format(round(val_), big.mark = " ")),
        hjust = -0.15, color = TEKST, size = 3.2
      ) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = lab, y = NULL) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x = element_text(color = TEKST, size = 10),
        axis.text = element_text(color = TEKST),
        plot.background = element_rect(fill = TLO_KARTY, color = NA),
        panel.background = element_rect(fill = TLO_KARTY, color = NA)
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor = TLO_KARTY,
        font = list(color = TEKST),
        margin = list(l = 150),
        xaxis = list(color = TEKST, gridcolor = "#3a3a52"),
        yaxis = list(color = TEKST, automargin = TRUE, tickangle = 0)
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$wykres_typy <- renderPlotly({
    typy_order <- c("Akademicka", "Zawodowa", "Instytut PAN",
                    "Inna instytucja naukowa")
    typy_kolory <- c(
      "Akademicka" = "#7c3aed",
      "Zawodowa" = "#a78bfa",
      "Instytut PAN" = "#5b21b6",
      "Inna instytucja naukowa" = "#4b5563"
    )

    kol_woj <- profil_woj %>% arrange(desc(n_inst)) %>% pull(woj_label)

    d <- profil_inst %>%
      count(woj_label, typ, name = "n") %>%
      mutate(
        woj_ord = factor(woj_label, levels = rev(kol_woj)),
        typ = factor(typ, levels = typy_order),
        tooltip = paste0("<b>", woj_label, "</b><br>",
                         typ, ": ", n)
      )

    p <- ggplot(d, aes(x = n, y = woj_ord, fill = typ, text = tooltip)) +
      geom_col(width = 0.7) +
      scale_fill_manual(values = typy_kolory, name = NULL) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.02))) +
      labs(x = "Liczba instytucji", y = NULL) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x = element_text(color = TEKST, size = 10),
        axis.text = element_text(color = TEKST),
        legend.text = element_text(color = TEKST, size = 9),
        legend.position = "top",
        legend.background = element_blank(),
        plot.background = element_rect(fill = TLO_KARTY, color = NA),
        panel.background = element_rect(fill = TLO_KARTY, color = NA)
      )

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor = TLO_KARTY,
        font = list(color = TEKST),
        margin = list(l = 150),
        xaxis = list(color = TEKST, gridcolor = "#3a3a52"),
        yaxis = list(color = TEKST, automargin = TRUE, tickangle = 0),
        legend = list(orientation = "h", x = 0, y = 1.1)
      ) %>%
      config(displayModeBar = FALSE)
  })

  woj_lollipop <- function(df, col, x_label, highlight = NULL) {
    hl_active <- !is.null(highlight) && nchar(highlight) > 0L
    n_woj <- nrow(df)

    d <- df %>%
      arrange(.data[[col]]) %>%
      mutate(
        woj_ord = factor(woj_label, levels = woj_label),
        val_ = .data[[col]],
        ranga = row_number(),
        hl = hl_active & woj_label == highlight,
        tooltip = paste0(
          "<b>", woj_label, "</b><br>",
          x_label, ": <b>", round(val_, 2), "</b><br>",
          "Pozycja: ", n_woj + 1L - ranga, " / ", n_woj
        )
      )

    p <- ggplot(d, aes(x = val_, y = woj_ord)) +
      geom_segment(
        aes(x = 0, xend = val_, y = woj_ord, yend = woj_ord,
            text = tooltip),
        color = "#3a3a52", linewidth = 0.7
      ) +
      geom_point(aes(text = tooltip), size = 4, color = "#7c3aed") +
      labs(x = x_label, y = NULL) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x = element_text(color = TEKST, size = 10),
        axis.text = element_text(color = TEKST),
        plot.background = element_rect(fill = TLO_KARTY, color = NA),
        panel.background = element_rect(fill = TLO_KARTY, color = NA)
      )

    if (any(d$hl)) {
      d_hl <- filter(d, hl)
      p <- p +
        geom_segment(
          data = d_hl,
          aes(x = 0, xend = val_, y = woj_ord, yend = woj_ord,
              text = tooltip),
          color = "#fbbf24", linewidth = 1.3
        ) +
        geom_point(data = d_hl, aes(text = tooltip),
                   size = 6, color = "#fbbf24") +
        geom_point(data = d_hl, aes(text = tooltip),
                   shape = 1, size = 9, color = "#fbbf24", stroke = 1.5)
    }

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor = TLO_KARTY,
        font = list(color = TEKST),
        margin = list(l = 150),
        xaxis = list(color = TEKST, gridcolor = "#3a3a52"),
        yaxis = list(color = TEKST, automargin = TRUE, tickangle = 0)
      ) %>%
      config(displayModeBar = FALSE)
  }

  output$wykres_woj_ranking <- renderPlotly({
    col <- input$woj_wskaznik
    lab <- c(
      indeks_naukowy = "Indeks naukowy (0–1)",
      prof_na_inst = "Profesorowie / instytucję",
      disc_na_inst = "Dyscypliny / instytucję",
      prac_na_inst = "Pracownicy / instytucję"
    )[[col]]

    woj_lollipop(profil_woj, col, lab, highlight = input$woj_podswietl)
  })

  output$wykres_woj_scatter <- renderPlotly({
    hl <- input$woj_podswietl
    hl_active <- !is.null(hl) && nchar(hl) > 0L
    d <- profil_woj %>%
      mutate(
        hl = hl_active & woj_label == hl,
        tooltip = paste0(
          "<b>", woj_label, "</b><br>",
          "Dyscypliny / inst.: ", round(disc_na_inst, 1), "<br>",
          "Profesorowie / inst.: ", round(prof_na_inst, 1), "<br>",
          "Indeks: ", round(indeks_naukowy, 2), "<br>",
          "Instytucji: ", n_inst
        )
      )

    p <- ggplot(d, aes(x = disc_na_inst, y = prof_na_inst, text = tooltip)) +
      geom_point(
        aes(size = n_inst, fill = indeks_naukowy),
        shape = 21, color = "white", alpha = 0.85, stroke = 0.4
      ) +
      scale_fill_viridis_c(option = "plasma", begin = 0.15, end = 0.92,
                           name = "Indeks") +
      scale_size_continuous(range = c(4, 14), guide = "none") +
      labs(
        x = "Średnia liczba dyscyplin na instytucję",
        y = "Średnia liczba profesorów na instytucję"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.minor = element_blank(),
        axis.title = element_text(color = TEKST, size = 10),
        axis.text = element_text(color = TEKST),
        legend.text = element_text(color = TEKST),
        legend.title = element_text(color = TEKST),
        legend.background = element_blank(),
        plot.background = element_rect(fill = TLO_KARTY, color = NA),
        panel.background = element_rect(fill = TLO_KARTY, color = NA)
      )

    if (any(d$hl)) {
      d_hl <- filter(d, hl)
      p <- p +
        geom_point(
          data = d_hl, aes(text = tooltip),
          shape = 1, size = 14, color = "#fbbf24", stroke = 1.8
        ) +
        geom_text(
          data = d_hl,
          aes(label = woj_label, text = tooltip),
          color = "#fbbf24", size = 4, vjust = -2, fontface = "bold"
        )
    }

    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = TLO_KARTY,
        plot_bgcolor = TLO_KARTY,
        font = list(color = TEKST),
        xaxis = list(color = TEKST, gridcolor = "#3a3a52"),
        yaxis = list(color = TEKST, gridcolor = "#3a3a52")
      ) %>%
      config(displayModeBar = FALSE)
  })

}

shinyApp(ui = ui, server = server)
