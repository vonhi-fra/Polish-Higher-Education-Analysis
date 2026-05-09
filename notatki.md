# Projekt 2 – Notatki i dokumentacja zmian

## Temat projektu

**Uczelnie Wyższe w Polsce** – rozmieszczenie instytucji, profil naukowy województw oraz struktura stopni naukowych na podstawie danych RAD-ON / POL-ON.

**Autorzy:** Franciszek Bernat, Paweł Korczagin, Jan Antoniewicz

Dane:
- POL-ON (pracownicy): API `https://radon.nauka.gov.pl/opendata/polon/employees`, plik lokalny `employees.rds`
- RAD-ON (uczelnie, województwa): `https://radon.nauka.gov.pl`

---

## Co zostało zmienione względem Projektu 1

### Projekt 1 (Projekt_WDED_final.R)

Projekt 1 był statycznym skryptem R generującym dwa wykresy:

1. **Mapa ciepła** – stopnie/tytuły naukowe × top 20 dyscyplin (kolory binowe z viridis/mako).
2. **Wykres gęstości** – rozkład lat nadania tytułów i stopni (Profesor / Doktor / Kwalifikacje niższe).

Wykresy były zapisywane jako pliki `.png` z przezroczystym tłem.

---

## Projekt 2 – Aplikacja Shiny (`app_v2.R`)

### Ogólne założenia

Osobny plik `app_v2.R` (nie nadpisuje oryginalnego `wded_projekt_shiny/app.R`).
Wersja projektowa dla zespółu – każdy autor doda swoją zakładkę.
Ciemny motyw `darkly` zachowany. Mniej "AI-idealny" kod – bardziej naturalny styl studenta.

### Architektura

Pakiety: `shiny`, `bslib`, `dplyr`, `tidyr`, `stringr`, `ggplot2`, `plotly`, `viridis`, `scales`, `forcats`, `DT`

### Struktura UI: `page_navbar` z 5 zakładkami

| Zakładka | Zawartość | Autor |
|---|---|---|
| **Mapa ciepła** | Macierz stopień × dyscyplina (top N) | Franciszek Bernat |
| **Kiedy uzyskano tytuły** | Krzywe gęstości + histogram lat nadania | Franciszek Bernat |
| **Ranking instytucji** | Bar chart + tabela DT | Franciszek Bernat |
| **Mapa uczelni** | Mapa rozmieszczenia uczelni wg województwa i typu | Paweł Korczagin |
| **Profile województw** | Profil naukowy województw (projekty, dyscypliny, wskaźniki) | Jan Antoniewicz |
| **O projekcie** | Opis, źródła danych, podział pracy, statystyki | wspólne |

### Co robi Franciszek (już zrobione)

1. **Mapa ciepła** – stopnie/tytuły naukowe × top N dyscyplin
   - suwak `ile_dyscyplin` (5–30), hover tooltip
2. **Rozkład czasowy** (gęstość + histogram)
   - suwak `zakres_lat`, `checkboxGroupInput` dla kategorii
3. **Ranking instytucji** (bar chart + DT)
   - suwak `ile_instytucji`, filtr `selectInput` wg stopnia

### Co robi Paweł Korczagin (placeholder – do uzupełnienia)

- Mapa Polski z kołówkami – rozmieszczenie uczelni wg województwa
- Podział na typy: akademickie / zawodowe / inne

### Co robi Jan Antoniewicz (placeholder – do uzupełnienia)

- Projekty na instytucję wg województwa
- Dyscypliny na instytucję wg województwa
- Mocne wskaźniki naukowe na instytucję

### Użyte techniki z zajęć

- `reactive()` – reaktywne wyrażenia
- `renderPlotly()` + `plotlyOutput()` – wykresy interaktywne (lab plotly)
- `renderDT()` + `DTOutput()` – tabela interaktywna (pakiet DT)
- `validate()` + `need()` – walidacja danych wejściowych
- `sliderInput()`, `checkboxGroupInput()`, `selectInput()` – kontrolki UI
- `layout_sidebar()`, `layout_columns()`, `card()`, `value_box()` – komponenty `bslib`
- `bind_rows()`, `distinct()`, `transmute()`, `slice_head()`, `str_trunc()` – przetwarzanie danych

---

## Uruchomienie aplikacji

```r
# W RStudio otwórz plik app_v2.R i kliknij "Run App"
# lub z konsoli:
shiny::runApp("app_v2.R")
```

Wymagane pakiety:

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "stringr",
                   "ggplot2", "plotly", "viridis", "scales",
                   "forcats", "DT"))
```

Plik danych `employees.rds` powinien znajdować się w katalogu nadrzędnym względem `app_v2.R`
(tj. w `R_projekt_2/`). Aplikacja automatycznie sprawdza oba możliwe położenia.

---

## Harmonogram projektu (wg README kursu)


| Tydzień | Data       | Zakres                                             | Punkty |
| ------- | ---------- | -------------------------------------------------- | ------ |
| 10      | 29.04.2026 | Krytyczna analiza P1, pomysły na poprawę           | 1      |
| 12      | 13.05.2026 | Prezentacja eksploracji danych, pomysły na wykresy | 2      |
| 14      | 27.05.2026 | Prezentacja gotowych wykresów, prototyp aplikacji  | 2      |
| —       | 09.06.2026 | **Termin oddania projektu**                        | —      |


