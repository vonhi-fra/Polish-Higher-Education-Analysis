# Uczelnie Wyższe w Polsce

**Projekt 2 – Eksploracja Danych (WDED 2026L)**

Interaktywna aplikacja Shiny analizująca dane o uczelniach wyższych w Polsce na podstawie rejestrów RAD-ON i POL-ON.

## Autorzy

| Autor | Zakładka |
|---|---|
| Franciszek Bernat | Mapa ciepła, Rozkład czasowy, Ranking instytucji |
| Paweł Korczagin | Mapa rozmieszczenia uczelni |
| Jan Antoniewicz | Profile naukowe województw |

## Temat

Rozmieszczenie instytucji, profil naukowy województw oraz struktura stopni naukowych na podstawie danych RAD-ON / POL-ON.

## Dane

- **POL-ON** (pracownicy naukowi): [`radon.nauka.gov.pl/opendata/polon/employees`](https://radon.nauka.gov.pl/opendata/polon/employees)
- **RAD-ON** (uczelnie, województwa): [`radon.nauka.gov.pl`](https://radon.nauka.gov.pl)

Plik danych `employees.rds` należy umieścić w katalogu głównym repozytorium (nie jest dołączony ze względu na rozmiar ~40 MB).

## Struktura repozytorium

```
.
├── app_v2.R               # Główna aplikacja Shiny (wersja zespołowa)
├── employees.rds          # Plik danych (nie w repo – pobierz lokalnie)
├── notatki.md             # Dokumentacja i notatki projektowe
├── Projekt_WDED_final.R   # Projekt 1 – statyczne wykresy (punkt wyjścia)
└── wded_projekt_shiny/
    └── app.R              # Poprzednia wersja aplikacji (AI-generowana)
```

## Uruchomienie

```r
# Wymagane pakiety
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "stringr",
                   "ggplot2", "plotly", "viridis", "scales", "forcats", "DT"))

# Uruchomienie
shiny::runApp("app_v2.R")
```

> Plik `employees.rds` musi znajdować się w tym samym katalogu co `app_v2.R` (lub poziom wyżej).

## Zakładki aplikacji

| Zakładka | Zawartość |
|---|---|
| Mapa ciepła | Interaktywna macierz stopień × dyscyplina naukowa (top N) |
| Kiedy uzyskano tytuły | Krzywe gęstości + histogram lat nadania stopni |
| Ranking instytucji | Bar chart + tabela DT z filtrowaniem wg stopnia |
| Mapa uczelni | Rozmieszczenie uczelni wg województwa i typu *(Paweł K.)* |
| Profile województw | Profil naukowy województw – projekty, dyscypliny, wskaźniki *(Jan A.)* |
| O projekcie | Opis, źródła danych, podział pracy, statystyki zbioru |

## Harmonogram

| Data | Etap |
|---|---|
| 13.05.2026 | Prezentacja eksploracji, pomysły na wykresy |
| 27.05.2026 | Prezentacja gotowych wykresów, prototyp aplikacji |
| 09.06.2026 | **Termin oddania projektu** |
