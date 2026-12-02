# Polish Higher Education Analysis

Interactive Shiny app about Polish universities, research institutes and their academic staff. It is built on open data from the RAD-ON and POL-ON registries run by the Polish Ministry of Science: about 149,000 staff records and the national register of higher education and research institutions.

Team project for the Introduction to Data Exploration course (WDED) at Warsaw University of Technology, summer semester 2026. The app interface is in Polish.

![Institution map](docs/screenshots/map.png)

<p>
  <img src="docs/screenshots/profile.jpg" width="49%">
  <img src="docs/screenshots/heatmap.png" width="49%">
  <img src="docs/screenshots/ranking.jpg" width="49%">
  <img src="docs/screenshots/professorship.jpg" width="49%">
</p>

## What's in the app

| Tab | What it shows |
|---|---|
| Mapa uczelni (map) | Institutions per voivodeship, as a count or per 100k residents, filtered by institution type |
| Skala województw (regional scale) | Staff and institution counts per region, split into academic, vocational, PAN institutes and others |
| Profil naukowy (research profile) | Regions ranked by per-institution indicators, and disciplines vs. professors per institution |
| Mapa ciepła (heatmap) | Staff by degree or title across the top N disciplines, as counts or shares |
| Kiedy uzyskano tytuły (timeline) | When degrees and titles were granted, 1960 to 2025 |
| Ranking instytucji (ranking) | Searchable table of 524 institutions, filterable by degree, region and type |
| Droga do profesury (path to professorship) | Years between a PhD and the professor title |
| O projekcie (about) | Sources, team and dataset summary |

Every tab has a short note on how to read the chart and the main takeaways in the sidebar. A few of them:

- Mazowieckie employs about a quarter of all academic staff, but per institution it ranks near the bottom, because many of its institutions are small vocational schools. Małopolskie and Lubelskie come out on top.
- Doctors outnumber professors and habilitated doctors in every one of the largest disciplines.
- The median time from PhD to the professor title is 19 years, and most professors get it 15 to 25 years after their doctorate.

## Running it

You need R (tested on 4.4) and these packages:

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "stringr", "ggplot2",
                   "plotly", "scales", "forcats", "DT", "leaflet", "sf"))
```

Then, from the repository root:

```r
shiny::runApp()
```

or open `app.R` in RStudio and click Run App. All data is in the repo, so nothing has to be downloaded.

## Data

| File | Source | Contents |
|---|---|---|
| `data/employees.rds` | [POL-ON employees API](https://radon.nauka.gov.pl/opendata/polon/employees) | 148,993 staff records, snapshot from May 2026 |
| `data/institutions.csv` | [RAD-ON institution register](https://radon.nauka.gov.pl/dane/instytucje-systemu-szkolnictwa-wyzszego-i-nauki) | Type, region and status of each institution |
| `data/profile_regions.rds`, `data/profile_institutions.rds` | RAD-ON | Per-region and per-institution aggregates (disciplines, research index) |
| `data/voivodeships.geojson` | | Voivodeship boundaries for the map |

Each staff record nests a person's degrees, titles and jobs. The app unnests them, keeps only each person's main place of work and merges degree variants such as "Doktor" and "Doktor sztuki". That leaves 85,203 people at 524 institutions. The ranking tab counts employment records (119,939), which is more than the number of people because one person can hold several positions.

The regional profiles also use RAD-ON's [projects](https://radon.nauka.gov.pl/dane/projekty), [research evaluation](https://radon.nauka.gov.pl/dane/ewaluacja-dzialalnosci-naukowej) and [disciplines](https://radon.nauka.gov.pl/dane/dyscypliny-w-ktorych-prowadzona-jest-dzialalnosc-naukowa) datasets. Population figures for the per-100k view are approximate and set in `app.R`.

## Project 1

The app grew out of a static poster made earlier in the course: [docs/poster_project1.pdf](docs/poster_project1.pdf). `project1.R` has the code that downloads the POL-ON data from the API (it skips the download if `data/employees.rds` exists) and draws two of the poster's plots, the heatmap and the timeline.

## Repository layout

```
app.R         Shiny app
project1.R    POL-ON download and the static plots from Project 1
data/         input data for the app
docs/         Project 1 poster and app screenshots
```

## Authors

- Franciszek Bernat: heatmap, timeline, institution ranking, path to professorship
- Paweł Korczagin: institution map
- Jan Antoniewicz: regional scale, research profile
