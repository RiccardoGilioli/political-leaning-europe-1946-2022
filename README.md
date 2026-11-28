# Political leaning in Europe, 1946–2022

How did the political leaning of European electorates evolve from the end of the Second World War to 2022, and is it related to socio-economic conditions?

Final project for the course *Data, Information and Society* (Ca' Foscari International College, January 2024).

## Summary

- For every election held under a democratic regime, I compute the seat-weighted average left–right position of the parliament, plus two other party-level indicators (state–market, liberty–authority) and EU position.
- The time span is split according to Hartmut Kaelble's periodisation of post-war European social history (1946–50, 1951–72, 1973–89, 1990 onwards).
- **Findings:** European political leaning is fairly unstable overall, with a period of stabilisation from roughly 1975 to 1991. GDP growth and unemployment show no statistically meaningful correlation with the political indicators, while the indicators themselves are strongly correlated with each other across the whole period.

## Repository structure

```
├── Paper_final proj.Rmd          # full analysis as an R Markdown paper
├── Paper_final-proj.html         # rendered paper (open in a browser)
├── Political leaning in Europe from 1946 to 2022.qmd   # Quarto slides
├── code/Script final project.R   # standalone analysis script
├── data/                         # input datasets (see Data sources)
├── plots/                        # exported figures
└── final proj.Rproj              # RStudio project
```

## Data sources

- Elections and parties: [ParlGov](https://parlgov.org/) (`view_election.csv`, `view_party.csv`)
- Democracy classification: [Regimes of the World, Our World in Data](https://ourworldindata.org/grapher/political-regime)
- [Annual GDP growth](https://ourworldindata.org/grapher/annual-gdp-growth) and [unemployment rate](https://ourworldindata.org/grapher/unemployment-rate), Our World in Data
- Population: World Bank

## Reproducing the analysis

1. Open `final proj.Rproj` in RStudio. Paths are resolved with `here()`, so no `setwd()` is needed.
2. Install the packages:
   ```r
   install.packages(c("here", "readr", "data.table", "lubridate", "ggplot2",
                      "gridExtra", "ggpubr", "gghighlight", "showtext", "tinytex"))
   ```
3. Knit `Paper_final proj.Rmd`, or run `code/Script final project.R`.

## Author

Riccardo Gilioli
