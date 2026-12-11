# Descriptive Statistics: Urban Noise in Madrid (2025)

Statistics I project (Mathematical Engineering, Year 2, Universidad Francisco de Vitoria) analyzing 2025 monthly noise measurements from Madrid's municipal acoustic monitoring network.

## Data

- Source: *Contaminación acústica. Datos históricos mensuales* from the [Madrid City Council Open Data Portal](https://datos.madrid.es/dataset/211356-0-contaminacion-acustica) (downloaded 4 December 2026).
- Sample: 372 monthly observations across 31 monitoring stations covering January to December 2025, with no missing values.

## Summary of Results

- Mean 24-hour noise (`LAeq`) is 61.38 dBA (median 61.45 dBA), dropping from 62.69 dBA during the day (`Ld`) to 56.74 dBA at night (`Ln`).
- Daytime and nighttime levels are strongly correlated ($r = 0.849$, $\widehat{L_n} = -6.03 + 1.001\,L_d$).
- Under Spain's residential limits (RD 1367/2007), 57.8% of monthly records exceed 55 dBA at night and 28.8% exceed 65 dBA during the day.
- Low-side outliers come from Casa de Campo (mean 48.68 dBA), while high-side outliers occur at Gregorio Marañón, Carlos V, and Plaza de España.
- Variation across stations (~20 dBA) is much larger than seasonal variation (~1.3 dBA).

## Files

- `Muniz_Sofia_StatisticsI_Project.Rmd`: R Markdown report source.
- `Muniz_Sofia_StatisticsI_Project.pdf`: Knitted PDF report.
- `Muniz_Sofia_StatisticsI_Project.R`: Standalone R script that prints the summary tables and saves the plots to `figures/`.
- `ruido_mensual_acumulado.csv`: Raw dataset from `datos.madrid.es`.

## Running the Code

To knit the report to PDF:

```bash
Rscript -e 'rmarkdown::render("Muniz_Sofia_StatisticsI_Project.Rmd")'
```

To run the standalone R script:

```bash
Rscript Muniz_Sofia_StatisticsI_Project.R
```
