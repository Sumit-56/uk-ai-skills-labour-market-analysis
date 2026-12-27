# UK Labour Market & AI Skills Projections (2024–2035)

An end-to-end R data science project analyzing the UK Government's *AI Skills for Life and Work* dataset (Tables 8.1–8.6). It automates HTML web scraping, provides an interactive multi-tab R Shiny dashboard, and compiles findings into a reproducible R Markdown report.

## Features
- **Web Scraping & Cleaning (`scrape_and_clean.R`)**: Extracts and normalizes nested HTML tables from GOV.UK using `rvest`, `dplyr`, and `tidyr`.
- **Interactive Shiny Dashboard (`app.R`)**:
  - **Tables 8.1 & 8.2**: Compare employment levels, net change, and replacement demand across four macroeconomic scenarios (`BS`, `AS`, `TS`, `HS`).
  - **Tables 8.3 & 8.4**: Contrast broad AI-associated occupations against patent-adjusted direct AI roles with scatter-plot brushing.
  - **Tables 8.5 & 8.6**: Browse two-digit UK SIC sectors and visualize 2013–2023 AI patent penetration, YoY changes, and CAGR.
- **Reproducible Report (`report.Rmd`)**: Combines methodology, summary tables, and `ggplot2` visualizations.

## How to Run Locally
1. Clone this repository:
   ```bash
   git clone [https://github.com/](https://github.com/)https://github.com/Sumit-56/uk-ai-skills-labour-market-analysis.git
