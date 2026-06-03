# 🏅 Chasing Gold: Collegiate Olympic Potential Index (COPI)

A live interactive Shiny dashboard that identifies Olympic-ready athletes in NCAA Division I outdoor track and field by scraping real performance data from TFRRS and scoring every athlete's proximity to World Athletics qualifying standards.

## Overview

NCAA Division I outdoor track and field is the primary development pipeline for U.S. Olympic athletes, yet no centralized tool exists to measure how close collegiate athletes are to international competition. **Chasing Gold** fills that gap by computing two novel composite metrics:

- **Pipeline Score** - captures an athlete's standing within the NCAA competitive landscape (rank quality, gap from leader, recency, class year)
- **Olympic Readiness Score** - benchmarks each athlete directly against World Athletics "A" qualifying standards, incorporating multi-season development and career consistency

## Live App

**[Launch Chasing Gold](https://ss0ojw-quynh-phan.shinyapps.io/ChasingGold/)**

## Screenshots

### Athlete Tracker
![Athlete Tracker](screenshots/athlete_tracker.png)

### Olympic Candidate Board
![Olympic Candidate Board](screenshots/olympic_candidate_board.png)

### Program View
![Program View](screenshots/program_view.png)

## Data

- **Source:** [TFRRS](https://www.tfrrs.org/) (Track and Field Results Reporting System) — the official NCAA performance database
- **Scraped live** using R (`rvest` + `httr2`)
- **Seasons:** 2023, 2024, 2025, 2026
- **Coverage:** 7,451 athlete records | 328 D1 schools | Men & Women | All outdoor events
- **Fields:** Athlete name, school, gender, class year, event, season-best mark, NCAA rank, meet, date, wind

## Methodology

### Pipeline Score (0–100)
| Component | Weight | Description |
|-----------|--------|-------------|
| Rank Score | 60% | Normalized NCAA ranking within event |
| Gap Score | 25% | Distance from event leader |
| Recency Score | 10% | Rewards recent performances |
| Class Score | 5% | Slight bonus for underclassmen (development upside) |

### Olympic Readiness Score (0–100)
| Component | Weight | Description |
|-----------|--------|-------------|
| Olympic Gap Score | 45% | Proximity to World Athletics "A" standard |
| Pipeline Score | 30% | NCAA competitive standing |
| Seasons Score | 15% | Number of seasons on qualifying lists |
| Avg Pipeline Score | 10% | Career consistency across seasons |

### Tier Classification
| Tier | Score | Label |
|------|-------|-------|
| A | 85+ | Olympic Threat |
| B | 72–84 | Olympic Watchlist |
| C | 60–71 | Development Candidate |
| D | <60 | Long-Term Prospect |

## Features

- **Athlete Tracker** - Browse, filter, and export all 7,451 athletes with pipeline scores and tier classifications
- **Olympic Candidate Board** - Deep-dive profile cards with readiness breakdowns, season-over-season progression charts, and school rankings by event
- **Program View** - School-level rankings, gender mix analysis, and conference comparisons
- **Data Notes** - Transparent documentation of data sources and methodology
- **Live Data** - Scrapes TFRRS directly on first launch; caches results locally for instant subsequent loads

## Tech Stack

- **R / Shiny** - application framework
- **bslib** - UI theming (dark mode dashboard)
- **rvest + httr2** - live web scraping from TFRRS
- **plotly + ggplot2** - interactive visualizations
- **DT** - interactive data tables with export
- **dplyr / tidyr / purrr** - data wrangling

## Setup

### Prerequisites
- R >= 4.2
- RStudio or Posit Cloud

### Installation

1. Clone the repository:
   ```bash
   git clone https://github.com/quynhkylaphan/chasing-gold.git
   cd chasing-gold
   ```

2. Install required packages (the app will auto-install missing packages on first run, or install manually):
   ```r
   install.packages(c(
     "shiny", "bslib", "DT", "plotly", "ggplot2", "dplyr", "tidyr", "purrr",
     "stringr", "lubridate", "scales", "readr", "httr2", "rvest", "xml2",
     "glue", "tibble", "htmltools"
   ))
   ```

3. Run the app:
   ```r
   shiny::runApp()
   ```

The first launch will scrape TFRRS live (~1-2 minutes) and cache the data locally. Subsequent launches load instantly from cache.

## Project Structure

```
chasing-gold/
├── app.R                  # Main Shiny application (single-file)
├── tfrrs_cache.rds        # Cached TFRRS data (auto-generated on first run)
├── README.md
├── .gitignore
├── report/
│   └── Final_Project_Report.pdf
└── screenshots/
    ├── athlete_tracker.png
    ├── olympic_candidate_board.png
    └── program_view.png
```

## Team

This project was created for MGT 3600: Sports Analytics by me and two classmates, Emily and Aarchi.

## License

This project is for educational purposes. TFRRS data is publicly available and used for non-commercial academic analysis.
