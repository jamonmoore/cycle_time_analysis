# Feature Cycle Time Analysis

An R Shiny app for exploring how long features take to deliver, from a Jira-style Excel export.

## What it shows
- Features completed by aging bucket (<45d, 45-89d, 90-134d, and so on)
- Duration by leader, split into under 90 days vs 90+ days
- Allocations by feature
- Filters for program increment, Jira project, ART, leader, and individual features

## Input
Upload an Excel workbook with a sheet named `Feature Cycle Time - All`. Column headers are normalized (spaces become underscores). No data is included in this repo.

## Run it
```r
install.packages(c("shiny", "readxl", "dplyr", "ggplot2", "ggbeeswarm"))
shiny::runApp()
```

## How AI was used
Built iteratively with Claude: I described what I wanted, reviewed the results, and refined it over many rounds. I write R myself, so I also edited and extended the code by hand along the way.
