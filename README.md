# Why do students drop out? Shiny dashboard (DV E26, group 16)

## Run it
1. Install once in R:
   install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readr", "ggplot2",
                      "plotly", "scales", "DT", "forcats"))
2. Open app.R in RStudio and press "Run App" (or shiny::runApp("dashboard")).

## Files
- app.R                   the whole app: data prep, 11 R graphs, filters, downloads
- data/students_clean.csv written by ../01_load_clean_first_graphs.R
- www/student_flow.js     graph 12, the custom D3.js flow (hand-written)
- www/d3.min.js           D3 v7.9.0, bundled so the app works offline
- www/styles.css          small styles for the D3 graph
- report/user_manual.md   served by "Download report" until www/report.pdf exists

## Before submitting
- Export the final report to PDF and save it as www/report.pdf.
- Publish to Posit Connect Cloud (lecture 5 / exercise 6) and put the link in the report.
