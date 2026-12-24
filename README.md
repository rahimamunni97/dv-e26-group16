# Why do students drop out?

This is my Shiny dashboard for the Data Visualization course (E26, group 16) at SDU.

I used a dataset of 4,424 students from a university in Portugal to look for early signs of dropout. The dashboard has 12 graphs, filters for course, gender, attendance and age, an animated graph, a graph made with AI, and a student flow graph that I drew in D3.js.

**Live version:** https://connect.posit.cloud/rahimamunni97/content/01a2a966-696f-e944-3acc-3a0a6add1211

## How to run it on your own computer

1. Install the packages once in R:
   ```r
   install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readr",
                      "ggplot2", "plotly", "scales", "DT", "forcats"))
   ```
2. Open `app.R` in RStudio and click **Run App**.

## What is in this folder

| File | What it does |
|---|---|
| `app.R` | The whole app: loads the data, builds the graphs and the filters |
| `data/students_clean.csv` | The cleaned data (made by my cleaning script `01_load_clean_first_graphs.R`) |
| `www/student_flow.js` | The D3.js student flow graph |
| `www/d3.min.js` | The D3 library (version 7), included so the app also works offline |
| `www/styles.css` | Colours and styles for the navigation bar and the D3 graph |
| `www/report.pdf` | My project report, downloadable from the Manual tab |
| `report/user_manual.md` | A short manual, used if the PDF is missing |
| `manifest.json` | Tells Posit Connect Cloud which packages to install |

## Data

Realinho, V. et al. (2021). *Predict Students' Dropout and Academic Success*. UCI Machine Learning Repository.
