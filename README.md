# HDS5105 DIG Shiny App

Interactive Shiny dashboard exploring patient characteristics and outcomes from the Digitalis Investigation Group (DIG) trial.

**Live app:** [https://ceire-burke.shinyapps.io/hds5105_shiny_app/](https://ceire-burke.shinyapps.io/hds5105_shiny_app/)

## Features
- Filter patients by demographics, medical history and medication.
- Compared demographics between treatment arms
- Monthly risk and Kaplan-Meier plots for death, cardiovascular disease and worsening heart failure hospitalisation
- Risk difference and hazard ratio tables


## How to Run
1. Clone this repo
2. Open app.R in Rstudio and click Run App


## Structure
| File | Contents |
|------|----------|
| `app.R` | Loads the other files and launches the app |
| `global.R` | Packages, data loading & cleaning |
| `about.R` | About page |
| `demographics.R` | Sidebar, demographics filters & Patients page |
| `outcomes.R` | Outcomes page |
| `ui_main.R` | main UI |
| `sever_main.R` | main Server |

## Data
- Data comes from `data\DIG.csv` and is available in data folder
- In order to create an anonymous dataset that protects patient confidentiality, most variables have been permuted over the set of patients within treatment group.

## Reference

Digitalis Investigation Group, (1997). The effect of digoxin on mortality and morbidity in patients with heart failure. *New England Journal of Medicine, 336(8),* pp.525-533.

## Authors 
- Sara Bartolo 
- Céire Burke
