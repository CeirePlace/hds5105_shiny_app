# Install packages if required
if (!require("shiny")) install.packages("shiny")
if (!require("shinydashboard")) install.packages("shinydashboard")
if(!require("shinycssloaders")) install.packages("shinycssloaders")
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("plotly")) install.packages("plotly")
if (!require("survival")) install.packages("survival")
if (!require("survminer")) install.packages("survminer")
if (!require("shinyWidgets")) install.packages("shinyWidgets")
if (!require("forcats")) install.packages("forcats")
if (!require("shinyjs")) install.packages("shinyjs")
if (!require("gtsummary")) install.packages("gtsummary")
if(!require("table1")) install.packages("table1")
if(!require("shinyhelper")) install.packages("shinyhelper")

# Load packages
library(shiny)
library(shinydashboard)
library(shinycssloaders)
library(tidyverse)
library(plotly)
library(survival)
library(survminer)
library(shinyWidgets)
library(forcats)
library(shinyjs)
library(gtsummary)
library(gt)
library(table1)
library(shinyhelper)

# Data 
dig.df <-read.csv("data/DIG.csv")

# Clean like in assignment 4 (option to add other variables)

# Select columns and convert to relevant datatype
dig.df <- dig.df %>% 
  select("ID", "TRTMT", "AGE", "RACE", "SEX", "EJF_PER", 
         "BMI", "KLEVEL", "CREAT", "CHFDUR",
         "NSYM", "DIABP", "SYSBP", "FUNCTCLS",
         "CHFETIOL", "PREVMI", "ANGINA", "DIABETES",
         "HYPERTEN", "DIGUSE", "DIURETK", "DIURET", 
         "KSUPP", "ACEINHIB", "NITRATES", "HYDRAL", 
         "VASOD", "DIGDOSE", "CVD", "WHF", "DIG", 
         "HOSP", "HOSPDAYS", "DEATH", "DEATHDAY", 
         "CVDDAYS", "WHFDAYS", "REASON") %>%
  mutate(ID = as.character(ID),
         TRTMT = as.factor(TRTMT),
         AGE = as.integer(AGE),
         RACE = as.factor(RACE),
         SEX = as.factor(SEX),
         EJF_PER = as.numeric(EJF_PER),
         BMI = as.numeric(BMI),
         KLEVEL = as.numeric(KLEVEL),
         CREAT = as.numeric(CREAT),
         CHFDUR = as.numeric(CHFDUR),
         NSYM = as.factor(NSYM),
         DIABP = as.numeric(DIABP),
         SYSBP = as.numeric(SYSBP),
         FUNCTCLS = as.factor(FUNCTCLS),
         CHFETIOL = as.factor(CHFETIOL),
         PREVMI = as.factor(PREVMI),
         ANGINA = as.factor(ANGINA),
         DIABETES = as.factor(DIABETES),
         HYPERTEN = as.factor(HYPERTEN),
         DIGUSE = as.factor(DIGUSE),
         DIURETK = as.factor(DIURETK),
         DIURET = as.factor(DIURET),
         KSUPP = as.factor(KSUPP),
         ACEINHIB = as.factor(ACEINHIB),
         NITRATES = as.factor(NITRATES),
         HYDRAL = as.factor(HYDRAL),
         VASOD = as.factor(VASOD),
         DIGDOSE = as.numeric(DIGDOSE),
         CVD = as.factor(CVD),
         WHF = as.factor(WHF),
         DIG = as.factor(DIG),
         HOSP = as.factor(HOSP),
         HOSPDAYS = as.integer(HOSPDAYS),
         DEATH = as.factor(DEATH),
         DEATHDAY = as.integer(DEATHDAY),
         CVDDAYS = as.integer(CVDDAYS),
         WHFDAYS = as.integer(WHFDAYS),
         REASON = as.factor(REASON)) %>%
  mutate(DEATHREASON = fct_na_value_to_level(REASON, level = "6")) %>%
  mutate(across(all_of(c("FUNCTCLS", "CHFETIOL", "PREVMI", "ANGINA", 
                         "HYPERTEN", "DIURET", "KSUPP", "VASOD")),
                ~ fct_na_value_to_level(as.factor(.x), level = "NA")))

# Label the factor variables in the data according to the code book
# and add months from randomisation to death or last follow-up
dig.df <- dig.df %>% 
  mutate(TRTMT = factor(TRTMT, levels = c(0,1), labels =c("Placebo", "Treatment")),
         RACE = factor(RACE, levels = c(1,2), labels = c("White", "Other")),
         SEX = factor(SEX, levels = c(1,2), labels = c("Male", "Female")),
         NSYM = factor(NSYM, levels = c(0:4), labels = c("0", "1", "2", "3", "≥4")),
         FUNCTCLS = factor(FUNCTCLS, levels = c(1:4, "NA"), labels = c("Class I", "Class II", "Class III", "Class IV", "NA")),
         CHFETIOL = factor(CHFETIOL, levels = c(1:6, "NA"), labels = c("Ischemic", "Hypertensive", "Valvular", "Idiopathic", "Alcohol related", "Other", "NA")),
         PREVMI = factor(PREVMI, levels = c(0,1, "NA"), labels = c("No", "Yes", "NA")),
         ANGINA = factor(ANGINA, levels = c(0,1, "NA"), labels = c("No", "Yes", "NA")),
         DIABETES = factor(DIABETES, levels = c(0,1), labels = c("No", "Yes")),
         HYPERTEN = factor(HYPERTEN, levels = c(0,1,"NA"), labels = c("No", "Yes", "NA")),
         DIGUSE = factor(DIGUSE, levels = c(0,1), labels = c("No", "Yes")),
         DIURETK = factor(DIURETK, levels = c(0,1), labels = c("No", "Yes")),
         DIURET = factor(DIURET, levels = c(0,1, "NA"), labels = c("No", "Yes", "NA")),
         KSUPP = factor(KSUPP, levels = c(0,1, "NA"), labels = c("No", "Yes", "NA")),
         ACEINHIB = factor(ACEINHIB, levels = c(0,1), labels = c("No", "Yes")),
         NITRATES = factor(NITRATES, levels = c(0,1), labels = c("No", "Yes")),
         HYDRAL = factor(HYDRAL, levels = c(0,1), labels = c("No", "Yes")),
         VASOD = factor(VASOD, levels = c(0,1, "NA"), labels = c("No", "Yes", "NA")),
         CVD = factor(CVD, levels = c(0,1), labels = c("No", "Yes")),
         WHF = factor(WHF, levels = c(0,1), labels = c("No", "Yes")),
         DIG = factor(DIG, levels = c(0,1), labels = c("No", "Yes")),
         HOSP = factor(HOSP, levels = c(0,1), labels = c("No", "Yes")),
         DEATH = factor(DEATH, levels = c(0,1), labels = c("No", "Yes")),
         DEATHREASON = factor(DEATHREASON, levels = c(1:6), labels = c("Worsening Heart Failure", "Other Cardiac", "Other Vascular", "Unknown", "Non cardiac, nonvascular cause", "Alive"))) %>% # Death = Yes, Alive = No
  mutate(DEATH_month = round(DEATHDAY/30), CVD_month = round(CVDDAYS/30), 
         WHF_month = round(WHFDAYS/30))

#Labelling Variables
label(dig.df$ID) <- "Patient ID"
label(dig.df$TRTMT) <- "Treatment Group"
label(dig.df$AGE) <- "Age (years)"
label(dig.df$RACE) <- "Ethnicity"
label(dig.df$SEX) <- "Sex"
label(dig.df$EJF_PER) <- "Ejection Fraction (%)"
label(dig.df$BMI) <- "BMI (kg/m²)"
label(dig.df$KLEVEL) <- "Serum Potassium Level (mmol/L)"
label(dig.df$CREAT) <- "Serum Creatinine (mg/dL)"
label(dig.df$CHFDUR) <- "Duration of Congestive Heart Failure (CHF) (months)"
label(dig.df$NSYM) <- "Number of Symptoms of CHF"
label(dig.df$DIABP) <- "Diastolic BP (mmHg)"
label(dig.df$SYSBP) <- "Systolic BP (mmHg)"
label(dig.df$FUNCTCLS) <- "NYHA Class"
label(dig.df$CHFETIOL) <- "Etiology of CHF"
label(dig.df$PREVMI) <- "Previous Myocardial Infarction"
label(dig.df$ANGINA) <- "Current Angina"
label(dig.df$DIABETES) <- "History of Diabetes"
label(dig.df$HYPERTEN) <- "Hypertension"
label(dig.df$DIGUSE) <- "Previous Digoxin Use"
label(dig.df$DIURETK) <- "Potassium Sparing Diuretics"
label(dig.df$DIURET) <- "Other Diuretics"
label(dig.df$KSUPP) <- "Potassium Supplements"
label(dig.df$ACEINHIB) <- "ACE Inhibitors"
label(dig.df$NITRATES) <- "Nitrates"
label(dig.df$HYDRAL) <- "Hydralazine"
label(dig.df$VASOD) <- "Other Vasodilators"
label(dig.df$DIGDOSE) <- "Dose of Digoxin/Placebo Prescribed"
label(dig.df$CVD) <- "Cardiovascular Disease"
label(dig.df$WHF) <- "Worsening Heart Failure"
label(dig.df$DIG) <- "Digoxin Toxicity"
label(dig.df$HOSP) <- "Any Hospitalisation"
label(dig.df$HOSPDAYS) <- "Days randomization to First of Any Hospitalisation"
label(dig.df$DEATHDAY) <- "Days till last followup or death"
label(dig.df$CVDDAYS) <- "Days randomization to First CVD Hosp"
label(dig.df$WHFDAYS) <- "Days randomization to First WHF Hosp"
label(dig.df$DEATHREASON) <- "Cause of Death"

colour1<- "#A2CD5A"
colour2<- "#CD661D"
colour3<- "#333333"