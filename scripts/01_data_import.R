library(readxl)
library(tidyverse)

getwd()
file_path <- "data/raw/country_wise_latest.xlsx"
file.exists(file_path)
covid_raw <- read_excel(file_path)
head(covid_raw)
dim(covid_raw)
names(covid_raw)