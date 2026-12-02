dim(covid_raw)
nrow(covid_raw)
ncol(covid_raw)

str(covid_raw)
#or we can use this :
glimpse(covid_raw)

sapply(covid_raw, class)
summary(covid_raw)
unique(covid_raw$`WHO Region`)
n_distinct(covid_raw$`WHO Region`)
covid_raw %>% count(`WHO Region`, sort = TRUE)