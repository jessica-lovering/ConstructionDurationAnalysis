setwd("~/Documents/Analysis/Duration_Analysis")


library(tidyr)

df1yr <-read.csv('TPES_CAGR.csv', heade = TRUE)

df1yr_long <- df1yr %>%
  pivot_longer(
    cols = -Country,
    names_to = "year",
    names_prefix = "X",
    names_transform = list(year = as.integer),
    values_to = "TPES1yrCAGR"
  )

df5yr <-read.csv('TPES_5yCAGR.csv', heade = TRUE)

df5yr_long <- df5yr %>%
  pivot_longer(
    cols = -Country,
    names_to = "year",
    names_prefix = "X",
    names_transform = list(year = as.integer),
    values_to = "TPES5yrCAGR"
  )

el1yr <-read.csv('Elec_CAGR.csv', header = TRUE)

el1yr_long <- el1yr %>%
  pivot_longer(
    cols = -Country,
    names_to = "year",
    names_prefix = "X",
    names_transform = list(year = as.integer),
    values_to = "Elec1yrCAGR"
  )

el5yr <-read.csv('Elec_5yCAGR.csv', header = TRUE)

el5yr_long <- el5yr %>%
  pivot_longer(
    cols = -Country,
    names_to = "year",
    names_prefix = "X",
    names_transform = list(year = as.integer),
    values_to = "Elec5yrCAGR"
  )

data <- data %>%
  mutate(year_int = floor(ConstYr))

#Merge in energy data
data <- data %>%
  left_join(df1yr_long, by = c("Country", "year_int" = "year"))
data <- data %>%
  left_join(df5yr_long, by = c("Country", "year_int" = "year"))
data <- data %>%
  left_join(el1yr_long, by = c("Country", "year_int" = "year"))
data <- data %>%
  left_join(el5yr_long, by = c("Country", "year_int" = "year"))

write.csv(data, file = "cleandata02-27.csv",row.names = FALSE)
