setwd("~/Documents/Analysis/Duration_Analysis")

library(dplyr)
library(ggplot2)
library(stringr)
library(readxl)
library(glmnet)
library(rpart)
library(rpart.plot)

data <-read.csv('cleandata03-03.csv')

df2 <- data %>%
  filter(Multi_Acc >= 2)

data <- data %>%
  mutate(
    N_GridDur = if_else(MWnet < 210, NA_real_, N_GridDur)
  )

#Overlapping histogram for multi_accident
ggplot(
  data |> dplyr::filter(is.finite(GridDur)),
  aes(x = GridDur, fill = factor(Multi_Acc))
) +
  geom_histogram(
    bins = 30,
    position = "identity",
    alpha = 0.5
  ) +
coord_cartesian(xlim = c(0, 20)) +
  xlab("Construction Duration (Years)") +
  ylab("Number of Reactors") +
  ggtitle("Effect of Accident Interruption on Construction")

#Box and whiskers for Multi_Acc
ggplot(data, aes(x = factor(Multi_Acc), y = GridDur)) +
  geom_boxplot()+
  xlab("Number of Major Accidents During Construction") +
  ylab("Construction Duration (Years)") +
  ggtitle("Effect of Accident Interruption on Construction")

#Box and whiskers by Designer
ggplot(data, aes(x = reorder(Designer, GridDur, FUN = median), y = GridDur)) +
  geom_boxplot()+
  xlab("Reactor Designer") +
  ylab("Construction Duration (Years)")

#Box and whiskers by Country for top fleets
df_over10 <- data %>%
  group_by(Country) %>%
  filter(n() > 10) %>%
  ungroup()

ggplot(df_over10, aes(x = reorder(Country, GridDur, FUN = median), y = GridDur)) +
  geom_boxplot()+
  xlab("Country") +
  ylab("Construction Duration (Years)")

df_ZeroAcc <- data %>%
  filter(Multi_Acc == 0)
ggplot(df_ZeroAcc, aes(x = ConstYr, y = N_GridDur)) +
  geom_point()+
  geom_smooth(method = "lm", se = FALSE)+
  coord_cartesian(ylim = c(0, 20)) +
  xlab("Year of Construction Start") +
  ylab("Normalized Construction Duration (years/GW)") +
  ggtitle("Reactors Unaffected by Major Accidents")





