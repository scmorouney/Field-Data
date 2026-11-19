

library(dplyr)
library(ggplot2)



soils <- read.csv("Data/Soils(DATA).csv")

head(soils)


ROL_burned<- soils %>%
  filter(Severity %in% "UB")
ROL_unburned<- soils %>%
  filter(Severity %in% c("MS", "HS"))

ROL_UB_mean <- mean(ROL_burned$ROL_1)
ROL_UB_mean
