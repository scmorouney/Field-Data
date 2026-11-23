

library(dplyr)
library(ggplot2)



soils <- read.csv("Data/Soils(DATA).csv")

head(soils)


ROL_unburned<- soils %>%
  filter(Severity %in% "UB")

as.numeric(ROL_unburned$ROL_1)
ROL_burned_MS<- soils %>%
  filter(Severity %in% "MS")
ROL_burned_HS<- soils %>%
  filter(Severity %in%  "HS")

ROL_UB_mean <- mean(ROL_unburned$ROL_1, na.rm = TRUE)
ROL_UB_mean
ROL_MS_mean<- mean(ROL_burned_MS$ROL_1, na.rm = TRUE)
ROL_MS_mean
ROL_HS_mean<- mean(ROL_burned_HS$ROL_1, na.rm = TRUE)
ROL_HS_mean

plot(ROL_unburned$ROL_1, )
plot(ROL_burned$ROL_1)
