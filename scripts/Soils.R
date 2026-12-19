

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



#ROL by fire age 

Soils_plot <- soils %>%
  mutate(
    Fire_age = case_when(
      Site %in% c("87", "SL85") ~ "1980s",
      Site %in% c("NL12", "TK12", "HL12") ~ "2012",
      Site %in% c("NL23", "VC23", "HL23") ~ "2023",
      TRUE ~ NA_character_
    )
  )

Soils_plot <- Soils_plot %>%
  mutate(
    ROL_mean = rowMeans(
      select(., ROL_1, ROL_2, ROL_3),
      na.rm = TRUE
    )
  )

ggplot(Soils_plot, aes(x = Fire_age, y = ROL_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "ROL",
    fill = "Burn severity"
  ) +
  scale_fill_manual(
    values = c(
      "UB" = "grey70",
      "MS" = "orange",
      "HS" = "firebrick"
    )
  ) +
  theme_classic() 


##PF depth by age and severity --- more complicated bc included >100

Soils_plot <- soils %>%
  mutate(
    Fire_age = case_when(
      Site %in% c("87", "SL85") ~ "1980s",
      Site %in% c("NL12", "TK12", "HL12") ~ "2012",
      Site %in% c("NL23", "VC23", "HL23") ~ "2023",
      TRUE ~ NA_character_
    )
  )

Soils_plot <- Soils_plot %>%
  mutate(
    across(
      c(TD_1, TD_2, TD_3),
      ~ as.numeric(ifelse(.x %in% c("<100", "<120"), 120, .x))
    ),
    TD_mean = rowMeans(pick(TD_1, TD_2, TD_3), na.rm = TRUE)
  )

Soils_plot <-Soils_plot$TD_1[Soils_plot$TD_1%in% c("<100", "<120")] <- 120
Soils_plot <-Soils_plot$TD_1[Soils_plot$TD_2%in% c("<100", "<120")] <- 120
Soils_plot <-Soils_plot$TD_1[Soils_plot$TD_3%in% c("<100", "<120")] <- 120

Soils_plot <- Soils_plot %>%
  mutate(
    across(c(TD_1, TD_2, TD_3), as.numeric),
    TD_mean = rowMeans(
      select(., TD_1, TD_2, TD_3),
      na.rm = TRUE
    )
  )
as.numeric(Soils_plot$TD_1)
as.numeric(Soils_plot$TD_2)
as.numeric(Soils_plot$TD_3)

str(Soils_plot[c("TD_1", "TD_2", "TD_3")])

Soils_plot <- Soils_plot %>%
  mutate(
    TD_mean = rowMeans(
      select(., TD_1, TD_2, TD_3),
      na.rm = TRUE
    )
  )

ggplot(Soils_plot, aes(x = Fire_age, y = TD_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "Thaw Depth",
    fill = "Burn severity"
  ) +
  scale_fill_manual(
    values = c(
      "UB" = "grey70",
      "MS" = "orange",
      "HS" = "firebrick"
    )
  ) +
  theme_classic() 




#OLT
Soils_plot$OLT <- as.numeric(as.character(Soils_plot$OLT))
ggplot(Soils_plot, aes(x = Fire_age, y = OLT, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "OLT",
    fill = "Burn severity"
  ) +
  scale_fill_manual(
    values = c(
      "UB" = "grey70",
      "MS" = "orange",
      "HS" = "firebrick"
    )
  ) +
  theme_classic() 


#Soil moisture 

Soils_plot$SM_1_adj <- as.numeric(as.character(Soils_plot$SM_1_adj))
Soils_plot$SM_2_adj <- as.numeric(as.character(Soils_plot$SM_2_adj))
Soils_plot$SM_3_adj <- as.numeric(as.character(Soils_plot$SM_3_adj))
Soils_plot <- Soils_plot %>%
  mutate(
    SM_mean = rowMeans(
      select(., SM_1_adj, SM_2_adj, SM_3_adj),
      na.rm = TRUE
    )
  )

ggplot(Soils_plot, aes(x = Fire_age, y = SM_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "Soil Moisture",
    fill = "Burn severity"
  ) +
  scale_fill_manual(
    values = c(
      "UB" = "grey70",
      "MS" = "orange",
      "HS" = "firebrick"
    )
  ) +
  theme_classic() 



Soils_plot$SM_1_volt <- as.numeric(as.character(Soils_plot$SM_1_volt))
Soils_plot$SM_2_volt <- as.numeric(as.character(Soils_plot$SM_2_volt))
Soils_plot$SM_3_volt <- as.numeric(as.character(Soils_plot$SM_3_volt))
Soils_plot <- Soils_plot %>%
  mutate(
    SM_mean_V = rowMeans(
      select(., SM_1_volt, SM_2_volt, SM_3_volt),
      na.rm = TRUE
    )
  )

ggplot(Soils_plot, aes(x = Fire_age, y = SM_mean_V, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "Soil Moisture",
    fill = "Burn severity"
  ) +
  scale_fill_manual(
    values = c(
      "UB" = "grey70",
      "MS" = "orange",
      "HS" = "firebrick"
    )
  ) +
  theme_classic() 

