setwd("//home.uvic.ca/spenserm/Desktop/FieldData Analysis")

library(dplyr)
library(ggplot2)
library(forcats)

#load in shrub dataset -edit

shrubs<- read.csv("ShrubTraits.csv")

shrubs<- shrubs %>%
  mutate(Severity= case_when(
    Severity == "HS" ~ "High Severity",
    Severity == "MS" ~ "Medium Severity",
    Severity == "UB" ~ "Unburned"
  ))

#shrubs.grouped<- shrubs %>%
  #mutate(type=fct_collapse(Severity, 
       #                    Burned = c("MS", "HS"),
       #                    Unburned = "UB"))

#create deciduous shrub column
shrubs.grouped<- shrubs %>%
  mutate(Decid_Shrub_Cov = Bet_Cov + Aln_Cov + Sal_Cov )

#subsetting shrub data by fire year 

Shrubs_80s<- shrubs %>%
  filter(Site %in% c("87", "SL85"))

Shrubs_2012<- shrubs%>%
  filter(Site %in% c("NL12", "TK12", "HL12"))

Shrubs_2023<-shrubs %>%
  filter(Site %in% c("NL23", "VC23", "HL23"))


#grouped
Shrubs_80sgrouped<- shrubs.grouped %>%
  filter(Site %in% c("87", "SL85"))

Shrubs_2012grouped<- shrubs.grouped%>%
  filter(Site %in% c("NL12", "TK12", "HL12"))

Shrubs_2023grouped<-shrubs.grouped %>%
  filter(Site %in% c("NL23", "VC23", "HL23"))


#all deciduous shrub cover
ShrubsBet_Plot<- ggplot(shrubs.grouped, aes(x=Severity, y=Decid_Shrub_Cov, fill = Severity))+geom_boxplot()  + scale_fill_manual(values=c("red", "orange", "darkgreen")) + guides(fill = "none") + xlab('Severity') + ylab('Deciduous Shrub % Cover')
ShrubsBet_Plot

ShrubsBet_Plot_80s<- ggplot(Shrubs_80sgrouped, aes(x=Severity, y=Decid_Shrub_Cov, fill = Severity))+geom_boxplot(outlier.shape = NA)+ theme(axis.title = element_text(size = 16), axis.text = element_text(size = 14), axis.title.x = element_blank())+ scale_fill_manual(values=c("red", "orange", "darkgreen")) + guides(fill = "none") + xlab('Severity') + ylab('Deciduous Shrub % Cover')
ShrubsBet_Plot_80s

ShrubsBet_Plot_2012<- ggplot(Shrubs_2012grouped, aes(x=Severity, y=Decid_Shrub_Cov, fill = Severity))+geom_boxplot()+ scale_fill_manual(values=c("red", "orange", "darkgreen")) + guides(fill = "none") + xlab('Severity') + ylab('Deciduous Shrub % Cover')
ShrubsBet_Plot_2012

ShrubsBet_Plot_2023<- ggplot(Shrubs_2023grouped, aes(x=Severity, y=Decid_Shrub_Cov, fill = Severity))+geom_boxplot()+ scale_fill_manual(values=c("red", "orange", "darkgreen")) + guides(fill = "none") + xlab('Severity') + ylab('Deciduous Shrub % Cover')
ShrubsBet_Plot_2023

#looking at betula cover
ShrubsBet_Plot<- ggplot(shrubs, aes(x=Severity, y=Bet_Cov))+geom_boxplot()
ShrubsBet_Plot

ShrubsBet_Plot_80s<- ggplot(Shrubs_80s, aes(x=Severity, y=Bet_Cov))+geom_boxplot()
ShrubsBet_Plot_80s

ShrubsBet_Plot_2012<- ggplot(Shrubs_2012, aes(x=Severity, y=Bet_Cov))+geom_boxplot()
ShrubsBet_Plot_2012

ShrubsBet_Plot_2023<- ggplot(Shrubs_2023, aes(x=Severity, y=Bet_Cov))+geom_boxplot()
ShrubsBet_Plot_2023


#general burned - no severity

ShrubsBetgrouped_Plot<- ggplot(shrubs.grouped, aes(x=type, y=Bet_Cov))+geom_boxplot()
ShrubsBetgrouped_Plot

ShrubsBet_Plot_80sgrouped<- ggplot(Shrubs_80sgrouped, aes(x=type, y=Bet_Cov))+geom_boxplot()
ShrubsBet_Plot_80sgrouped

ShrubsBet_Plot_2012grouped<- ggplot(Shrubs_2012grouped, aes(x=type, y=Bet_Cov))+geom_boxplot()
ShrubsBet_Plot_2012grouped

ShrubsBet_Plot_2023grouped<- ggplot(Shrubs_2023grouped, aes(x=type, y=Bet_Cov))+geom_boxplot()
ShrubsBet_Plot_2023grouped


#looking at salix cover
ShrubsSal_Plot<- ggplot(shrubs, aes(x=Severity, y=Sal_Cov))+geom_boxplot()
ShrubsSal_Plot

ShrubsSal_Plot_80s<- ggplot(Shrubs_80s, aes(x=Severity, y=Sal_Cov))+geom_boxplot()
ShrubsSal_Plot_80s

ShrubsSal_Plot_2012<- ggplot(Shrubs_2012, aes(x=Severity, y=Sal_Cov))+geom_boxplot()
ShrubsSal_Plot_2012

ShrubsSal_Plot_2023<- ggplot(Shrubs_2023, aes(x=Severity, y=Sal_Cov))+geom_boxplot()
ShrubsSal_Plot_2023



#general burned - no severity

ShrubsSalgrouped_Plot<- ggplot(shrubs.grouped, aes(x=type, y=Sal_Cov))+geom_boxplot()
ShrubsSalgrouped_Plot

ShrubsSal_Plot_80sgrouped<- ggplot(Shrubs_80sgrouped, aes(x=type, y=Sal_Cov))+geom_boxplot()
ShrubsSal_Plot_80sgrouped

ShrubsSal_Plot_2012grouped<- ggplot(Shrubs_2012grouped, aes(x=type, y=Sal_Cov))+geom_boxplot()
ShrubsSal_Plot_2012grouped

ShrubsSal_Plot_2023grouped<- ggplot(Shrubs_2023grouped, aes(x=type, y=Sal_Cov))+geom_boxplot()
ShrubsSal_Plot_2023grouped



#looking at rhod cover
ShrubsRhod_Plot<- ggplot(shrubs, aes(x=Severity, y=Rhod_Cov))+geom_boxplot()
ShrubsRhod_Plot

ShrubsRhod_Plot_80s<- ggplot(Shrubs_80s, aes(x=Severity, y=Rhod_Cov))+geom_boxplot()
ShrubsRhod_Plot_80s

ShrubsRhod_Plot_2012<- ggplot(Shrubs_2012, aes(x=Severity, y=Rhod_Cov))+geom_boxplot()
ShrubsRhod_Plot_2012

ShrubsRhod_Plot_2023<- ggplot(Shrubs_2023, aes(x=Severity, y=Rhod_Cov))+geom_boxplot()
ShrubsRhod_Plot_2023


#general burned - no severity

ShrubsRhodgrouped_Plot<- ggplot(shrubs.grouped, aes(x=type, y=Rhod_Cov))+geom_boxplot()
ShrubsRhodgrouped_Plot

ShrubsRhod_Plot_80sgrouped<- ggplot(Shrubs_80sgrouped, aes(x=type, y=Rhod_Cov))+geom_boxplot()
ShrubsRhod_Plot_80sgrouped

ShrubsRhod_Plot_2012grouped<- ggplot(Shrubs_2012grouped, aes(x=type, y=Rhod_Cov))+geom_boxplot()
ShrubsRhod_Plot_2012grouped

ShrubsRhod_Plot_2023grouped<- ggplot(Shrubs_2023grouped, aes(x=type, y=Rhod_Cov))+geom_boxplot()
ShrubsRhod_Plot_2023grouped




#SHRUB HEIGHTS!!!


shrubs<- read.csv("Data/ShrubTraits.csv")



Shrub_plot <- shrubs %>%
  mutate(
    Fire_age = case_when(
      Site %in% c("87", "SL85") ~ "1980s",
      Site %in% c("NL12", "TK12", "HL12") ~ "2012",
      Site %in% c("NL23", "VC23", "HL23") ~ "2023",
      TRUE ~ NA_character_
    )
  )


#bet
Shrub_plot_bet <- Shrub_plot %>%
  mutate(
    height_mean = rowMeans(
      select(., Bet_H1, Bet_H2, Bet_H3),
      na.rm = TRUE
    )
  )

ggplot(Shrub_plot_bet, aes(x = Fire_age, y = height_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "betula height (cm)",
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


#sal

Shrub_plot <- Shrub_plot %>%
  mutate(across(c(Sal_H1, Sal_H2, Sal_H3), as.numeric))
Shrub_plot_sal <- Shrub_plot %>%
  mutate(
    height_mean = rowMeans(
      select(., Sal_H1, Sal_H2, Sal_H3),
      na.rm = TRUE
    )
  )

ggplot(Shrub_plot_sal, aes(x = Fire_age, y = height_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "salix height (cm)",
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




#rhod

Shrub_plot <- Shrub_plot %>%
  mutate(across(c(Rhod_H1, Rhod_H2, Rhod_H3), as.numeric))

Shrub_plot_rhod <- Shrub_plot %>%
  mutate(
    height_mean = rowMeans(
      select(., Rhod_H1, Rhod_H2, Rhod_H3),
      na.rm = TRUE
    )
  )

ggplot(Shrub_plot_rhod, aes(x = Fire_age, y = height_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "rhododendron height (cm)",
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


#STEM DIAMETERS

Shrub_plot <- Shrub_plot %>%
  mutate(across(c(Bet_D1, Bet_D2, Bet_D3), as.numeric))
#bet
Shrub_plot_bet <- Shrub_plot %>%
  mutate(
    diam_mean = rowMeans(
      select(., Bet_D1, Bet_D2, Bet_D3),
      na.rm = TRUE
    )
  )

ggplot(Shrub_plot_bet, aes(x = Fire_age, y = diam_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "betula diam (cm)",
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


#sal

Shrub_plot <- Shrub_plot %>%
  mutate(across(c(Sal_D1, Sal_D2, Sal_D3), as.numeric))
#bet
Shrub_plot_bet <- Shrub_plot %>%
  mutate(
    diam_mean = rowMeans(
      select(., Sal_D1, Sal_D2, Sal_D3),
      na.rm = TRUE
    )
  )

ggplot(Shrub_plot_bet, aes(x = Fire_age, y = diam_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "salix diam (cm)",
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


#rhod

Shrub_plot <- Shrub_plot %>%
  mutate(across(c(Rhod_D1, Rhod_D2, Rhod_D3), as.numeric))
#bet
Shrub_plot_bet <- Shrub_plot %>%
  mutate(
    diam_mean = rowMeans(
      select(., Rhod_D1, Rhod_D2, Rhod_D3),
      na.rm = TRUE
    )
  )

ggplot(Shrub_plot_bet, aes(x = Fire_age, y = diam_mean, fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "rhododendron diam (cm)",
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





##LEAF WEIGHTS##

weight<- read.csv("LeafWeights.csv")

weight_plot <- weight %>%
  mutate(
    Fire_age = case_when(
      Site %in% c("87", "SL85") ~ "1980s",
      Site %in% c("NL12", "TK12", "HL12") ~ "2012",
      Site %in% c("NL23", "VC23", "HL23") ~ "2023",
      TRUE ~ NA_character_
    )
  )

#bet
weight_bet<- weight_plot %>%
  filter(Species %in% "Bet")


ggplot(weight_bet, aes(x = Fire_age, y = Weight..g., fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "weight (g)",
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


#Sal


weight_sal<- weight_plot %>%
  filter(Species %in% "Sal")


ggplot(weight_sal, aes(x = Fire_age, y = Weight..g., fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "weight (g)",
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


#rhod

weight_rhod<- weight_plot %>%
  filter(Species %in% "Rhod")


ggplot(weight_rhod, aes(x = Fire_age, y = Weight..g., fill = Severity)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Fire age",
    y = "weight (g)",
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







