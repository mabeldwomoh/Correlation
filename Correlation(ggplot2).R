library(readxl)
my_d <- read_excel(file.choose())
head(my_d)
library(tidyverse)
ggplot(df, aes(x = reorder(Variety, % Survival), y = % Survival)) +
  geom_col() +
  coord_flip() +
  theme_classic() +
  labs(x = "Variety", y = "Survival (Green %)") 
  
  ggplot(my_d, aes(x = reorder(Variety, Survival_Pct), y = Survival_Pct)) +
    geom_col(fill="firebrick") +
    coord_flip() +
    theme_classic() +
    labs(x = "Variety", y = "Survival (Green %)")
  
    ggplot(my_d, aes(x = % Su, y = Damage_Pct, label = Variety)) +
      geom_point(size = 3) +
      geom_smooth(method = "lm", se = TRUE) +
      geom_text(vjust = -0.6, size = 3) +
      theme_classic() +
      labs(x = "% Cotyledon 2", y = "Survival (Green %)")
    
    ggplot(my_d, aes(x = Moist_Cotyledon2, y = Survival_Pct, label = Variety)) +
      geom_point(size = 1, color = "firebrick") +
      geom_smooth(method = "lm", se = TRUE, size = 0.5, color = "firebrick", fill = "pink") +
      geom_text(vjust = -0.6, size = 3) +
      theme_classic() +
      labs(x = "Moisture Percentage of Two Cotyledons", y = "Survival Percentage (% Green Stand Count)")
   
    cor.test(my_d$Moist_Cotyledon2, my_d$Survival_Pct)
    cor.test(my_d$Moist_Cotyledon2, my_d$Damage_Pct)
    
    df_long <- my_d 
      select(Variety, Survival_Pct, Damage_Pct) 
      pivot_longer(cols = c(Survival_Pct, Damage_Pct),
                   names_to = "Metric",
                   values_to = "Percent") 
      mutate(Metric = recode(Metric,
                             "Survival_pct" = "Survival (Green %)",
                             "Damage_pct" = "Damage (Brown %)"))
    
    ggplot(df_long, aes(x = Variety, y = Percent, fill = Metric)) +
      geom_col(position = position_dodge(width = 0.8)) +
      theme_classic() +
      labs(x = "Variety", y = "Percent (%)", fill = "") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
