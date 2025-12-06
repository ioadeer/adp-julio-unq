# Formateando datos del experimento del Bambu

# Dependencias ------------------------------------------------------------
library(dplyr)
library(ggpubr)
library(tidyverse)

data_exp.tbl <- read.csv(file='2025-analysis/ResultsData/DResults-no-outliers.csv', sep = ',')
data_exp.tbl <- data_exp.tbl %>%
  mutate(subject = subject+ 24)
data_control.tbl <- read.csv(file='2025-analysis/ResultsData/DResults-bambu.csv', sep = ',')

data_all <- rbind(data_exp.tbl,data_control.tbl)

write.csv(data_all, './2025-analysis/ResultsData/DResults-exp-control.csv')
