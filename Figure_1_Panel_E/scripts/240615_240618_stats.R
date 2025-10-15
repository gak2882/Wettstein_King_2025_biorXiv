#Comparing Zip1 appearance/disappearance for WT and Nup60-GFP

library(data.table)
library(tidyverse)
library(cowplot)
library(ggpubr)
library(systemfonts)
library(sinaplot)
library(ggforce)
library(rstatix)
library(dplyr)
library(here)

#read in tidy dataframe
setwd(here())
tidyData <- fread("Figure_1_Panel_E/tables/240615_240618_Zip1_Summary_data.csv")


#Comparing WT and Nup60-delete by unpaired T-test
results_list <- list()
for(time in unique(tidyData$Time.point)) {
  df_subset <- tidyData %>% 
    filter(Time.point == time)
  t_test_result <- t.test(
    df_subset$Fail_rate[df_subset$Sample == "WT"],
    df_subset$Fail_rate[df_subset$Sample == "Nup60-delete"]
  )
  WT_fail_rate <- df_subset$Fail_rate[df_subset$Sample == "WT"]
  Nup60_delete_fail_rate <- df_subset$Fail_rate[df_subset$Sample == "Nup60-delete"]
  
  WT_se <- sd(WT_fail_rate) / sqrt(length(WT_fail_rate))
  Nup60_delete_se <- sd(Nup60_delete_fail_rate) / sqrt(length(Nup60_delete_fail_rate))
  
  # Store results
  results_list[[time]] <- data.frame(
    Time.point = time,
    p_value = t_test_result$p.value,
    WT_mean = mean(WT_fail_rate),
    WT_se = WT_se,
    Nup60_delete_mean = mean(Nup60_delete_fail_rate),
    Nup60_delete_se = Nup60_delete_se
  )
}
results <- do.call(rbind, results_list)
write.csv(results, "Figure_1_Panel_E/stats/240615_240618_ttest.csv")
