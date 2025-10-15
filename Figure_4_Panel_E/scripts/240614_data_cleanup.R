#Data read in and clean up for 240614 - Ulp1-GFP NE intensity with pCUP-Cdc5 and either the Nup84-VH16 tether or not

library(data.table)
library(tidyverse)
library(cowplot)
library(ggpubr)
library(knitr)
library(systemfonts)
library(kableExtra)
library(sinaplot)
library(ggforce)
library(here)

# Data Input --------------------------------------------------------------
#read in 240614 design
figure.design <- fread("Figure_4_Panel_E/240614_design.csv")

#read in data
files <- figure.design$File
samples <- figure.design$Sample

import <- function(x) {
  path <- paste0("Figure_4_Panel_E/data/", x)
  df <- fread(path)
  return(df)
}

data <- lapply(files, import)
names(data) <- files

#data cleanup
cleanup <- function(x) {
  df <- x %>% mutate(Time.point = case_when(str_detect(Image, regex("frame_1")) ~ "Pre",
                                            str_detect(Image, regex("frame_2")) ~ "Post",
                                            TRUE ~ "other"),
                     Nucleus.ID = str_remove(Image, pattern = "_substack.*"),
                     BAD = ifelse(is.na(BAD),0, BAD),
                     NE.mean = Nuclear.Envelope/(WholeNuc.Area-Nucleoplasmic.Area),
                     Nuc.mean = Nucleoplasm/Nucleoplasmic.Area,
                     Norm.Nuc.NE.Ratio = Nuc.mean/NE.mean,
                     Norm.NE.Nuc.Ratio = NE.mean/Nuc.mean) %>% 
    group_by(Nucleus.ID) %>% 
    add_tally() %>% 
    filter(!any(Nuclear.Envelope == 0 | BAD == 1 | Nuc.Area <= 2.5 | Time.point == "other" | n != length(unique(.$Time.point))))
  return(df) 
}

cleandf<- lapply(data, cleanup)

combdf <- bind_rows(cleandf, .id = "Data.Set")
combdf <- combdf %>% 
  select(-V1)

sampledf <- data.frame(files, samples)
colnames(sampledf) <- c("Data.Set", "Sample")

final.df <- left_join(combdf, sampledf)

#write out cleaned up, tidy dataframe
write.csv(final.df, "Figure_4_Panel_E/tables/240614_tidy_dataframe.csv")
