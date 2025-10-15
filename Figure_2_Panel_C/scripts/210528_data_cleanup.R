#Data clean up for 210528 - compare Ulp1-GFP localization in WT vs. Nup60-delete

library(data.table)
library(tidyverse)
library(here)

#read in design

fig.design <- fread("Figure_2_Panel_C/210528_design.csv")

#read in data
files <- fig.design$File
group <- fig.design$Group

import <- function(x) {
  path <- paste0("Figure_2_Panel_C/data/", x)
  df <- fread(path)
  return(df)
}

data <- lapply(files, import)
names(data) <- files

df <- plyr::ldply(data, data.frame)

cleanup <- function(x) {
  df <- x %>% mutate(Nucleus.ID = str_remove(Image, pattern = "_substack.*"),
                     BAD = ifelse(is.na(BAD),0, BAD),
                     NE.mean = Nuclear.Envelope/(WholeNuc.Area-Nucleoplasmic.Area),
                     Nuc.mean = Nucleoplasm/Nucleoplasmic.Area,
                     Norm.Nuc.NE.Ratio = Nuc.mean/NE.mean,
                     Norm.NE.Nuc.Ratio = NE.mean/Nuc.mean) %>% 
    group_by(Nucleus.ID) %>% 
    filter(!any(Nuclear.Envelope == 0 | BAD == 1 | Nuc.Area <= 2.5 ))
  return(df) 
}

#make clean df
cleandf<- cleanup(df) %>% select(-V1) %>% dplyr::rename(Data.Set = .id)

#make and join sample and data set IDs
sampledf <- data.frame(files, group)
colnames(sampledf) <- c("Data.Set", "Group")

final.df <- left_join(cleandf, sampledf)

#write out csv tidy data
write.csv(final.df, "Figure_2_Panel_C/tables/210528_tidy_data.csv")
