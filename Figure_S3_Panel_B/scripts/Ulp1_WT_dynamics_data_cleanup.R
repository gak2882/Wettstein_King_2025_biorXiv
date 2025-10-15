# Data import and clean up for Ulp1 wildtype dynamics

# Load required packages
library(data.table)
library(tidyverse)
library(cowplot)
library(ggpubr)
library(systemfonts)
library(sinaplot)
library(ggforce)
library(rstatix)

# Read in figure design 
design <- fread("Figure_S3_Panel_B/Ulp1_WT_dynamics_design.csv")

files <- design$File
samples <- design$Sample
replicate <- design$Replicate

import <- function(x) {
  path <- paste0("Figure_S3_Panel_B/data/", x)
  df <- fread(path)
  return(df)
}

data <- lapply(files, import)
names(data) <- files

# Data cleanup 
cleanup <- function(x) {
  df <- x %>% mutate(Time.point = case_when(str_detect(Image, regex("frame_1")) ~ "Pre",
                                            str_detect(Image, regex("frame_2")) ~ "Anaphase",
                                            str_detect(Image, regex("frame_3")) ~ "Post",
                                            TRUE ~ "other"),
                     Nucleus.ID = str_remove(Image, pattern = "_substack.*"),
                     BAD = ifelse(is.na(BAD),0, BAD),
                     NE.average = Nuclear.Envelope/(WholeNuc.Area-Nucleoplasmic.Area), #divide Nuclear.Envelope signal by NE area (whole - nucleoplasmic)
                     Nuc.average = Nucleoplasm/Nucleoplasmic.Area, #divide nucleoplasmic signal by nucleoplasmic area
                     Norm.Nuc.NE.Ratio = Nuc.average/NE.average, #calculate area-normalized Nuc/NE ratio
                     Norm.NE.Nuc.Ratio = NE.average/Nuc.average) %>% #calculate area-normalized NE/Nuc ratio
    group_by(Nucleus.ID) %>% 
    add_tally() %>% 
    filter(!any(Nuclear.Envelope == 0 | BAD == 1 | Time.point == "other" | n != length(unique(.$Time.point)))) #remove any nuclei where NE is 0 from manually skipping in ImageJ, annotated as Bad, or not full set of images anlyzed for each timepoint. If any conditions met, then entire nucleus set is removed.
  return(df) 
}

cleandf<- lapply(data, cleanup)

combdf <- bind_rows(cleandf, .id = "Data.Set")

combdf <- combdf %>% 
  select(where(~ !(all(is.na(.)) | all(. == "")))) %>% #added selection to remove all columns with all NA/empty values, issue from reading in empty columns in csv file
  select(-V1) 

sampledf <- data.frame(files, samples, replicate)
colnames(sampledf) <- c("Data.Set", "Sample", "Replicate")

final.df <- left_join(combdf, sampledf)
final.df <- final.df %>% 
  mutate(Time.point = factor(Time.point, levels=c("Pre", "Anaphase", "Post"))) %>% 
  arrange(Time.point)

# Write out cleaned up, tidy dataframe
write.csv(final.df, "Figure_S3_Panel_B/tables/Ulp1_WT_dynamics_tidy_dataframe.csv")

