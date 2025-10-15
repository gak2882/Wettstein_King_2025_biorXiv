# Ulp1 WT dynamics through meiosis I

# Load required packages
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

# -------------------Prep data for stats and plotting -------------------------------------
# Read in tidy dataframe
setwd(here())
tidyData <- fread("Figure_S3_Panel_B/tables/Ulp1_WT_dynamics_tidy_dataframe.csv")

final.df <- tidyData %>% 
  mutate(Group = paste(Sample, Replicate, sep="."))

# For each variable, normalize to the "Pre" timepoint of every replicate
final.df.means <- final.df %>% 
  group_by(Group, Sample, Replicate) %>% 
  filter(Time.point == "Pre") %>% 
  summarise_at(vars(NE.average, Nuc.average, Norm.Nuc.NE.Ratio), mean)

colnames(final.df.means) <- c("Group", "Sample", "Replicate", "NE.mean", "Nuc.mean", "Nuc.NE.Ratio.mean")

final.df.norm <- final.df %>%
  mutate(NE.average.bymean = NE.average / 
           final.df.means$NE.mean[match(Group, final.df.means$Group)]) %>% 
  mutate(Nuc.average.bymean = Nuc.average / 
           final.df.means$Nuc.mean[match(Group, final.df.means$Group)]) %>% 
  mutate(Nuc.NE.Ratio.bymean = Norm.Nuc.NE.Ratio / 
           final.df.means$Nuc.NE.Ratio.mean[match(Group, final.df.means$Group)])

# Confirm that normalization worked correctly
final.df.norm.means <- final.df.norm %>% 
  group_by(Sample, Replicate) %>% 
  filter(Time.point == "Pre") %>% 
  summarise_at(vars(Nuc.average.bymean, NE.average.bymean, Nuc.NE.Ratio.bymean), mean) 
print(final.df.norm.means)

final.df.norm$Sample <- factor(final.df.norm$Sample, levels = c("Nup60-GFP", "Ulp1-GFP", "Pom34-GFP"))
final.df.norm$Replicate <- factor(final.df.norm$Replicate, levels = c(1, 2, 3))
final.df.norm$Time.point <- factor(final.df.norm$Time.point, levels =c("Pre", "Anaphase", "Post"))

# Save out summary stats
final.df.norm_revfactor <- final.df.norm
final.df.norm_revfactor$Sample <- factor(final.df.norm_revfactor$Sample, levels = c("Pom34-GFP", "Ulp1-GFP","Nup60-GFP"))

summ_stats <- final.df.norm_revfactor %>% 
  group_by(Time.point, Sample, Replicate) %>% 
  get_summary_stats(NE.average.bymean, type="common") %>% 
  arrange(variable)
write.csv(summ_stats, "Figure_S3_Panel_B/stats/Ulp1WTDynamics_summary_byrep.csv")

# -------------- Plotting all replicates - NE.average.bymean ---------------------
summ_stats_NE <- summ_stats %>% 
  select(Time.point, Sample, Replicate, variable, mean, se) %>% 
  filter(variable == "NE.average.bymean")

ggplot(final.df.norm, 
       aes(x=Sample, y=NE.average.bymean, color=Sample)) +
  geom_sina(alpha=0.2, size=1, shape=16, position = position_dodge(width = 1)) +
  scale_color_manual(values=c("Pom34-GFP" = "#0d9d49",
                              "Ulp1-GFP" = "#2075b6",
                              "Nup60-GFP" = "darkorchid3")) +
  
  #Add hline
  geom_hline(
    data = . %>%
      group_by(Time.point) %>%
      filter(Sample == "Pom34-GFP") %>%
      summarise_at(c("NE.average.bymean"), list(line=mean)),
    mapping = aes(yintercept = line),
    color="black",
    linetype="dashed"
  ) +
  
  #Add means
  geom_point(
    data = summ_stats_NE, 
    aes(y = mean, shape = factor(Replicate)), 
    position = position_jitter(w = 0.1), 
    size = 1, 
    color = 'black'
  ) + 
  scale_shape_manual(values = c(0, 1, 2)) +
  
  facet_wrap(vars(Time.point)) +
  xlab("") +
  ylab("NE intensity (a.u.)") +
  scale_y_continuous(breaks=c(0,0.5,1,1.5), limits=c(0,1.5)) +
  theme_cowplot() +
  coord_flip() +
  theme(legend.position="none",
        strip.background = element_rect(fill=alpha("gray", 0.5)),
        axis.text.x = element_text(angle = 90, hjust = 1),
        strip.text = element_text(color = 'black', face='bold', size=14),
        strip.placement = "outside") # Move strips outside of y-axis
ggsave("Figure_S3_Panel_B/plots/Ulp1WTdynamics_allReps_NE.pdf", width=6, height=3, units="in", useDingbats = FALSE)

# -------------- Stats for means -------------------------
#Select just the means
summ_stats_means <- summ_stats %>% 
  select(Time.point, Sample, Replicate, variable, mean)

# Remove the pre time point, since this interferes with downstream stats
summ_stats_means_nopre <- summ_stats_means %>% 
  filter(Time.point != "Pre") 

#Assuming normality, since only three data points
anova_results <- summ_stats_means_nopre %>% 
  group_by(variable, Time.point) %>% 
  nest() %>% 
  mutate(
    anova = map(data, ~ aov(mean ~ Sample, data = .x)),
    tukey = map(anova, TukeyHSD)
  )

tukey_summary <- anova_results %>%
  mutate(
    tukey_summary = map(tukey, ~ tidy(.x))  # Extracting Tukey HSD results as a tibble
  ) %>%
  unnest(tukey_summary) %>% 
  select(variable, contrast, Time.point, estimate, conf.low, conf.high, adj.p.value) %>%
  arrange(variable, Time.point) %>% 
  # Split contrast column
  separate(contrast, into = c("Marker1", "Marker2"), sep = "-GFP-") %>%
  mutate(
    Marker1 = paste0(Marker1, "-GFP"),  # Add "-GFP" back to Marker1
  ) %>% 
  mutate(
    # Swap Marker1 and Marker2
    temp = Marker1,
    Marker1 = Marker2,
    Marker2 = temp
  ) %>%
  select(-temp) %>%  # Remove temporary column 
  # Select only Pom34-GFP comparisons 
  filter(Marker1 == "Pom34-GFP")  %>%
  mutate(adj.p.signif = case_when(adj.p.value <= 0.0001 ~ "****",
                                  adj.p.value <= 0.001 ~ "***",
                                  adj.p.value <= 0.01 ~ "**",
                                  adj.p.value <= 0.05 ~ "*",
                                  TRUE ~ "ns"))
# Print the summarized results
print(tukey_summary)
write.csv(tukey_summary, "Figure_S3_Panel_B/stats/Ulp1WTDynamics_tukey_means.csv")
