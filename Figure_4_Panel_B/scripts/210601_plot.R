#Plots and stats for 210601 - Ulp1-GFP NE intensity with Cdc5 KD or WT with CuSO4

#load packages
library(data.table)
library(tidyverse)
library(cowplot)
library(ggpubr)
library(systemfonts)
library(sinaplot)
library(ggforce)
library(rstatix)
library(here)

#read in tidy dataframe

final.df <- fread("Figure_4_Panel_B/tables/210601_tidy_dataframe.csv")

#'Plot objective: Normalize to pCUP-Cdc5KD control sample mean. Facet plot by Cdc5 group (KD or WT), compare Pre vs. Post for CuSO4 treatments. 

#make grouping variable combining timepoint and treatment
final.df <- final.df %>% 
  mutate(Group = paste(Time.point))
final.df$Group = factor(final.df$Group, levels = c("Pre", "Post"))

#Calculate mean value for "Pre" timepoint of control treated pCUP-Cdc5[KD] sample
final.df.means <- final.df %>% 
    group_by(Sample) %>% 
    filter(Time.point == "Pre") %>% 
    summarise_at(vars(NE.mean), mean) %>% 
    filter(Sample == "pCUP-Cdc5[KD]")

colnames(final.df.means) <- c("Sample", "Norm.NE.mean.pre")

#try normalizing each data set to the "pre" mean value
final.df.norm <- final.df %>% 
  mutate(Norm.NE.mean = NE.mean/final.df.means$Norm.NE.mean.pre)

#remake plots with normalized data 
final.df.norm$Group = factor(final.df$Group, levels = c("Pre", "Post"))

ggplot(final.df.norm, aes(x=Group, y=Norm.NE.mean)) +
    geom_sina(aes(color=Sample), alpha=0.5, size=2, shape=16) +
    stat_summary(geom="pointrange", fun.data=mean_sd, position="dodge") +
    scale_y_continuous(breaks=c(0,0.5,1.0,1.5,2.0), limits=c(0,2)) +
    facet_wrap(vars(Sample)) +
    xlab("") +
    ylab("Normalized NE signal (a.u.)") +
    scale_color_manual(values = c("darkslategrey", "darkslateblue")) +
    theme_cowplot(font_size=10) +
    theme(legend.position = "none") +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) #uncomment if want vertical to rotate tick labels
ggsave("Figure_4_Panel_B/plots/210601_Ulp1_Cdc5.pdf", width=5, height=4, units="in", useDingbats=FALSE)

#save out summary stats

summ_stats <- final.df.norm %>% 
    group_by(Group, Sample) %>% 
    get_summary_stats(Norm.NE.mean, type="common")
write.csv(summ_stats, "Figure_4_Panel_B/stats/210601_summary.csv")

#statistic comparisons - within Cdc5 and treatment groups, does the Nuc/NE change between timepoints?

#check normality by shapiro test
norm_check <- final.df.norm %>% 
    group_by(Group, Sample) %>% 
    shapiro_test(Norm.NE.mean)
norm_check
write.csv(norm_check, "Figure_4_Panel_B/stats/210601_shapiro.csv")

#data failed normality check. Do stats using non-parametric methods

#wilcoxon signed rank tests (paired non-parametric t-test) within Sample groups.
wilcox <- final.df.norm %>% 
    group_by(Sample) %>% 
    wilcox_test(Norm.NE.mean ~ Time.point, paired=TRUE)
wilcox
write.csv(wilcox, "Figure_4_Panel_B/stats/210601_wilcox.csv")
