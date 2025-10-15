#Plots and stats for 240614 - Ulp1-GFP NE intensity with pCUP-Cdc5 and either the Nup84-VH16 tether or not

#load packages
library(data.table)
library(tidyverse)
library(cowplot)
library(ggpubr)
library(systemfonts)
library(sinaplot)
library(ggforce)
library(rstatix)

#read in tidy dataframe
final.df <- fread("Figure_4_Panel_E/tables/240614_tidy_dataframe.csv")

#'Plot objective: Normalize to No Tether control sample mean. Facet plot by tether (with or without), compare Pre vs. Post for CuSO4 treatments. 

#make grouping variable combining timepoint and treatment
final.df <- final.df %>% 
  mutate(Group = paste(Time.point))
final.df$Group = factor(final.df$Group, levels = c("Pre", "Post"))

#Calculate mean value for "Pre" timepoint of control treated pCUP-Cdc5[KD] sample
final.df.means <- final.df %>% 
    group_by(Sample) %>% 
    filter(Time.point == "Pre") %>% 
    summarise_at(vars(NE.mean), mean) %>% 
    filter(Sample == "No Tether")

colnames(final.df.means) <- c("Sample", "Norm.NE.mean.pre")

#Normalize each data set to the "pre" mean value
final.df.norm <- final.df %>% 
  mutate(Norm.NE.mean = NE.mean/final.df.means$Norm.NE.mean.pre)

#remake plots with normalized data 
final.df.norm$Group = factor(final.df$Group, levels = c("Pre", "Post"))

ggplot(final.df.norm, aes(x=Group, y=Norm.NE.mean)) +
    geom_sina(aes(color=Sample), alpha=0.5, size=1.5, shape=16) +
    stat_summary(geom="pointrange", fun.data=mean_sd, position="dodge") +
    scale_y_continuous(breaks=c(0,0.5,1.0,1.5,2.0), limits=c(0,2)) +
    facet_wrap(vars(Sample)) +
    xlab("") +
    ylab("Normalized NE signal (a.u.)") +
    scale_color_manual(values = c("darkslateblue","deeppink2")) +
    theme_cowplot(font_size=10) +
    theme(legend.position = "none")
    # theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) #uncomment if want vertical to rotate tick labels
ggsave("Figure_4_Panel_E/plots/240614_Ulp1_Nup84Tether.pdf", width=3, height=3, units="in", useDingbats=FALSE)

#save out summary stats

summ_stats <- final.df.norm %>% 
    group_by(Group, Sample) %>% 
    get_summary_stats(Norm.NE.mean, type="common")
write.csv(summ_stats, "Figure_4_Panel_E/stats/240614_summary.csv")

#statistic comparisons - within Cdc5 and treatment groups, does the Nuc/NE change between timepoints?

#check normality by shapiro test
norm_check <- final.df.norm %>% 
    group_by(Group, Sample) %>% 
    shapiro_test(Norm.NE.mean)
norm_check
write.csv(norm_check, "Figure_4_Panel_E/stats/240614_shapiro.csv")

#data failed normality check. Do stats using non-parametric methods

#wilcoxon signed rank tests (paired non-parametric t-test) within Sample groups.
wilcox <- final.df.norm %>% 
    group_by(Sample) %>% 
    wilcox_test(Norm.NE.mean ~ Time.point, paired=TRUE)
wilcox

wilcox_between <- final.df.norm %>% 
  group_by(Time.point) %>% 
  wilcox_test(Norm.NE.mean ~ Sample, paired=FALSE)
wilcox_between

write.csv(wilcox, "Figure_4_Panel_E/stats/240614_wilcox.csv")
write.csv(wilcox_between, "Figure_4_Panel_E/stats/240614_wilcox_between.csv")
