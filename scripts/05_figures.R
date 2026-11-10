#### Figure Creation ###
library(patchwork)
library(ggplot2)

cols<-c("Low"="skyblue", 
        "Moderately High"= "gold",
        "High"="red")

Log_Longevity_Plot <- ggplot(dat, aes(BinnedVul, 
                                      log_Longevity,
                                      fill=BinnedVul,
                                      colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Longevity")

Log_Age_of_Maturity_Plot <- ggplot(dat, aes(BinnedVul, log_AgeMat,
                                            fill=BinnedVul,
                                            colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Age at Maturity")

Log_Fecundity_Plot <- ggplot(dat, aes(BinnedVul, log_Fecundity,
                                      fill=BinnedVul,
                                      colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Fecundity")

Log_Length_Plot <-ggplot(dat, aes(BinnedVul, log_Length,
                                  fill=BinnedVul,
                                  colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Length")

Log_Longevity_Plot + Log_Age_of_Maturity_Plot+
  Log_Fecundity_Plot + Log_Length_Plot


##Plots with confidence intervals
Log_Longevity_Plot_CI <- ggplot(dat, aes(BinnedVul, 
                                         log_Longevity,
                                         fill=BinnedVul,
                                         colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  stat_summary(
    fun.data = mean_cl_normal,
    geom = "errorbar",
    colour = "black",
    width = 0.15,
    linewidth = 1
  ) +
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Longevity")

Log_Age_of_Maturity_Plot_CI <- ggplot(dat, aes(BinnedVul, log_AgeMat,
                                               fill=BinnedVul,
                                               colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  stat_summary(
    fun.data = mean_cl_normal,
    geom = "errorbar",
    colour = "black",
    width = 0.15,
    linewidth = 1
  ) +
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Age at Maturity")

Log_Fecundity_Plot_CI <- ggplot(dat, aes(BinnedVul, log_Fecundity,
                                         fill=BinnedVul,
                                         colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  stat_summary(
    fun.data = mean_cl_normal,
    geom = "errorbar",
    colour = "black",
    width = 0.15,
    linewidth = 1
  ) +
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Fecundity")

Log_Length_Plot_CI <-ggplot(dat, aes(BinnedVul, log_Length,
                                     fill=BinnedVul,
                                     colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  stat_summary(
    fun.data = mean_cl_normal,
    geom = "errorbar",
    colour = "black",
    width = 0.15,
    linewidth = 1
  ) +
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Length")

Log_Longevity_Plot_CI + Log_Age_of_Maturity_Plot_CI+
  Log_Fecundity_Plot_CI + Log_Length_Plot_CI