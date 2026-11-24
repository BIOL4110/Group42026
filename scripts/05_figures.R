#### Figure Creation ###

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
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Longevity (years)")

Log_Age_of_Maturity_Plot <- ggplot(dat, aes(BinnedVul, log_AgeMat,
                                            fill=BinnedVul,
                                            colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Age at Maturity (years)")

Log_Fecundity_Plot <- ggplot(dat, aes(BinnedVul, log_Fecundity,
                                      fill=BinnedVul,
                                      colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Fecundity (eggs/cycle)")

Log_Length_Plot <-ggplot(dat, aes(BinnedVul, log_Length,
                                  fill=BinnedVul,
                                  colour=BinnedVul)) +
  geom_boxplot(alpha=0.5, colour = 'black') +
  geom_jitter(aes(fill=BinnedVul),shape=21, colour='black', width=0.15,size=2,stroke=0.7)+
  scale_fill_manual(values=cols)+
  scale_colour_manual(values=cols)+
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Length (cm)")

Log_Longevity_Plot + Log_Age_of_Maturity_Plot+
  Log_Fecundity_Plot + Log_Length_Plot

#ggsave("LogPlots.png")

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
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Longevity (years)")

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
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Age at Maturity (years)")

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
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Fecundity (eggs/cycle)")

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
  theme_classic(base_size = 15)+
  theme(legend.position = "none")+
  labs(x="Vulnerability Category",
       y="Log Length (cm)")

Log_Longevity_Plot_CI + Log_Age_of_Maturity_Plot_CI+
  Log_Fecundity_Plot_CI + Log_Length_Plot_CI
#ggsave("LogPlotsCI.png")

### MANOVA Plots ###
log_length_MANOVA<-40.891
log_longevity_MANOVA<-54.307
log_AgeMat_MANOVA<-37.867
log_Fecundity_MANOVA<-12.883

df_MANOVA<-data.frame(variable=c("Body Length (cm)", 'Longevity (years)', 'Age at Maturity (years)', 'Fecundity (eggs/cycle)'),
                      F_value=c(log_length_MANOVA, log_longevity_MANOVA, 
                                log_AgeMat_MANOVA, log_Fecundity_MANOVA))

# Order bars from highest to lowest F_value
df_MANOVA$variable <- factor(df_MANOVA$variable, levels = df_MANOVA$variable[order(-df_MANOVA$F_value)])

# Highlight the lowest value
df_MANOVA$highlight <- df_MANOVA$F_value == min(df_MANOVA$F_value)

ggplot(df_MANOVA, aes(x = variable, y = F_value, fill = highlight)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = round(F_value, 1)), vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("FALSE" = "grey60", "TRUE" = "firebrick")) +
  labs(x = "Life History Traits", y = "F-value (MANOVA)") +
  ylim(0, max(df_MANOVA$F_value) * 1.15) +
  theme_classic(base_size = 14)
#ggsave("MANOVA.png")  

### Tukey CI Comparison Plot ###

# Collect the High - Low Tukey comparison from each model
fits <- list("Fecundity (eggs/cycle)"       = fitFecundity,
             "Body length (cm)"     = fitLength,
             "Longevity (years)"       = fitLongevity,
             "Age at maturity (years)" = fitAgeMat)

effects <- purrr::map_dfr(fits,~ tidy(TukeyHSD(.x)) |> 
                            filter(contrast == "High-Low"),.id = "Trait")

effects |> select(Trait, estimate, conf.low, conf.high, adj.p.value)

# Plot: bars = mean difference, whiskers = 95% CI
effect_plot <- ggplot(effects,
                      aes(x = estimate, y = reorder(Trait, estimate))) +
  geom_col(fill = "#17446E", width = 0.6) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                width = 0.25, linewidth = 0.9) +
  geom_vline(xintercept = 0, linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", estimate)),
            hjust = -0.3, vjust = -1.2, size = 6) +
  labs(x = "High minus Low (difference in mean log10 values)",
       y = "Life History Traits") +
  theme_classic(base_size = 20)

effect_plot
#ggsave("EffectPlot.png")