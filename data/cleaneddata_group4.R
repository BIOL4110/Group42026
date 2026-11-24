#Install packages if you do not already have the following. 
#Load Libraries
library(rfishbase)
library(dplyr)
library(ggplot2)
library(broom)
library(Hmisc)
library(patchwork)
library(ggplot2)
library(pwr)
library (tidyverse)
library(flextable)

### Tables used ###
spec <- fb_tbl("species")
mat <- fb_tbl("maturity")
fec <- fb_tbl("fecundity")


## filter data sets to only include the columns we want, keep species code as the
## common identifier
spec_filtered <- spec |> 
  select(SpecCode, Species, Vulnerability, AnaCat, Length)
spec_filtered

mat_filtered <- mat |>
  select(SpecCode = Speccode, AgeMatMin)
mat_filtered

fec_filtered <- fec |> 
  select(SpecCode, FecundityMax)
fec_filtered


### filter species dataset to only include species that are "anadromous"
ana_spec_filtered <- spec |> 
  select(SpecCode, Species, Vulnerability, AnaCat, Length, LongevityWild) |> 
  filter(AnaCat == "anadromous")
ana_spec_filtered

### Join the 3 datasets together ###

combined_data <- ana_spec_filtered |> 
  left_join(mat_filtered, by = "SpecCode") |> 
  left_join(fec_filtered, by = "SpecCode")
combined_data

### get rid of rows with NA values
comb_data_clean <- na.omit(combined_data)
comb_data_clean

## filter to only include 1 of each species, no duplicates
comb_data_clean |>
  count(Species, sort = TRUE) |>
  filter(n > 1)

comb_data_filter_spec <- comb_data_clean |>
  distinct(Species, .keep_all = TRUE)
comb_data_filter_spec

### Exploratory Plots ###
## plot vulnerability against the traits

lenVul_plot <- ggplot(comb_data_filter_spec, aes(x = Length, y = Vulnerability)) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Body Length") +
  theme_bw()

matVul_plot <- ggplot(comb_data_filter_spec, aes(x = AgeMatMin, y = Vulnerability )) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Age At Maturity") +
  theme_bw()

fecVul_plot <- ggplot(comb_data_filter_spec, aes(x = FecundityMax, y = Vulnerability)) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Fecundity") +
  theme_bw()

lonVul_plot <- ggplot(comb_data_filter_spec, aes(x = LongevityWild, y = Vulnerability)) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Longevity(Wild)") +
  theme_bw()


comb_data_filter_spec |> 
  summarise(SampleSize = n(), .groups = "drop")

  ggplot(comb_data_filter_spec)


### Binning data and assigning custom text labels ###
Vul_binned <- comb_data_filter_spec %>%
  mutate("BinnedVul" = cut(Vulnerability,
                     breaks = c(0, 50, 75, 100), 
                     labels = c("Low", "Moderately High", "High")))
Vul_binned


print(Vul_binned, n = 59)

dat <- Vul_binned %>%
  mutate(BinnedVul = factor(BinnedVul, levels = c("Low", "Moderately High", "High")),
         log_Length    = log10(Length),
         log_Longevity = log10(LongevityWild),
         log_AgeMat    = log10(AgeMatMin),
         log_Fecundity = log10(FecundityMax))

dat %>% count(BinnedVul)

### Analysis ###

# Is an ANOVA the right analysis method

pwr.anova.test(k = 3, n = 12, f = 0.25, sig.level = 0.05)

# Bartlett test for homogeneity 
bartlett.test(log_Length ~ BinnedVul, data = dat) 
bartlett.test(log_Longevity ~ BinnedVul, data = dat) 
bartlett.test(log_AgeMat ~ BinnedVul, data = dat)
bartlett.test(log_Fecundity ~ BinnedVul, data = dat)


## One-way anova test

fitLength <- aov(log_Length ~ BinnedVul, data = dat)

# check Pr(>F)

summary(fitLength)

# which pairs differ

TukeyHSD(fitLength)

# Determine 95% confidence intervals

tidy(TukeyHSD(fitLength))

# Determine r.squared value

glance(fitLength)


fitLongevity <- aov(log_Longevity ~ BinnedVul, data = dat)
summary(fitLongevity)
TukeyHSD(fitLongevity)
tidy(TukeyHSD(fitLongevity))
glance(fitLongevity)

fitAgeMat <- aov(log_AgeMat ~ BinnedVul, data = dat)
summary(fitAgeMat)
TukeyHSD(fitAgeMat)
tidy(TukeyHSD(fitAgeMat))
glance(fitAgeMat)

fitFecundity <- aov(log_Fecundity ~ BinnedVul, data = dat)
summary(fitFecundity)
TukeyHSD(fitFecundity)
tidy(TukeyHSD(fitFecundity))
glance(fitFecundity)


#Shapiro-Wilk test for variance
shapiro.test(residuals(fitLength)) 
shapiro.test(residuals(fitLongevity))
shapiro.test(residuals(fitAgeMat))
shapiro.test(residuals(fitFecundity)) 


# Table ANOVA verification results

fits <- list(
  "Body length"     = fitLength,
  "Longevity"       = fitLongevity,
  "Age at maturity" = fitAgeMat,
  "Fecundity"       = fitFecundity
)
responses <- c("log_Length", "log_Longevity", "log_AgeMat", "log_Fecundity")

assump_tbl <- purrr::map2_dfr(fits, responses, function(f, v) {
  sw <- shapiro.test(residuals(f))
  bt <- bartlett.test(reformulate("BinnedVul", response = v), data = dat)
  tibble(
    `Shapiro W`   = sw$statistic,
    `Shapiro p`   = sw$p.value,
    `Bartlett K²` = bt$statistic,
    `Bartlett df` = bt$parameter,
    `Bartlett p`  = bt$p.value
  )
}, .id = "Trait")

assump_tbl |> mutate(across(where(is.numeric), ~ round(.x, 3)))


# Table of ANOVA verification
flextable(assump_tbl |> mutate(across(where(is.numeric), ~ round(.x, 3)))) |> autofit()|> 
  save_as_docx(path = "assumption_tests.docx")


# Run MANOVA tests
MANOVA_all <- manova(cbind(log_Length, log_Longevity, log_AgeMat, log_Fecundity) ~ BinnedVul, data = dat)
summary(MANOVA_all, test = "Pillai")

summary.aov(MANOVA_all)

MANOVA_Length <- manova(cbind(log_Longevity, log_AgeMat, log_Fecundity) ~ log_Length, data = dat)
summary(MANOVA_Length, test = "Pillai")

summary.aov(MANOVA_Length)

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

ggsave("LogPlots.png")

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
