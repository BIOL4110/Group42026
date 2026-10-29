library(rfishbase)
library(dplyr)
library(ggplot2)
### Tables used
spec <- fb_tbl("species")
mat <- fb_tbl("maturity")
fec <- fb_tbl("fecundity")

## filter datasets to only include the columns we want, keep species code as the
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

### Join the 3 datasets together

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


<<<<<<< HEAD




















=======
>>>>>>> 30b16c1bf181a0b6e756871d844c1bfb4fbe554f
### Plots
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

<<<<<<< HEAD
library(dplyr)

comb_data_filter_spec |> 
  summarise(SampleSize = n(), .groups = "drop")

  ggplot(comb_data_filter_spec)
=======



>>>>>>> 30b16c1bf181a0b6e756871d844c1bfb4fbe554f



##Note: fecundity outlier is skewing results so we may have to omit from dataset


<<<<<<< HEAD
=======


## Binning data and assigning custom text labels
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


## One-way anova test

fitLength <- aov(log_Length ~ BinnedVul, data = dat)

# check Pr(>F)

summary(fitLength)

# which pairs differ

TukeyHSD(fitLength)


fitLongevity <- aov(log_Longevity ~ BinnedVul, data = dat)
summary(fitLongevity)
TukeyHSD(fitLongevity)


fitAgeMat <- aov(log_AgeMat ~ BinnedVul, data = dat)
summary(fitAgeMat)
TukeyHSD(fitAgeMat)

fitFecundity <- aov(log_Fecundity ~ BinnedVul, data = dat)
summary(fitFecundity)
TukeyHSD(fitFecundity)
>>>>>>> 30b16c1bf181a0b6e756871d844c1bfb4fbe554f
