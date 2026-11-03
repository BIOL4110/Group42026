library(dplyr)
library(readr)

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