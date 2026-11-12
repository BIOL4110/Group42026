### Analysis ###
# Is an ANOVA the right analysis method

pwr.anova.test(k = 3, n = 59, f = 0.25, sig.level = 0.05)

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

# Run MANOVA test
m <- manova(cbind(log_Length, log_Longevity, log_AgeMat, log_Fecundity) ~ BinnedVul, data = dat)
summary(m, test = "Pillai")

summary.aov(m)

MANOVA_Length <- manova(cbind(log_Longevity, log_AgeMat, log_Fecundity) ~ log_Length, data = dat)
summary(MANOVA_Length, test = "Pillai")

summary.aov(MANOVA_Length)