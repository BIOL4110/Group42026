### Analysis ###
# Is an ANOVA the right analysis method

pwr.anova.test(k = 3, n = 59, f = 0.25, sig.level = 0.05)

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


fitLongevity <- aov(log_Longevity ~ BinnedVul, data = dat)
summary(fitLongevity)
TukeyHSD(fitLongevity)


fitAgeMat <- aov(log_AgeMat ~ BinnedVul, data = dat)
summary(fitAgeMat)
TukeyHSD(fitAgeMat)

fitFecundity <- aov(log_Fecundity ~ BinnedVul, data = dat)
summary(fitFecundity)
TukeyHSD(fitFecundity)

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
flextable(assump_tbl |> mutate(across(where(is.numeric), ~ round(.x, 3)))) |> autofit()
#|> #save_as_docx(path = "assumption_tests.docx") ### Run this to save by removing #


# Run MANOVA test
m <- manova(cbind(log_Length, log_Longevity, log_AgeMat, log_Fecundity) ~ BinnedVul, data = dat)
summary(m, test = "Pillai")

summary.aov(m)

MANOVA_Length <- manova(cbind(log_Longevity, log_AgeMat, log_Fecundity) ~ log_Length, data = dat)
summary(MANOVA_Length, test = "Pillai")

summary.aov(MANOVA_Length)