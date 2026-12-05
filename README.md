# What-Drives-Process-Yield-
What Drives Process Yield? ANOVA, ANCOVA &amp; Multiple Regression on 97 Pharmaceutical Batches | R, Statistical Modelling

Analysed 97 pharmaceutical batches in R to find what drives yield, moving from ANOVA and ANCOVA to simple and multiple regression, with assumption checks at every step. Temperature, pressure and stir rate together explained about 25% of the variation in yield.

# CONTEXT
A manufacturer wanted higher yield. The data had five process variables (temperature, pressure, reaction time, catalyst concentration, stir rate), two categories (batch type, operator) and yield.

# MY ROLE
Method choice, assumption checks, modelling, interpretation and recommendations.

# WHAT I DID
• Tested normality, variances and outliers, and reran ANOVA with and without outliers
• Switched to Welch ANOVA when variances differed and to an Aligned Rank Transform when normality failed
• Ran 10 factor-by-covariate ANCOVA combinations
• Built simple and multiple regressions, simplified by parsimony and compared with F-tests

# RESULTS
• Batch type and operator alone: no significant effect (p = 0.41 and 0.20)
• Batch-by-operator interaction: not significant on the full data (ART p = 0.23), significant after removing 7 outliers (p = 0.017)
• Best model: yield = 20.8 + 0.351 temperature + 3.29 pressure + 0.0245 stir rate, R-squared 0.253 (adjusted 0.229)
• Temperature alone: R-squared 0.162

# TECH STACK
R (base graphics, ggplot2, lm, aov, ART)
