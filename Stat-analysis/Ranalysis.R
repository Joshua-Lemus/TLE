#----------------------------------------------------------------
# install libraries
#----------------------------------------------------------------
install.packages("onewaytests")
#install.packages("https://cran.r-project.org/src/contrib/Archive/Deriv/Deriv_4.2.0.tar.gz", repos = NULL, type = "source") # Deriv is giving a lot of problems because of my R version. I'm installing this older version
install.packages("sm")
install.packages("car")
install.packages("emmeans")
install.packages("datarium")
install.packages("npANCOVA")

#----------------------------------------------------------------
#load libraries
#----------------------------------------------------------------
library(ggplot2)
library(GGally)
library(dplyr)
library(sm)
library(fANCOVA)
library(onewaytests)
library(car)
library(rstatix)
library(emmeans)
library(npANCOVA)

#----------------------------------------------------------------
# Load data
#----------------------------------------------------------------
setwd('/home/joshy/Results/TLE/TVB_results/Stat-analysis') 
default <- data.frame(read.csv('./DMN_params.csv'))
#ggpairs(default,columns=c('Protocol','G','Ji','JNMDA','W'),aes(color = Protocol,alpha=0.5))

limbic <- data.frame(read.csv('./LN_params.csv'))
#ggpairs(limbic,columns=c('Protocol','G','Ji','JNMDA','W'),aes(color = Protocol,alpha=0.5))

all_nets <- data.frame(read.csv('DMN+LN_params.csv'))
#ggpairs(all_nets,columns=c('Protocol','G.default.','Ji.default.','JNMDA.default.','W.default.','G.limbic.','Ji.limbic.','JNMDA.limbic.','W.limbic.'),aes(color = Protocol,alpha=0.5))

whole <- data.frame(read.csv('whole_params.csv'))
#ggpairs(whole,columns=c('Protocol','G.default.','Ji.default.','JNMDA.default.','W.default.','G.limbic.','Ji.limbic.','JNMDA.limbic.','W.limbic.'),aes(color = Protocol,alpha=0.5))

demographics <- data.frame(read.csv('demographics.csv'))
y <- data.frame(read.csv('y.csv'))

#----------------------------------------------------------------
# Check for normality and equal-variance (homoscedasticity)
#---------------------------------------------------------------- 

# Shapiro-Wilk test: H0 is that the data comes from a normal distribution. If the p-value for the W statistic is less than alpha, we can reject the null hypothesis (that is, we can say there is no evidence that tells us the data is not normally distributed)

hc_age <- subset(demographics, Protocol=='HC')$Age
shapiro.test(hc_age) # p=0.5408

pat_age <- subset(demographics, protocol=='Pat')$Age
shapiro.test(pat_age) # p=0.101

left_age <- subset(demographics, Protocol=='L')$Age
shapiro.test(left_age) # p=0.7534

right_age <- subset(demographics, Protocol=='R')$Age
shapiro.test(right_age) # p=0.06001

shapiro.test(demographics$Age)

# Based on the p-values of the Shapiro-Wilk test, we can not rule out the hypothesis that the Age data is normally distributed

# Now let's check for the variance. Since the data are not so far from normality, I guess we could use an F-test for testing pairwise equal-variance (HC vs. Pat), but for the 3 groups we should use a Bartlett's (assumes normality) or Brown-Forsythe (nonparametric) test (no post hoc is really needed, because we don't really mind which groups are hetereoscedastic, we just want to know if we can use or not an ANOVA). You can check this https://lean6sigmahub.com/how-to-test-for-equal-variances-a-complete-guide-with-examples/
# So for HC vs Pat, F-test (H0: variances are equal, HA: "true ratio of variances is not equal to 1"):
var.test(hc_age, pat_age) # p = 0.02608 < 0.05 (not really equal variances)

  # Now for HC vs. Left vs. Right: Bartlett's test:
bartlett.test(Age ~ Protocol, data=demographics) # p = 0.09257 (actually equal variances, which makes not a lot of sense imo, so let's do a more robust test)

# Let's not not assume normality and use Brown-Forsythe test:
#bf.test(Age ~ Protocol, data=demographics) # p = 
# Apparently, we need to update R to run a Brown-Forsythe test -.-
# Let's move on and not assume equal variances
# Or better, do the F-test for L and R
var.test(Age ~ Protocol, data=subset(demographics, Protocol!='HC')) # p = 0.6956 (equal variance)
var.test(Age ~ Protocol, data=subset(demographics, Protocol=='HC' | Protocol=='L')) #p=0.02911
var.test(Age ~ Protocol, data=subset(demographics, Protocol=='HC' | Protocol=='R')) #p=0.0819
# So this silly testing says between HC and L there is a different variance...

# Now we want to know if there is a significant difference between the Age for different groups: HC, Left and Right. In particular, we are interested in a statistical difference between HC and Left+Right, so we will run a 2-way 2-level ANOVA. If there is a significant difference, we want to see where the difference is, and for that we will run a Tukey-Kramer post-hoc test which is a good choice since one of our groups (HC) contains 1 level and the other group (Pat) contains 2 levels (L and R); that is, the groups are unbalanced. 

#You know whattt let's do a one-way anova first
# First, let's look at the data
boxplot(Age ~ Protocol, data = demographics)

# It's quite clear that HC are younger. It makes sense that one of the Right TLE subjects have a low p-value, because there is one "outlier" (a young patient). It's patient TLE080. Watch out for him. 
# BTW this snippet will give you a label for TLE080, but you need to change the inputs
# ggplot(mtcars, aes(x = factor(cyl), y = drat, fill = factor(cyl))) +
#   geom_boxplot() +
#   stat_summary(
#     aes(label = round(after_stat(y), 1)),
#     geom = "text",
#     fun = \(y) { o <- boxplot.stats(y)$out; if(length(o) == 0) NA else o },
#     hjust = -1
#   )

summary(aov(Age ~ Protocol, data = demographics)) #p=0.00139
# We can conclude that at least one group has a different mean than the other. Now we want to check one by one, so we'll run a post-hoc test
# Which post-hoc depends on whether all groups have equal variance. It seems to me like they don't, but to be sure we have to 
oneway.test(Age ~ Protocol, data = demographics, var.equal = FALSE) #p=0.004027

default_demographics <- data.frame(c(default, demographics))
df = default_demographics
# linear_default <- lm(G + Ji + JNMDA + W ~ Protocol + Age, data=default_demographics)
# summary(linear_default)
# #sm.ancova(default_demographics[c('G', 'Ji', 'JNMDA', 'W')], default_demographics[c('Protocol', 'Age')])
# 
# 
# DMN_model_G <- lm(W ~ Protocol + Age, data = default_demographics)
# # Check assumptions on the RESIDUALS, not the raw data
# par(mfrow = c(2, 2))
# plot(DMN_model_G)  # Look at the Residuals vs Fitted and Normal Q-Q plots
# 
# dmn_mancova <- lm(cbind(G, Ji, JNMDA, W) ~ Protocol + Age, data = default_demographics)
# summary(dmn_mancova)
# plot(dmn_mancova)
# 
# 
# m_G <- lm(G ~ Protocol + Age, data = df)
# m_Ji <- lm(Ji ~ Protocol + Age, data = df)
# m_JNMDA <- lm(JNMDA ~ Protocol + Age, data = df)
# m_Wp <- lm(W ~ Protocol + Age, data = df)
# 
# # Extract p-values for Protocol and adjust
# p_vals <- c(
#   Anova(m_G, type = "II")["Protocol", "Pr(>F)"],
#   Anova(m_Ji, type = "II")["Protocol", "Pr(>F)"],
#   Anova(m_JNMDA, type = "II")["Protocol", "Pr(>F)"],
#   Anova(m_Wp, type = "II")["Protocol", "Pr(>F)"]
# )
# 
# p.adjust(p_vals, method = "BH")
# 
# # Fit the multivariate model
# # cbind() binds the four parameters as a multivariate outcome
# manova_model <- lm(cbind(G, Ji, JNMDA, W) ~ Protocol + Age, data = df)
# manova_model <- aov(cbind(G, Ji, JNMDA, W) ~ Age + Protocol, data = df)
# summary(manova_model)
# # Get the MANCOVA table
# # Pillai's trace is the default and is generally robust
# Anova(manova_model, type = "II")

#--------------------------------
# ANCOVA (same as lm, actually)
#--------------------------------

############# DMN
#What you need is here: https://www.datanovia.com/learn/biostatistics/anova/ancova-in-r
default_demographics <- data.frame(c(default, demographics))
#res.aov <- default_demographics %>% aov(cbind(G, Ji, JNMDA, W) ~ Age + Protocol)
manova <- manova(cbind(G, Ji, JNMDA, W) ~ Age + Protocol, data = default_demographics)
#get_anova_table(manova) # groups are unbalanced (HC has 14 subjects, R and L have 7 subjects each)
Anova(manova, type = "II")
emmeans_test(cbind(G, Ji, JNMDA, W) ~ Protocol, covariate=Age, p.adjust.method = "bonferroni", data=default_demographics)

# Go param by param (good idea with small sample, to avoid overfitting)
anova <- lm(G ~ Age + Protocol, data = default_demographics)
#get_anova_table(manova) # groups are unbalanced (HC has 14 subjects, R and L have 7 subjects each)
Anova(anova, type = "II")
emmeans_test(G ~ Protocol, covariate=Age, p.adjust.method = "bonferroni", data=default_demographics)

anova <- lm(Ji ~ Age + Protocol, data = default_demographics)
#get_anova_table(manova) # groups are unbalanced (HC has 14 subjects, R and L have 7 subjects each)
Anova(anova, type = "II")
emmeans_test(Ji ~ Protocol, covariate=Age, p.adjust.method = "bonferroni", data=default_demographics)

anova <- lm(JNMDA ~ Age + Protocol, data = default_demographics)
#get_anova_table(manova) # groups are unbalanced (HC has 14 subjects, R and L have 7 subjects each)
Anova(anova, type = "II")
emmeans_test(JNMDA ~ Protocol, covariate=Age, p.adjust.method = "bonferroni", data=default_demographics)

anova <- lm(W ~ Age + Protocol, data = default_demographics)
#get_anova_table(manova) # groups are unbalanced (HC has 14 subjects, R and L have 7 subjects each)
Anova(anova, type = "II")
emmeans_test(W ~ Protocol, covariate=Age, p.adjust.method = "bonferroni", data=default_demographics)

############# LN
limbic_demographics <- data.frame(c(limbic, demographics))
#res.aov <- limbic_demographics %>% aov(cbind(G, Ji, JNMDA, W) ~ Age + Protocol)
quade <- Quade(cbind(G, Ji, JNMDA, W) ~ Age + Protocol, data = limbic_demographics)
quade$anova
pairwise_npANCOVA(cbind(G, Ji, JNMDA, W) ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=limbic_demographics)$comparisons

# Go param by param (good idea with small sample, to avoid overfitting)
quade <- Quade(G ~ Age + Protocol, data = limbic_demographics)
quade$anova
pairwise_npANCOVA(G ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=limbic_demographics)$comparisons

quade <- Quade(Ji ~ Age + Protocol, data = limbic_demographics)
quade$anova
pairwise_npANCOVA(Ji ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=limbic_demographics)$comparisons

quade <- Quade(JNMDA ~ Age + Protocol, data = limbic_demographics)
quade$anova
pairwise_npANCOVA(JNMDA ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=limbic_demographics)$comparisons

quade <- Quade(W ~ Age + Protocol, data = limbic_demographics)
quade$anova
pairwise_npANCOVA(W ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=limbic_demographics)$comparisons

############# Whole-brain
whole_demographics <- data.frame(c(whole, demographics))
#res.aov <- whole_demographics %>% aov(cbind(G, Ji, JNMDA, W) ~ Age + Protocol)
quade <- Quade(cbind(G, Ji, JNMDA, W) ~ Age + Protocol, data = whole_demographics)
quade$anova
pairwise_npANCOVA(cbind(G, Ji, JNMDA, W) ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=whole_demographics)$comparisons

# Go param by param (good idea with small sample, to avoid overfitting)
quade <- Quade(G ~ Age + Protocol, data = whole_demographics)
quade$anova
pairwise_npANCOVA(G ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=whole_demographics)$comparisons

quade <- Quade(Ji ~ Age + Protocol, data = whole_demographics)
quade$anova
pairwise_npANCOVA(Ji ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=whole_demographics)$comparisons

quade <- Quade(JNMDA ~ Age + Protocol, data = whole_demographics)
quade$anova
pairwise_npANCOVA(JNMDA ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=whole_demographics)$comparisons

quade <- Quade(W ~ Age + Protocol, data = whole_demographics)
quade$anova
pairwise_npANCOVA(W ~ Age + Protocol, method = "Quade", p_adjust_methods = "bonferroni", data=whole_demographics)$comparisons


############# DMN+LN
all_nets_demographics <- data.frame(c(all_nets, demographics))
#res.aov <- all_nets_demographics %>% aov(cbind(G, Ji, JNMDA, W) ~ Age + Protocol)
manova <- manova(cbind(G.default., Ji.default., JNMDA.default., W.default., G.limbic., Ji.limbic., JNMDA.limbic., W.limbic.) ~ Age + Protocol, data = all_nets_demographics)
#get_anova_table(manova) # groups are unbalanced (HC has 14 subjects, R and L have 7 subjects each)
Anova(manova, type = "II")
emmeans_test(cbind(G.default., Ji.default., JNMDA.default., W.default., G.limbic., Ji.limbic., JNMDA.limbic., W.limbic.) ~ Protocol, covariate=Age, p.adjust.method = "bonferroni", data=all_nets_demographics)

############# Whole net 

#--------------------------------
# 
#--------------------------------