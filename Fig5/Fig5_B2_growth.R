# ---
# title: "Song et al., Tailocin as an alternative weapon to type VI secretion system in bee gut symbionts"
# author: "Yulin Song"
# email: "yulinsong450@gmail.com"
# date: "2026-12"
# ---


B2_growth <- read.csv("B2_growth.csv")
B2_growth$group <- factor(B2_growth$group, levels = c("WT", "Dtf", "Dts", "DD"))


### doubling time
Td_lm = lm(B2_growth$Td ~ B2_growth$group)
shapiro.test(residuals(Td_lm))
# 	Shapiro-Wilk normality test
# 
# data:  residuals(Td_lm)
# W = 0.96866, p-value = 0.8963
library("car") # version 3.1.3
leveneTest(Td ~ group, data = B2_growth)
# Levene's Test for Homogeneity of Variance (center = median)
#       Df F value Pr(>F)
# group  3   0.772 0.5414
#        8               
Anova(Td_lm)
# Anova Table (Type II tests)
# 
# Response: B2_growth$Td
#                  Sum Sq Df F value    Pr(>F)    
# B2_growth$group 0.40968  3  40.891 3.371e-05 ***
# Residuals       0.02672  8                      
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
TukeyHSD(aov(Td_lm))
#   Tukey multiple comparisons of means
#     95% family-wise confidence level
# 
# Fit: aov(formula = Td_lm)
# 
# $`B2_growth$group`
#                diff        lwr        upr     p adj
# Dtf-WT  -0.40256077 -0.5536639 -0.2514576 0.0001268
# Dts-WT  -0.02718267 -0.1782858  0.1239205 0.9365080
# DD-WT   -0.36027757 -0.5113807 -0.2091744 0.0002802
# Dts-Dtf  0.37537810  0.2242749  0.5264813 0.0002094
# DD-Dtf   0.04228320 -0.1088200  0.1933864 0.8073128
# DD-Dts  -0.33309490 -0.4841981 -0.1819917 0.0004849


### ODmax
ODmax_lm = lm(B2_growth$ODmax ~ B2_growth$group)
shapiro.test(residuals(ODmax_lm))
# 	Shapiro-Wilk normality test
# 
# data:  residuals(ODmax_lm)
# W = 0.97178, p-value = 0.9285
library("car")
leveneTest(ODmax ~ group, data = B2_growth)
# Levene's Test for Homogeneity of Variance (center = median)
#       Df F value Pr(>F)
# group  3  0.5522 0.6608
#        8               
Anova(ODmax_lm)
# Anova Table (Type II tests)
# 
# Response: B2_growth$ODmax
#                   Sum Sq Df F value    Pr(>F)    
# B2_growth$group 0.081981  3   216.4 5.377e-08 ***
# Residuals       0.001010  8                      
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
TukeyHSD(aov(ODmax_lm))
#   Tukey multiple comparisons of means
#     95% family-wise confidence level
# 
# Fit: aov(formula = ODmax_lm)
# 
# $`B2_growth$group`
#                diff         lwr         upr     p adj
# Dtf-WT   0.21574167  0.18635933  0.24512400 0.0000000
# Dts-WT   0.16974722  0.14036489  0.19912956 0.0000003
# DD-WT    0.08374167  0.05435933  0.11312400 0.0000776
# Dts-Dtf -0.04599444 -0.07537678 -0.01661211 0.0045525
# DD-Dtf  -0.13200000 -0.16138233 -0.10261767 0.0000026
# DD-Dts  -0.08600556 -0.11538789 -0.05662322 0.0000638
