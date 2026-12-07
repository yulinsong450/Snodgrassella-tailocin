# ---
# title: "Song et al., Tailocin as an alternative weapon to type VI secretion system in bee gut symbionts"
# author: "Yulin Song"
# email: "yulinsong450@gmail.com"
# date: "2026-12"
# ---

co_B2 <- read.csv("co_B2.csv")
co_B2$antibiotic <- factor(co_B2$antibiotic, levels = c("Tet", "Amp", "Tet-Amp", "Spec", "Tet-Spec", "Spec+Amp", "Tet-(Spec+Amp)" ))
co_B2$group <- factor(co_B2$group, levels = c("WT+Dtf", "WT+Dts", "WT+DD"))
co_B2$CFU_log <- log10(co_B2$CFU +1)

library("ggplot2") # version 4.0.2
plot_co_B2 <- ggplot(co_B2, aes(x=group, y=CFU_log, fill=antibiotic)) +
  geom_boxplot(width = 0.6, alpha = 0.8, outlier.shape = NA, show.legend = T) +
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3, dodge.width=0.8), alpha = 0.8, size = 3, shape = 21) +
  scale_y_continuous(breaks = seq(3, 9, 1), limits = c(3, 9)) +
  labs(x = NULL, y = expression(Log[10] * "(CFU)")) +
  theme_bw() +
  theme(legend.position = "none",
        panel.grid = element_blank(),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 15))
plot_co_B2


### total
co_B2_both_lm = lm(co_B2_both$CFU_log ~ co_B2_both$group)
shapiro.test(residuals(co_B2_both_lm)) # Residual Normality
# 	Shapiro-Wilk normality test
# 
# data:  residuals(co_B2_both_lm)
# W = 0.98396, p-value = 0.5009
library("car") # version 3.1.3
leveneTest(CFU_log ~ group, data = co_B2_both) # Homogeneity of Variances
# Levene's Test for Homogeneity of Variance (center = median)
#       Df F value Pr(>F)
# group  2  0.7336 0.4839
#       68               
Anova(co_B2_both_lm)
# Anova Table (Type II tests)
# 
# Response: co_B2_both$CFU_log
#                 Sum Sq Df F value Pr(>F)
# co_B2_both$group 0.3608  2  2.2284 0.1155
# Residuals       5.5052 68               



### pairs
library("car") # version 3.1.3
co_B2_WT_Dtf_lm = lm(co_B2_WT_Dtf$CFU_log ~ co_B2_WT_Dtf$antibiotic)
shapiro.test(residuals(co_B2_WT_Dtf_lm)) # Residual Normality
# 	Shapiro-Wilk normality test
# 
# data:  residuals(co_B2_WT_Dtf_lm)
# W = 0.97587, p-value = 0.463
leveneTest(CFU_log ~ antibiotic, data = co_B2_WT_Dtf) # Homogeneity of Variances
# Levene's Test for Homogeneity of Variance (center = median)
#       Df F value Pr(>F)
# group  1  1.5345 0.2222
#       43               
t.test(CFU_log ~ antibiotic, data = co_B2_WT_Dtf)
# 	Welch Two Sample t-test
# 
# data:  CFU_log by antibiotic
# t = -2.3481, df = 41.858, p-value = 0.02367
# alternative hypothesis: true difference in means between group Amp and group Tet-Amp is not equal to 0
# 95 percent confidence interval:
#  -0.52369477 -0.03955271
# sample estimates:
#     mean in group Amp mean in group Tet-Amp 
#              6.314270              6.595894 

co_B2_WT_Dts_lm = lm(co_B2_WT_Dts$CFU_log ~ co_B2_WT_Dts$antibiotic)
shapiro.test(residuals(co_B2_WT_Dts_lm)) # Residual Normality
# 	Shapiro-Wilk normality test
# 
# data:  residuals(co_B2_WT_Dts_lm)
# W = 0.98626, p-value = 0.8867
leveneTest(CFU_log ~ antibiotic, data = co_B2_WT_Dts) # Homogeneity of Variances
# Levene's Test for Homogeneity of Variance (center = median)
#       Df F value Pr(>F)
# group  1  2.1033 0.1548
#       40               
t.test(CFU_log ~ antibiotic, data = co_B2_WT_Dts)
# 	Welch Two Sample t-test
# 
# data:  CFU_log by antibiotic
# t = 3.457, df = 28.684, p-value = 0.001724
# alternative hypothesis: true difference in means between group Spec and group Tet-Spec is not equal to 0
# 95 percent confidence interval:
#  0.1712744 0.6680902
# sample estimates:
#     mean in group Spec mean in group Tet-Spec 
#               6.765840               6.346157 

co_B2_WT_DD_lm = lm(co_B2_WT_DD$CFU_log ~ co_B2_WT_DD$antibiotic)
shapiro.test(residuals(co_B2_WT_DD_lm)) # Residual Normality
# 	Shapiro-Wilk normality test
# 
# data:  residuals(co_B2_WT_DD_lm)
# W = 0.98683, p-value = 0.8617
leveneTest(CFU_log ~ antibiotic, data = co_B2_WT_DD) # Homogeneity of Variances
# Levene's Test for Homogeneity of Variance (center = median)
#       Df F value Pr(>F)
# group  1  0.8732 0.3549
#       46               
t.test(CFU_log ~ antibiotic, data = co_B2_WT_DD)
# 	Welch Two Sample t-test
# 
# data:  CFU_log by antibiotic
# t = -3.436, df = 43.744, p-value = 0.001305
# alternative hypothesis: true difference in means between group Spec+Amp and group Tet-(Spec+Amp) is not equal to 0
# 95 percent confidence interval:
#  -0.6673120 -0.1738469
# sample estimates:
#       mean in group Spec+Amp mean in group Tet-(Spec+Amp) 
#                     6.122119                     6.542699 
