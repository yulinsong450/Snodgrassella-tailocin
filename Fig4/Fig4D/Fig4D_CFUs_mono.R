# ---
# title: "Song et al., Tailocin as an alternative weapon to type VI secretion system in bee gut symbionts"
# author: "Yulin Song"
# email: "yulinsong450@gmail.com"
# date: "2026-12"
# ---

mono_B2 <- read.csv("mono_B2.csv")
mono_B2$antibiotic <- factor(mono_B2$antibiotic, levels = c("Tet", "Amp", "Spec", "Spec+Amp"))
mono_B2$group <- factor(mono_B2$group, levels = c("B2WT", "B2Dtf", "B2Dts", "B2DD"))
# levels(mono_B2$group) <- c("WT", "Dtf", "Dts", "DD")
mono_B2$CFU_log <- log10(mono_B2$CFU +1)

library("ggplot2") # version 4.0.2
plot_mono_B2 <- ggplot(mono_B2, aes(x=group, y=CFU_log, fill=antibiotic)) +
  geom_boxplot(width = 0.6, alpha = 0.8, outlier.shape = NA, show.legend = T) +
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3, dodge.width=0.8), alpha = 0.8, size = 3, shape = 21) +
  # scale_y_continuous(breaks = seq(0, 10, 1), limits = c(-0.1, 10)) +
  scale_y_continuous(breaks = seq(3, 9, 1), limits = c(3, 9)) +
  # ylim(3,9) +
  labs(x = NULL, y = expression(Log[10] * "(CFU)")) +
  theme_bw() +
  theme(legend.position = "none",
        panel.grid = element_blank(),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 15))
plot_mono_B2


mono_B2_lm = lm(mono_B2$CFU_log ~ mono_B2$group)
shapiro.test(residuals(mono_B2_lm)) # Residual Normality
# 	Shapiro-Wilk normality test
# 
# data:  residuals(mono_B2_lm)
# W = 0.98494, p-value = 0.3419
library("car") # version 3.1.3
leveneTest(CFU_log ~ group, data = mono_B2) # Homogeneity of Variances
# Levene's Test for Homogeneity of Variance (center = median)
#       Df F value Pr(>F)
# group  3  0.8448 0.4728
#       92               
Anova(mono_B2_lm)
# Anova Table (Type II tests)
# 
# Response: mono_B2$CFU_log
#               Sum Sq Df F value  Pr(>F)  
# mono_B2$group 0.8943  3  3.8058 0.01274 *
# Residuals     7.2062 92                  
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
library("emmeans") # version 1.10.6
mono_B2_emm <- emmeans(mono_B2_lm, pairwise ~ group)
pairs(mono_B2_emm, adjust = "bh")
#  contrast      estimate     SE df t.ratio p.value
#  B2WT - B2Dtf   0.18000 0.0808 92   2.228  0.0445
#  B2WT - B2Dts  -0.02585 0.0808 92  -0.320  0.8997
#  B2WT - B2DD    0.17849 0.0808 92   2.209  0.0445
#  B2Dtf - B2Dts -0.20584 0.0808 92  -2.548  0.0394
#  B2Dtf - B2DD  -0.00151 0.0808 92  -0.019  0.9851
#  B2Dts - B2DD   0.20433 0.0808 92   2.529  0.0394
# 
# P value adjustment: BH method for 6 tests 
