# Option 3: Inference on a R Dataset 

# Note: Using "sleep" dataset built into R

# Load data
data(sleep)

# Inspect var types and struct
str(sleep)

head(sleep)

# Question: Does the same patient produce a difference 
#           in how many hours of extra sleep from
#           two different drugs tested?

# This is a paired data as the same ten patients
# are in both groups

# Variables
sleep <- sleep[order(sleep$group, sleep$ID), ] # Order patients by ID
drug1 <- sleep$extra[sleep$group == 1]
drug2 <- sleep$extra[sleep$group == 2]

# difference per patient

d <- drug2 - drug1

# Desc Stat

tapply(sleep$extra, sleep$group, summary)
tapply(sleep$extra, sleep$group, sd)
tapply(sleep$extra, sleep$group, length)

summary(d); mean(d); sd(d); length(d)

boxplot.stats(d)$out # Outliers in differences

# Graphs

boxplot(extra ~ group, data = sleep, names = c("Drug 1", "Drug 2"),
	main = "Figure 1: Extra Sleep by Drug",
	xlab = "", ylab = "Extra sleep (hours)")

hist(d, breaks = seq(0, 5, 1),
     main = "Figure 2: Paired Differences", 
     xlab = "Drug 2 - Drug 1 (hours)")
abline(v = mean(d), col = "red", lwd = 2) # red line is the mean diff

qqnorm(d, main = "Figure 3: Normal Q-Q Plot of Differences")
qqline(d)

# Center: drug 2 has a higher mean and median than drug 1
# Spread: similar for the two drugs where SD is higher for drug 2
#         than drug 1
# Shape:  Differences are skewed right
# Outliers: One patient has a difference of 4.6 hours

# Inferences
# H_0: mu_d = 0
# H_a: mu_d != 0
alpha = 0.05

t.test(drug2, drug1, paired = TRUE, conf.level = 0.95)

