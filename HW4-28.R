cat("\014")

library(mosaic)
library(Sleuth3)
data1 = ex0428
attach(data1)

difference <- Cross - Self

hist(difference, main = "Histogram of data difference", xlab = "Difference", ylab = "Frequency", col = "skyblue", border = "black")

favstats(~ difference)

t.test(Cross, Self, paired = TRUE, alternative = "two.sided")
t_test_result <- t.test(difference, alternative = "two.sided")
t_test_result$conf.int 

wilcox.test(Cross, Self, paired = TRUE, alternative = "two.sided")