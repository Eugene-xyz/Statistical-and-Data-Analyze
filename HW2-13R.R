cat("\014")

Y1 <- c(8, 12, 10, 14, 2, 0, 0)
Y2 <- c(-6, 0, 1, 2, -3, -4, 2)
n1 <- 7
n2 <- 7

#13(a)
Fish_mean <- mean(Y1)
Regular_mean <- mean(Y2)
Fish_sd <- sd(Y1)
Regular_sd <- sd(Y2)

cat("Fish oil diet mean:", Fish_mean, "\n")
cat("Fish oil diet sample standard derivation:", Fish_sd, "\n")
cat("Regular oil diet mean:", Regular_mean, "\n")
cat("Regular oil diet sample standard derivation:", Regular_sd, "\n")


#13(b)
Y1_bar <- Fish_mean
Y2_bar <- Regular_mean
S1 <- Fish_sd
S2 <- Regular_sd
sp <- sqrt(((n1-1)*S1^2+(n2-1)*S2^2)/(n1+n2-2))
cat("sp:", sp, "\n")


#13(c)
SE <- sp*sqrt((1/n1)+(1/n2))
cat("SE:", SE, "\n")


#13(d)
df <- n1+n2-2
t_97.5 <- qt(0.975, df)
cat("Degree of freedom:", df, "\n")
cat("97.5% of the distribution with 12:", t_97.5, "\n")


#13(e)
alpha <- (Y2_bar-Y1_bar)+t_97.5*SE
beta <- (Y2_bar-Y1_bar)-t_97.5*SE
cat("95% confidence interval:(", beta, ",", alpha, ")", "\n")
cat("這說明用此種方法得出的mu2-mu1有95%的信心會落在(",beta, ",", alpha, ")", "\n")


#13(f)
D <- 0
t <- ((Y2_bar-Y1_bar)-D)/SE
cat("95% confidence interval for u2-u1:", t, "\n")


#13(g)
p_value <- pt(t, df)
cat("p-value:", p_value, "\n")
cat("由於p值非常小(<0.05)，說明魚油飲食組的效果顯著於對照(常規飲食)組，也就是拒絕假設(H0)")

