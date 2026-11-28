cat("\014")
library(mosaic)
library(Sleuth3)
data = ex0525
attach(data)

data=transform(data,Educ=factor(Educ,levels=c("<12","12","13-15","16",">16")))
favstats(Income2005~Educ, data=data)

lm1=lm(Income2005~Educ, data=data)
summary(lm1)
anova(lm1)
