cat("\014")
library(mosaic)
library(Sleuth3)
data1 = ex0333
attach(data1)

#原數據
favstats(BrainSize ~ LitterSize, data = data1)

t.test(BrainSize ~ LitterSize, data = data1, var.equal = TRUE, alternative = "greater")

shapiro.test(BrainSize[LitterSize == "Large"])
shapiro.test(BrainSize[LitterSize == "Small"])

var.test(BrainSize ~ LitterSize, data = data1)

#取log
logBrainSize = log(BrainSize)

favstats(logBrainSize ~ LitterSize, data = data1)

t2 = t.test(logBrainSize ~ LitterSize, data = data1, var.equal = TRUE, alternative = "greater")
t2

shapiro.test(logBrainSize[LitterSize == "Large"])
shapiro.test(logBrainSize[LitterSize == "Small"])

var.test(logBrainSize ~ LitterSize, data = data1)
