library(mosaic)
library(Sleuth3)
cat("\014")

data1 = case0601
View(data1)
attach(data1)
data1=transform(data1,Handicap=factor(Handicap,
                                      levels=c("None","Amputee","Crutches","Hearing","Wheelchair")))
favstats(Score~Handicap, data=data1)


data1$HandicapGroup = factor(ifelse(data1$Handicap %in% c("Amputee", "Crutches", "Wheelchair"), 
                                    "Physical", 
                                    ifelse(data1$Handicap == "Hearing", "Hearing", NA)))


data1 = subset(data1, !is.na(HandicapGroup))

favstats(Score ~ HandicapGroup, data = data1)

model = lm(Score ~ HandicapGroup, data = data1)

summary(model)
