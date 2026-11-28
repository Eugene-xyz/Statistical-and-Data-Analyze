library(car)
library(mosaic)
library(Sleuth3)
library(dplyr)
library(car)
library(corrplot)

cat("\014")
rm(list=ls())
data <- read.csv("C:\\Users\\93040\\Desktop\\統計資料分析-R作業\\insurance.csv",header=TRUE)
View(data)
attach(data)

#(分組)
bmi_lower <- subset(data, bmi <= 30)
bmi_upper <- subset(data, bmi >30)
male <- subset(data, sex == "male")
female <- subset(data, sex == "female")
smoke <- subset(data, smoker == "yes")
no_smoke <- subset(data, smoker == "no")
smoke_male <- subset(male, smoker == "yes")
no_smoke_male <- subset(male, smoker == "no")
smoke_female <- subset(female, smoker == "yes")
no_smoke_female <- subset(female, smoker == "no")
bmi_lower <- subset(smoke, bmi <= 30)
bmi_upper <- subset(smoke, bmi >30)
#-----------------------------------------------------------------
# 2.1 各變數與保費間的關係圖
plot(bmi,charges)
#年齡和保費可看出3條線,有其他變數把保人分3類，以不同大小的常數影響保費
plot(age,charges)
boxplot(charges ~ children)
boxplot(charges ~ sex)
boxplot(charges ~ region)
boxplot(charges ~ smoker)

#-----------------------------------------------------------------
# 2.2 數值型變數的相關係數矩陣
numeric_data <- data %>% select(age, bmi, children, charges)
# 計算相關係數矩陣
cor_matrix <- cor(numeric_data)
print("相關係數矩陣：")
print(cor_matrix)
# 畫出相關係數矩陣圖（可視化）
corrplot::corrplot(cor_matrix, method = "number", type = "upper")

#--------------------------------------------------
# 3.1 ~ 3.4 離散行跟類別型的kruskal.test
data$children <- as.factor(data$children)
leveneTest(charges ~ children, data = data)
kruskal.test(charges ~ children, data = data)
boxplot(charges ~ children)

leveneTest(charges ~ sex, data = data)
kruskal.test(charges ~ sex, data = data)
boxplot(charges ~ sex)

leveneTest(charges ~ region, data = data)
kruskal.test(charges ~ region, data = data)
boxplot(charges ~ region)

leveneTest(charges ~ smoker, data = data)
kruskal.test(charges ~ smoker, data = data)
boxplot(charges ~ smoker)

#--------------------------------------------------------
# data分組
data1 <- data
data1 <- data1 %>%
  mutate(sex = as.character(sex),  
         sex = case_when(
           sex == "male" ~ "1",
           sex == "female" ~ "0",
           TRUE ~ sex
         ))
data1$sex <- factor(data1$sex, levels = c("0", "1"))

data1 <- data1 %>%
  mutate(smoker = as.character(smoker),  
         smoker = case_when(
           smoker == "yes" ~ "1", 
           smoker == "no" ~ "0",  
           TRUE ~ smoker
         ))
data1$smoker <- factor(data1$smoker, levels = c("0", "1"))

View(data1)
data1 <- data1 %>%
  mutate(region = as.character(region),  
         region0 = case_when(
           region == "northeast" ~ "1",
           region == "southeast" ~ "2",
           region == "northwest" ~ "3",
           region == "southwest" ~ "4",
           TRUE ~ region
         ))
data1$region0 <- factor(data1$region0, levels = c("1", "2", "3", "4"))
data1$region0 <- as.integer(data1$region0)


data1$children<- as.integer(data1$children)
View(data1)

#--------------------------------------------------
# 4.1 迴歸分析
lm0 = lm(charges~ I(age)+I(bmi)+I(children)+I(sex)+I(smoker)+I(region0), data = data1)
summary(lm0)
#--------------------------------------------------
# 5.1 ~ 5.2

#1(男生)
lm_mal = lm(charges ~ I(age)+I(bmi)+I(children), data = male)
summary(lm_mal)
plot(male$bmi,male$charges)
plot(male$age,male$charges)
plot(male$children,male$charges)

#2(女生)
lm_fe = lm(charges ~ I(age)+I(bmi)+I(children), data = female)
summary(lm_fe)
plot(female$bmi,female$charges)
plot(female$age,female$charges)
plot(female$children,female$charges)

#--------------------------------------------------
# 6.1~6.4

#1(抽菸男)
lm1 = lm(charges ~ I(age)+I(bmi)+I(children), data = smoke_male)
summary(lm1)
plot(smoke_male$bmi,smoke_male$charges)
plot(smoke_male$age,smoke_male$charges)
plot(smoke_male$children,smoke_male$charges)

#2(不抽菸男)
lm2 = lm(charges ~ I(age)+I(bmi)+I(children), data = no_smoke_male)
summary(lm2)
plot(no_smoke_male$bmi,(no_smoke_male$charges))
plot((no_smoke_male$age),(no_smoke_male$charges))
plot((no_smoke_male$children),(no_smoke_male$charges))

#3(抽菸女)
lm3 = lm(charges ~ I(age)+I(bmi)+I(children), data = smoke_female)
summary(lm3)
plot(smoke_female$bmi,smoke_female$charges)
plot(smoke_female$age,smoke_female$charges)
plot(smoke_female$children,smoke_female$charges)

#4(不抽菸女)
lm4 = lm(charges ~ I(age)+I(bmi)+I(children), data = no_smoke_female)
summary(lm4)
plot(no_smoke_female$bmi,(no_smoke_female$charges))
plot((no_smoke_female$age),(no_smoke_female$charges))
plot((no_smoke_female$children),(no_smoke_female$charges))

#--------------------------------------------------
# 7.1 ~ 7.2
#1(抽菸)
lm_smoke = lm(charges ~ I(age)+I(bmi)+I(children), data = smoke)
summary(lm_smoke)
plot(smoke$bmi,smoke$charges)
plot(smoke$age,smoke$charges)
plot(smoke$children,smoke$charges)

#2(不抽菸)
lm_no_smoke = lm(charges ~ I(age)+I(bmi)+I(children), data = no_smoke)
summary(lm_no_smoke)
plot(no_smoke$bmi,no_smoke$charges)
plot(no_smoke$age,no_smoke$charges)
plot(no_smoke$children,no_smoke$charges)
#--------------------------------------------------
# 8.1~8.2

#1(bmi <=30)
lm_bmi_lower = lm(charges ~ I(bmi)+I(age)+I(children), data = bmi_lower)
summary(lm_bmi_lower)
plot(bmi_lower$bmi, bmi_lower$charges)
plot(bmi_lower$age, bmi_lower$charges)
plot(bmi_lower$children, bmi_lower$charges)


#2(bmi > 30)
lm_bmi_upper = lm(charges ~ I(bmi)+I(age)+I(children), data = bmi_upper)
summary(lm_bmi_upper)
plot(bmi_upper$bmi, bmi_upper$charges)
plot(bmi_upper$age, bmi_upper$charges)
plot(bmi_upper$children, bmi_upper$charges)


#--------------------------------------------------
# data分組
data1 <- data1 %>%
  mutate(
    region = as.character(region),  
    east_west = case_when(          
      region == "northeast" ~ "1", 
      region == "southeast" ~ "1", 
      region == "northwest" ~ "0", 
      region == "southwest" ~ "0", 
      TRUE ~ NA_character_         
    ),
    east_west = factor(east_west, levels = c("0", "1")))

data1 <- data1 %>%
  mutate(
    region = as.character(region),  
    north_south = case_when(          
      region == "northeast" ~ "1", 
      region == "southeast" ~ "0", 
      region == "northwest" ~ "1", 
      region == "southwest" ~ "0", 
      TRUE ~ NA_character_         
    ),
    north_south = factor(north_south, levels = c("0", "1"))  
  )
#--------------------------------------------------
#--------------------------------------------------
# 9.1
# final model
lm00 = lm(charges ~ I(age)+I(bmi>30)+I(bmi>30)*I(smoker)+I(bmi<30)*I(smoker)+I(bmi<30)+I(children)+I(sex)+I(smoker)+I(east_west)+I(north_south), data = data1)
summary(lm00)
#--------------------------------------------------
# 9.2
# backward selection
step_model <- step(lm00, direction = "backward")
summary(step_model)
#--------------------------------------------
# 9.3
# res analysis 殘差分析
res00 = step_model$residuals 
shapiro.test(res00)
# 以年齡的中位數為分割點將資料集分成兩組檢測變異數
data1 <- data1 %>%
  mutate(residuals = residuals(lm00))  
data1 <- data1 %>%
  mutate(age_group = case_when(
    age <= median(age) ~ "<=39",
    age > median(age) ~ ">39"
  ))
leveneTest(residuals ~ age_group, data = data1)





#---------------------------------------------------------------
# backward selection 
data1 <- data1 %>%
  mutate(
    bmi_above_30 = case_when(
      bmi > 30 ~ "1",  # 如果 BMI 大於 30，標記為 "1"
      bmi <= 30 ~ "0", # 如果 BMI 小於或等於 30，標記為 "0"
      TRUE ~ NA_character_  # 處理其他可能的缺失值情況
    ),
    bmi_below_30 = case_when(
      bmi <= 30 ~ "1",  # 如果 BMI 小於或等於 30，標記為 "1"
      bmi > 30 ~ "0",   # 如果 BMI 大於 30，標記為 "0"
      TRUE ~ NA_character_
    ),
    bmi_above_30 = factor(bmi_above_30, levels = c("0", "1")),  # 將變數轉為因子，定義層級
    bmi_below_30 = factor(bmi_below_30, levels = c("0", "1"))
  )

data1 <- data1 %>%
  mutate(
    bmi_above_30 = as.numeric(bmi > 30),  # 將 BMI > 30 判斷轉換為數值類型 (1 或 0)
    bmi_below_30 = as.numeric(bmi <= 30), # 將 BMI <= 30 判斷轉換為數值類型 (1 或 0)
    interaction_above_30_smoker = bmi_above_30 * as.numeric(smoker),  # 計算交互作用
    interaction_below_30_smoker = bmi_below_30 * as.numeric(smoker)   # 計算交互作用
  )

data1 <- subset(data1, select = -region)
data1 <- subset(data1, select = -region0)


lm_b=list()
lm_b[[1]] = lm(charges ~ I(age)+I(bmi>30)+I(bmi>30)*I(smoker)+I(bmi<30)*I(smoker)+I(bmi<30)+I(children)+I(sex)+I(smoker)+I(east_west)+I(north_south), data = data1)
s00 = summary(lm_b[[1]])
s00$adj.r.squared

lm_bs = list()
ar02 = c()
for(j in 1:6){
  data11 = data1[,-(j+1)]
  lm_bs[[j]] = lm(charges~., data=data11)
  ar02[j] = summary(lm_bs[[j]])$adj.r.squared
}
ar02
which.max(ar02)
lm_b[[1]] = lm_bs[[1]]
summary(lm_b[[1]])
View(lm_b[[1]])


