belly <- read.csv("GoodBelly_data.csv")
head(df)
colSums(is.na(belly))

===== EDA =====

# 觀察Raw Data 
## derived variable
belly$revenue <- belly$UnitsSold * belly$AverageRetailPrice
belly$Month <- format(as.Date(belly$Date), "%m")

# Continous Variable
## Histogram
par(mfrow=c(2,3))
hist(belly$revenue, main = "Histogram of Revenue", xlab="Revenue")
hist(UnitsSold)
hist(AverageRetailPrice)
hist(Natural)
hist(Fitness)
par(mfrow=c(1,2))
hist(log(belly$revenue), main = "Histogram of log(Revenue)", xlab="log(Revenue)")
hist(log(UnitsSold))

## Scatterplot
pairs(~ log(revenue) + log(UnitsSold) + AverageRetailPrice + Natural + Fitness, data = belly)
plot(belly$AverageRetailPrice, belly$UnitsSold,
     xlab = "Average Retail Price", ylab = "Units Sold",
     main = "Price vs Units Sold")
cor(belly$AverageRetailPrice, belly$UnitsSold)

# categorial Variable
## 資料處理
belly$Region[is.na(belly$Region)] <- "NA"
belly$Region <- as.factor(belly$Region)
belly$Store <- factor(belly$Store)
belly$Demo <- factor(belly$Demo)
belly$Endcap <- factor(belly$Endcap)
belly$SalesRep <- factor(belly$SalesRep)
belly$Demo1.3 <- factor(belly$Demo1.3)
belly$Demo4.5 <- factor(belly$Demo4.5)

## table
table(belly$Month); table(Region); table(Store); table(SalesRep); table(Endcap); table(Demo); table(Demo1.3); table(Demo4.5)
ftable(Store, Region) # 相關性高
table(SalesRep, Region) # 相關性高

# Boxplot
par(mfrow=c(2,2))
boxplot(log(belly$revenue) ~ belly$Month, xlab = "Month", ylab = "Revenue")
boxplot(log(belly$revenue) ~ Region, ylab = "Revenue")
boxplot(log(belly$revenue) ~ SalesRep, ylab = "Revenue")
boxplot(log(belly$revenue) ~ Endcap, ylab = "Revenue")
par(mfrow=c(2,2))
boxplot(log(belly$revenue) ~ Demo, ylab = "Revenue")
boxplot(log(belly$revenue) ~ Demo1.3, ylab = "Revenue")
boxplot(log(belly$revenue) ~ Demo4.5, ylab = "Revenue")

===== 單因子 ANOVA =====

## Month
aov_m <- aov(log(belly$revenue) ~ belly$Month, data = belly)
summary(aov_m)
hsdMonth <- TukeyHSD(aov_m) # Tukey 事後比較
par(fig=c(0.15,1,0,1)); plot(hsdMonth, las=1, cex.axis=0.7)
hsdMonth

## Region
aov_r <- aov(log(belly$revenue) ~ Region, data = belly)
summary(aov_r)
hsdRegion <- TukeyHSD(aov_r) # Tukey 事後比較
par(fig=c(0.15,1,0,1)); plot(hsdRegion, las=1, cex.axis=0.7)
hsdRegion

## Salesrep
aov_sr <- aov(log(belly$revenue) ~ factor(SalesRep), data = belly)
summary(aov_sr)

## Endcap
aov_end <- aov(log(belly$revenue) ~ factor(Endcap), data = belly)
summary(aov_end)

## Demo
aov_demo <- aov(log(belly$revenue) ~ Demo, data = belly)
summary(aov_demo)

aov_demo1.3 <- aov(log(belly$revenue) ~ Demo1.3, data = belly)
summary(aov_demo1.3)

aov_demo4.5 <- aov(log(belly$revenue) ~ Demo4.5, data = belly)
summary(aov_demo4.5)

# Tukey HSD 結果圖
par(mfrow = c(1, 2))
par(mar = c(4, 8, 3, 2)) 
plot(hsdMonth, las = 1, cex.axis = 0.7)
plot(hsdRegion, las = 1, cex.axis = 0.7) 


===== 雙因子 ANOVA =====

#單看地區與月份交互
dt.lm1 <- lm(log(revenue) ~ Region*Month, data = belly)
summary(dt.lm1)
anova(dt.lm1)
#加入行銷變數
dt.lm2 <- lm(log(revenue) ~ Region*Month + SalesRep + Endcap + Demo + Demo1.3 + Demo4.5, data = belly)
summary(dt.lm2)
anova(dt.lm2)

#月份
month.lm1 <- lm(log(revenue) ~ Month*SalesRep, data = belly)
summary(month.lm1)
anova(month.lm1)
library(ggplot2)
ggplot(belly, aes(x = Month, y = log(revenue), fill = SalesRep)) +
  geom_boxplot() +
  labs(title = "Log(Revenue) by Month and SalesRep Interaction",
       x = "Month", y = "log(Revenue)") +
  scale_fill_manual(values=c("#F28E8E","#64B5F6"), name="SalesRep (1=Yes, 0=No)") +
  theme_minimal(base_size=14)

month.lm2 <- lm(log(revenue) ~ Month*Endcap, data = belly)
summary(month.lm2)
anova(month.lm2)
ggplot(belly, aes(x = Month, y = log(revenue), fill = Endcap)) +
  geom_boxplot() +
  labs(title = "Log(Revenue) by Month and Endcap Interaction",
       x = "Month", y = "log(Revenue)") +
  scale_fill_manual(values=c("#F28E8E","#64B5F6"), name="Endcap (1=Yes, 0=No)") +
  theme_minimal(base_size=14)

month.lm3 <- lm(log(revenue) ~ Month * Demo, data = belly)
summary(month.lm3)
anova(month.lm3)
ggplot(belly, aes(x = Month, y = log(revenue), fill = Demo)) +
  geom_boxplot() +
  labs(title = "Log(Revenue) by Month and Demo Interaction",
       x = "Month", y = "log(Revenue)") +
  scale_fill_manual(values=c("#F28E8E","#64B5F6"), name="Demo (1=Yes, 0=No)") +
  theme_minimal(base_size=14)

month.lm4 <- lm(log(revenue) ~ Month * Demo1.3, data = belly)
summary(month.lm4)
anova(month.lm4)
ggplot(belly, aes(x = Month, y = log(revenue), fill = Demo1.3)) +
  geom_boxplot() +
  labs(title = "Log(Revenue) by Month and Demo1.3 Interaction",
       x = "Month", y = "log(Revenue)") +
  scale_fill_manual(values=c("#F28E8E","#64B5F6"), name="Demo1.3 (1=Yes, 0=No)") +
  theme_minimal(base_size=14)

month.lm5 <- lm(log(revenue) ~ Month * (Demo + Demo1.3 + Demo4.5), data = belly)
summary(month.lm5)
anova(month.lm5)
ggplot(belly, aes(x = Month, y = log(revenue), fill = Demo4.5)) +
  geom_boxplot() +
  labs(title = "Log(Revenue) by Month and Demo4.5 Interaction",
       x = "Month", y = "log(Revenue)") +
  scale_fill_manual(values=c("#F28E8E","#64B5F6"), name="Demo4.5 (1=Yes, 0=No)") +
  theme_minimal(base_size=14)

library(ggplot2)
library(tidyr)
library(dplyr)

# 長格式轉換
belly_long <- belly %>%
  pivot_longer(cols = c(Demo, Demo1.3, Demo4.5),
               names_to = "DemoType",
               values_to = "DemoValue")

# 繪圖（共用 legend）
ggplot(belly_long, aes(x = Month, y = log(revenue), fill = as.factor(DemoValue))) +
  geom_boxplot() +
  facet_wrap(~ DemoType, ncol = 3, scales = "fixed") +  # 三張小圖並排
  labs(title = "Log(Revenue) by Month and Different Demo Variables",
       x = "Month", y = "log(Revenue)",
       fill = "Demo (1=Yes, 0=No)") +
  scale_fill_manual(values = c("#F28E8E", "#64B5F6")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",      # 圖例放底下
    legend.box = "horizontal",       # 橫向排列
    strip.text = element_text(face = "bold", size = 14),  # 每個子圖標題加粗
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16)
  )

#地區
region.lm1 <-lm(log(revenue) ~ Region*Endcap, data = belly)
summary(region.lm1)
anova(region.lm1)
ggplot(belly, aes(x = Region, y = log(revenue), fill = as.factor(Endcap))) +
  geom_boxplot() +
  labs(
    title = "Log(Revenue) by Region and Endcap",
    x = "Region", y = "log(Revenue)",
    fill = "Endcap"
  ) +
  scale_fill_manual(values = c("#F28E8E", "#64B5F6"), 
                    labels = c("0 = No", "1 = Yes")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.5, "cm"),
    legend.box.margin = margin(-5, 0, -5, 0),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16)
  )

region.lm1.5 <-lm(log(revenue) ~ Region*Demo, data = belly)
summary(region.lm1.5)
anova(region.lm1.5)
ggplot(belly, aes(x = Region, y = log(revenue), fill = as.factor(Demo))) +
  geom_boxplot() +
  labs(
    title = "Log(Revenue) by Region and Demo",
    x = "Region", y = "log(Revenue)",
    fill = "Demo"
  ) +
  scale_fill_manual(values = c("#F28E8E", "#64B5F6"), 
                    labels = c("0 = No", "1 = Yes")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.5, "cm"),
    legend.box.margin = margin(-5, 0, -5, 0),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16)
  )

region.lm2 <-lm(log(revenue) ~ Region*Demo1.3, data = belly)
summary(region.lm2)
anova(region.lm2)
ggplot(belly, aes(x = Region, y = log(revenue), fill = as.factor(Demo1.3))) +
  geom_boxplot() +
  labs(
    title = "Log(Revenue) by Region and Demo1.3",
    x = "Region", y = "log(Revenue)",
    fill = "Demo1.3"
  ) +
  scale_fill_manual(values = c("#F28E8E", "#64B5F6"), 
                    labels = c("0 = No", "1 = Yes")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.5, "cm"),
    legend.box.margin = margin(-5, 0, -5, 0),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16)
  )

region.lm3 <-lm(log(revenue) ~ Region*Demo4.5, data = belly)
summary(region.lm3)
anova(region.lm3)
ggplot(belly, aes(x = Region, y = log(revenue), fill = as.factor(Demo4.5))) +
  geom_boxplot() +
  labs(
    title = "Log(Revenue) by Region and Demo4.5",
    x = "Region", y = "log(Revenue)",
    fill = "Demo4.5"
  ) +
  scale_fill_manual(values = c("#F28E8E", "#64B5F6"), 
                    labels = c("0 = No", "1 = Yes")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.5, "cm"),
    legend.box.margin = margin(-5, 0, -5, 0),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16)
  )

region.lm4 <-lm(log(revenue) ~ Endcap*(Demo+Demo1.3+Demo4.5), data = belly)
summary(region.lm4)
anova(region.lm4)



#////---------------------------------------/////

#               !!

#////---------------------------------------/////

region.lm5 <-lm(log(revenue) ~ Region * SalesRep , data = belly)
summary(region.lm5)
anova(region.lm5)

table(belly$Region, belly$SalesRep)


#==========

SalesRep_Fitness.lm <-lm(log(revenue) ~Fitness * SalesRep, data = belly)
summary(SalesRep_Fitness.lm)
anova(SalesRep_Fitness.lm)

SalesRep_Fitness.lm <-lm(log(revenue) ~Fitness + SalesRep, data = belly)
summary(SalesRep_Fitness.lm)
anova(SalesRep_Fitness.lm)

SalesRep_Natural.lm <-lm(log(revenue) ~Natural * SalesRep, data = belly)
summary(SalesRep_Natural.lm)
anova(SalesRep_Natural.lm)

SalesRep_Endcap_add.lm <-lm(log(revenue) ~ SalesRep + Endcap, data = belly)
summary(SalesRep_Endcap_add.lm)
anova(SalesRep_Endcap_add.lm)

SalesRep_Endcap.lm <-lm(log(revenue) ~ SalesRep * Endcap, data = belly)
summary(SalesRep_Endcap.lm)
anova(SalesRep_Endcap.lm)

par(mfrow=c(1,3))  
boxplot(log(revenue) ~ SalesRep, data = belly)
boxplot(log(revenue) ~ Endcap, data = belly)
boxplot(log(revenue) ~ SalesRep * Endcap, data = belly)

## Diagnostics ##
par(mfrow=c(1,2))
qqnorm(residuals(SalesRep_Endcap.lm));	qqline(residuals(SalesRep_Endcap.lm))
plot(fitted(SalesRep_Endcap.lm), residuals(SalesRep_Endcap.lm), pch=1)
abline(h=0, lty=2, col='grey')

	par(mfrow=c(1,1))
with(belly, interaction.plot(SalesRep, Endcap, log(revenue), legend=T))
with(belly, interaction.plot(Endcap, SalesRep, log(revenue), legend=T))
#==========

SalesRep_Demo.lm <-lm(log(revenue) ~ SalesRep * (Demo + Demo1.3 + Demo4.5), data = belly)
summary(SalesRep_Demo.lm)
anova(SalesRep_Demo.lm)

par(mfrow=c(1,3))  
boxplot(log(revenue) ~ SalesRep + Demo, data = belly)
boxplot(log(revenue) ~ SalesRep + Demo1.3, data = belly)
boxplot(log(revenue) ~ SalesRep + Demo4.5, data = belly)

#==========
Endcap_Fitness.lm <-lm(log(revenue) ~Fitness * Endcap, data = belly)
summary(Endcap_Fitness.lm)
anova(Endcap_Fitness.lm)

Endcap_Fitness_add.lm <-lm(log(revenue) ~Fitness + Endcap, data = belly)
summary(Endcap_Fitness_add.lm)
anova(Endcap_Fitness_add.lm)

Endcap_Natural.lm <-lm(log(revenue) ~Natural * Endcap, data = belly)
summary(Endcap_Natural.lm)
anova(Endcap_Natural.lm)

Endcap_Natural.lm2 <-lm(log(revenue) ~Endcap * Natural, data = belly)
summary(Endcap_Natural.lm2)
anova(Endcap_Natural.lm2)

Endcap_Natural_add.lm <-lm(log(revenue) ~Natural + Endcap, data = belly)
summary(Endcap_Natural_add.lm)
anova(Endcap_Natural_add.lm)

###############################
Natural.lm <-lm(log(revenue) ~Natural, data = belly)
summary(Natural.lm)
anova(Natural.lm)
###############################

Endcap_Demo.lm <-lm(log(revenue) ~ Endcap * (Demo + Demo1.3 + Demo4.5), data = belly)
summary(Endcap_Demo.lm)
anova(Endcap_Demo.lm)

par(mfrow=c(1,3))  
boxplot(log(revenue) ~ Endcap + Demo, data = belly)
boxplot(log(revenue) ~ Endcap + Demo1.3, data = belly)
boxplot(log(revenue) ~ Endcap + Demo4.5, data = belly)

	par(mfrow=c(1,1))
with(belly, interaction.plot(Endcap, Demo4.5, log(revenue), legend=T))
with(belly, interaction.plot(Endcap, Demo, log(revenue), legend=T))
with(belly, interaction.plot(Endcap, Demo1.3, log(revenue), legend=T))
with(belly, interaction.plot(Demo4.5, Endcap, log(revenue), legend=T))

table(belly$Demo, belly$Endcap )
table(belly$Demo1.3, belly$Endcap )
table(belly$Demo4.5, belly$Endcap )
#==========
Fitness_Demo.lm <-lm(log(revenue) ~ Fitness * (Demo + Demo1.3 + Demo4.5), data = belly)
summary(Fitness_Demo.lm)
anova(Fitness_Demo.lm)

library(ggplot2)
ggplot(belly, aes(x = Fitness, y = log(revenue), color = as.factor(Demo4.5))) +
  geom_point(alpha = 0.4) +                     # 散點
  geom_smooth(method = "lm", se = FALSE) +      # 各組別的迴歸線
  labs(
    title = "不同 Demo4.5 組別下 Fitness 對 log(revenue) 的關係",
    x = "Fitness",
    y = "log(revenue)",
    color = "Demo4.5"
  ) +
  theme_minimal(base_size = 14)

library(tidyr)
belly_long <- belly %>%
  pivot_longer(cols = c(Demo, Demo1.3, Demo4.5),
               names_to = "DemoType", values_to = "DemoValue")

ggplot(belly_long, aes(x = Fitness, y = log(revenue),
                       color = as.factor(DemoValue))) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~ DemoType) +
  labs(
    title = "不同 Demo 組別下 Fitness 對 log(revenue) 的迴歸線",
    x = "Fitness",
    y = "log(revenue)",
    color = "是否該 Demo 組"
  ) +
  theme_minimal(base_size = 14)
#==========

Natural_Demo.lm <-lm(log(revenue) ~ Natural* (Demo + Demo1.3 + Demo4.5), data = belly)
summary(Natural_Demo.lm)
anova(Natural_Demo.lm)

Natural_Demo.lm2 <-lm(log(revenue) ~(Demo + Demo1.3 + Demo4.5) * Natural, data = belly)
summary(Natural_Demo.lm2)
anova(Natural_Demo.lm2)

Natural_Demo_add.lm <-lm(log(revenue) ~ Natural + (Demo + Demo1.3 + Demo4.5), data = belly)
summary(Natural_Demo_add.lm)
anova(Natural_Demo_add.lm)

#==========
Demo_inter.lm <-lm(log(revenue) ~ Demo * Demo1.3 * Demo4.5, data = belly)
summary(Demo_inter.lm)
anova(Demo_inter.lm)

par(mfrow=c(1,1))
boxplot(log(revenue) ~ Demo * Demo1.3 * Demo4.5, data = belly)

	par(mfrow=c(1,1))
with(belly, interaction.plot(Demo, Demo1.3, Demo4.5, log(revenue), legend=T))
with(belly, interaction.plot(Demo4.5, Demo1.3, log(revenue), legend=T))
with(belly, interaction.plot(Demo, Demo4.5, log(revenue), legend=T))
#======== Linear Model ================

Finallm1 = lm(log(revenue) ~ Month + Region + Demo + Natural + Fitness + Demo1.3 + Demo4.5 + SalesRep + Endcap, data = belly)
summary(Finallm1)
Finallm2 <- lm(log(revenue) ~ 
  Month + Region + Demo + Natural + Fitness + Demo1.3 + Demo4.5 + 
  SalesRep + Endcap +
  Demo1.3*Demo4.5 +
  Region*Month + Region*Demo1.3 + Region*Endcap + Region*SalesRep +
  Month*SalesRep + Month*Endcap +
  SalesRep*Endcap + Endcap*Demo4.5 +
  Demo4.5*Fitness + SalesRep*Natural + Region*Natural,
  data = belly)
anova(Finallm1, Finallm2)
summary(Finallm2)
Finallm3 <- step(Finallm2)
summary(Finallm3)
anova(Finallm2, Finallm3)

par(mfrow = c(1,3))
hist(residuals(Finallm3))
plot(fitted(Finallm3), residuals(Finallm3), xlab = "Fitted", ylab = "Residuals", main = "Residuals vs Fitted")    # Residuals vs Fitted（等變異/線性）
abline(h = 0, col = "red")
qqnorm(residuals(Finallm3))
qqline(residuals(Finallm3), col = "red")
par(mfrow = c(1,1))
cd <- cooks.distance(Finallm2)
which(cd > 0.5)
cd <- cooks.distance(Finallm3)
which(cd > 0.5)
Finallm3 <- update(Finallm3, . ~ . - Region:Endcap)
library(car)
vif(Finallm3)
templm4 <- update(Finallm3, . ~ . + Region:Endcap)
plot(fitted(templm4), log(belly$revenue),
     xlab = "Predicted log(Revenue)",
     ylab = "Observed log(Revenue)",
     main = "Model Prediction vs Actual")
abline(0, 1, col = "red", lwd = 2)
dev.off()
belly$Region <- relevel(belly$Region, "SO")
fit_Finallm3 <- update(Finallm3, . ~ .)
summary(fit_Finallm3)
#////---------------------------------------/////

#                   結束

#////---------------------------------------/////
