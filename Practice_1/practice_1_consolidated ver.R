install.packages(c("tidyverse", "broom", "car", "lmtest", "sandwich", "GGally"))

library(tidyverse)
library(broom)
library(car)        # VIF
library(lmtest)     # BP test
library(sandwich)   # robust SE
library(GGally)

## Read data
steel <- read.csv("steel_ind_energy_a.csv", header=TRUE)
attach(steel)

##EDA
#Scatterplot

pairs(steel[,c("Usage_kWh","Lagging_Current","Leading_Current","CO2","Leading_Current_Power_Factor","Lagging_Current_Power_Factor","NSM")], panel=function(x,y)
{abline(lsfit(x,y)$coef, lwd=1); points(x,y)})

#Histogram

par(mfrow=c(1,4))
hist(Usage_kWh, xlab = "Usage_kWh",main = "Histogram of Usage_kWh")
hist(Lagging_Current, xlab = "Lagging_Current",main = "Histogram of Lagging_Current")
hist(Leading_Current, xlab = "Leading_Current", main = "Histogram of Leading_Current")
hist(CO2, xlab = "CO2", main = "Histogram of CO2")

par(mfrow=c(1,3))
hist(Lagging_Current_Power_Factor, xlab = "Lagging_Current_Power_Factor", main = "Histogram of Lagging_Current_Power_Factor")
hist(Leading_Current_Power_Factor, xlab = "Leading_Current_Power_Factor", main = "Histogram of Leading_Current_Power_Factor")
hist(NSM, xlab = "NSM", main = "Histogram of NSM")

steel_new <- steel[steel$CO2 != 0,]
attach(steel_new)

hist(steel_new$Usage_kWh, xlab = "Usage_kWh", main = "Usage_kWh excluding 0")
hist(steel_new$CO2, breaks = 5, xlab = "CO2", main = "CO2 excluding 0")
hist(steel_new$Lagging_Current, xlab = "Lagging_Current", main = "Lagging_Current excluding 0")

hist(log(steel_new$Usage_kWh),breaks = 9, xlab = "Usage_kWh", main = "log(Usage_kWh) excluding 0")
hist(log(steel_new$CO2), breaks = 7, xlab = "CO2", main = "log(CO2) excluding 0")
hist(log(steel_new$Lagging_Current), xlab = "Lagging_Current", main = "log(Lagging_Current) excluding 0")


##以co2為應變數
#1.全部納入
lm1 <- lm(CO2 ~ ., data=steel)
summary(lm1)

#排除ID
#1.a不看factor
lm1.a <- lm(CO2 ~ Usage_kWh + Lagging_Current + Leading_Current + NSM, data=steel)
summary(lm1.a)

#1.b只看usage和factor
lm1.b <- lm(CO2 ~ Usage_kWh + Lagging_Current_Power_Factor + Leading_Current_Power_Factor, data=steel)
summary(lm1.b)  #功率因數高 → 電能效率好 → 在相同能耗下可能 CO₂ 排放較低。

#stepwise
lm2 <- lm(CO2 ~ .-ID, data=steel)
summary(lm2)
lm2 <- step(lm2)
summary(lm2)

par(mfrow=c(1,3))

plot(fitted(lm1.b), residuals(lm1.b), xlab="Fitted", ylab="Residuals"); abline(h=0)
hist(residuals(lm1.b))
qqnorm(residuals(lm1.b), ylab="Residuals"); qqline(residuals(lm1.b))

##co2取log
##不排除0
lm1.b_log_0 <- lm(log1p(CO2) ~ log1p(Usage_kWh) + Lagging_Current_Power_Factor + Leading_Current_Power_Factor, data=steel)
summary(lm1.b_log_0)

###排除0
##log(co2)
steel_clean <- subset(steel, CO2 > 0 & !is.na(CO2))
lm1.b_log <- lm(log(CO2) ~ Usage_kWh + 
                  Lagging_Current_Power_Factor + 
                  Leading_Current_Power_Factor,
                data = steel_clean)
summary(lm1.b_log)
###排除0
##co2&usage都取log
steel_clean_2 <- subset(steel_clean, Usage_kWh > 0 & !is.na(Usage_kWh))
lm1.c_log <- lm(log(CO2) ~ log(Usage_kWh) + 
                  Lagging_Current_Power_Factor + 
                  Leading_Current_Power_Factor,
                data = steel_clean_2)
summary(lm1.c_log)
vif(lm1.c_log)

par(mfrow=c(3,3))
#LOG_保留0
plot(fitted(lm1.b_log_0), residuals(lm1.b_log_0), xlab="Fitted", ylab="Residuals"); abline(h=0)
hist(residuals(lm1.b_log_0))
qqnorm(residuals(lm1.b_log_0), ylab="Residuals"); qqline(residuals(lm1.b_log_0))

#LOG_排除0
plot(fitted(lm1.c_log), residuals(lm1.c_log), xlab="Fitted", ylab="Residuals"); abline(h=0)
hist(residuals(lm1.c_log))
qqnorm(residuals(lm1.c_log), ylab="Residuals"); qqline(residuals(lm1.c_log))
#未取log
plot(fitted(lm1.b), residuals(lm1.b), xlab="Fitted", ylab="Residuals"); abline(h=0)
hist(residuals(lm1.b))
qqnorm(residuals(lm1.b), ylab="Residuals"); qqline(residuals(lm1.b))

#CO2 model
steel_no_zero <- steel[steel$CO2 > 0, ]
png("integrated_histograms.png", width = 1200, height = 900)
par(mfrow = c(2, 7), mar = c(4, 4, 2, 1)) 
hist(steel_no_zero$CO2, main = "original CO2", xlab = "CO2", breaks = 20)
hist(steel_no_zero$Usage_kWh, main = "original Usage_kWh", xlab = "Usage_kWh", breaks = 20)
hist(steel_no_zero$Lagging_Current, main = "original Lagging_Current", xlab = "Lagging_Current", breaks = 20)
hist(steel_no_zero$Leading_Current, main = "original Leading_Current", xlab = "Leading_Current", breaks = 20)
hist(steel_no_zero$Lagging_Current_Power_Factor, main = "original Lagging_Current_Power_Factor", xlab = "Lagging_Current_Power_Factor", breaks = 20)
hist(steel_no_zero$Leading_Current_Power_Factor, main = "original Leading_Current_Power_Factor", xlab = "Leading_Current_Power_Factor", breaks = 20)
hist(steel_no_zero$NSM, main = "original NSM", xlab = "NSM", breaks = 20)

hist(log(steel_no_zero$CO2), main = "log(CO2)", xlab = "log(CO2+1)", breaks = 20)
hist(log(steel_no_zero$Usage_kWh + 1), main = "log(Usage+1)", xlab = "log(Usage+1)", breaks = 20)
hist(log(steel_no_zero$Lagging_Current + 1), main = "log(Lagging+1)", xlab = "log(Lagging+1)", breaks = 20)
dev.off()

lm1 <- lm(CO2 ~ Usage_kWh + Lagging_Current + Leading_Current + Lagging_Current_Power_Factor + Leading_Current_Power_Factor + NSM, data = steel)
summary(lm1)
png("lm1residual.png", width = 1200, height = 400)
par(mfrow = c(1, 3))
qqnorm(residuals(lm1), main = "QQ Plot - lm1 (complete model)")
qqline(residuals(lm1), col = "red")
hist(residuals(lm1), main = "histogram - lm1")
plot(fitted(lm1), residuals(lm1), 
     main = "residual vs fitted - lm1", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")
dev.off()
lm1.1 <- lm(CO2 ~ Usage_kWh + Lagging_Current + Leading_Current + NSM, data = steel)
summary(lm1.1)
png("lm1.12residual.png", width = 1200, height = 1200)
par(mfrow = c(2, 3))
qqnorm(residuals(lm1.1), main = "QQ Plot - lm1.1 (remove Factors)")
qqline(residuals(lm1.1), col = "red")
hist(residuals(lm1.1), main = "histogram - lm1.1")
plot(fitted(lm1.1), residuals(lm1.1), 
     main = "residual vs fitted - lm1.1", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")
lm1.2 <- lm(CO2 ~ Usage_kWh + Lagging_Current_Power_Factor + Leading_Current_Power_Factor, data = steel)
summary(lm1.2)
qqnorm(residuals(lm1.2), main = "QQ Plot - lm1.2 (using Usage and Factors)")
qqline(residuals(lm1.2), col = "red")
hist(residuals(lm1.2), main = "histogram - lm1.2")
plot(fitted(lm1.2), residuals(lm1.2), 
     main = "residual vs fitted - lm1.2", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")
dev.off()


steel_no_zero <- steel[steel$CO2 > 0, ]
attach(steel_no_zero)
lm2 <- lm(CO2 ~ Usage_kWh + Lagging_Current + Leading_Current + Lagging_Current_Power_Factor + Leading_Current_Power_Factor + NSM, data = steel_no_zero)
summary(lm2)
png("lm2residual.png", width = 1200, height = 1200)
par(mfrow = c(3, 3))
qqnorm(residuals(lm2), main = "QQ Plot - lm2 (remove CO2 = 0)")
qqline(residuals(lm2), col = "red")
hist(residuals(lm2), main = "histogram - lm2")
plot(fitted(lm2), residuals(lm2), 
     main = "residual vs fitted - lm2", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")
lm2.1 <- lm(log(CO2) ~ log(Usage_kWh + 1) + Lagging_Current + Leading_Current + Lagging_Current_Power_Factor + Leading_Current_Power_Factor + NSM, data = steel_no_zero)
summary(lm2.1)
qqnorm(residuals(lm2.1), main = "QQ Plot - lm2.1 (log(CO2), log(Usage))")
qqline(residuals(lm2.1), col = "red")
hist(residuals(lm2.1), main = "histogram - lm2.1")
plot(fitted(lm2.1), residuals(lm2.1), 
     main = "residual vs fitted - lm2.1", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")

lm2.2 <- lm(log(CO2) ~ log(Usage_kWh + 1) + log(Lagging_Current + 1) + Leading_Current + Lagging_Current_Power_Factor + Leading_Current_Power_Factor + NSM, data = steel_no_zero)
summary(lm2.2)
qqnorm(residuals(lm2.2), main = "QQ Plot - lm2.2 (log(CO2), log(Usage), log(Lagging_Current))")
qqline(residuals(lm2.2), col = "red")
hist(residuals(lm2.2), main = "histogram - lm2.2")
plot(fitted(lm2.2), residuals(lm2.2), 
     main = "residual vs fitted - lm2.2", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")
dev.off()

lm3 <- lm(log(CO2 + 1) ~ log(Usage_kWh + 1) + log(Lagging_Current + 1) + Leading_Current + Lagging_Current_Power_Factor + Leading_Current_Power_Factor + NSM, data = steel)
summary(lm3)
png("lm3residual.png", width = 1200, height = 400)
par(mfrow = c(1, 3))
qqnorm(residuals(lm3), main = "QQ Plot - lm3 (complete model)")
qqline(residuals(lm3), col = "red")
hist(residuals(lm3), main = "histogram - lm3")
plot(fitted(lm3), residuals(lm3), 
     main = "residual vs fitted - lm3", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")
dev.off()

summary(lm2.2)
calculate_vif <- function(model) {
  X <- model.matrix(model)[, -1]
  cor_matrix <- cor(X)
  vif_values <- diag(solve(cor_matrix))
  return(vif_values)
}

cat("lm2.2 模型的 VIF 值：\n")
vif_lm2.2 <- calculate_vif(lm2.2)
print(vif_lm2.2)
steel_no_zero <- steel[steel$CO2 > 0, ]

steel_transformed <- steel_no_zero
steel_transformed$log_CO2 <- log(steel_no_zero$CO2)
steel_transformed$log_Usage <- log(steel_no_zero$Usage_kWh + 1)
steel_transformed$log_Lagging <- log(steel_no_zero$Lagging_Current + 1)

png("pairs.png", width = 1200, height = 1200)
par(pty = "s")
vars_for_pairs <- c("log_CO2", "log_Usage", "log_Lagging", "Leading_Current", 
                    "Lagging_Current_Power_Factor", "Leading_Current_Power_Factor", "NSM")
pairs(steel_transformed[, vars_for_pairs], main = "變數關係圖")
dev.off()

steel_transformed$logLagginglogUsageAvg <-
  (steel_transformed$log_Lagging + steel_transformed$log_Usage) / 2

lm2.2 <- lm(
  log_CO2 ~ logLagginglogUsageAvg + Leading_Current +
    Lagging_Current_Power_Factor + Leading_Current_Power_Factor + NSM,
  data = steel_transformed
)
summary(lm2.2)
vif_lm2.2 <- calculate_vif(lm2.2)
print(vif_lm2.2)

lm4 <- step(lm2.2)
summary(lm4)
vif_lm4 <- calculate_vif(lm4)
print(vif_lm4)
png("lm4residual.png", width = 1200, height = 400)
par(mfrow = c(1, 3))
qqnorm(residuals(lm4), main = "QQ Plot - lm4 (complete model)")
qqline(residuals(lm4), col = "red")
hist(residuals(lm4), main = "histogram - lm4")
plot(fitted(lm4), residuals(lm4), 
     main = "residual vs fitted - lm4", 
     xlab = "fitted", ylab = "residual")
abline(h = 0, col = "red")
dev.off()
png("outlier.png", width = 400, height = 400)
plot(lm4, which = 4, main = "Cook's distance")
dev.off()

#usage model
lm_usage <- lm(Usage_kWh ~ CO2 + Lagging_Current + Leading_Current +
                 Lagging_Current_Power_Factor + Leading_Current_Power_Factor +
                 sin(2*pi*NSM/86400) + cos(2*pi*NSM/86400),
               data = steel)

summary(lm_usage)

# 殘差診斷圖
par(mfrow=c(2,2))
plot(lm_usage)   
par(mfrow=c(1,1))
hist(residuals(lm_usage),breaks=10)

par(mfrow=c(1,3))

plot(fitted(lm_usage), residuals(lm_usage), xlab="Fitted", ylab="Residuals"); abline(h=0)

hist(residuals(lm_usage),breaks=10)

qqnorm(residuals(lm_usage), ylab="Residuals"); qqline(residuals(lm_usage))


vif(lm_usage)

#===========================================================

# 原始模型 log(Y) ============================================


lm_usage_log <- lm(log(Usage_kWh) ~ CO2 + Lagging_Current + Leading_Current +
                     Lagging_Current_Power_Factor + Leading_Current_Power_Factor +
                     sin(2*pi*NSM/86400) + cos(2*pi*NSM/86400),
                   data = steel)

summary(lm_usage_log)

# 殘差診斷圖
par(mfrow=c(2,2))
plot(lm_usage_log)   
par(mfrow=c(1,1))
hist(residuals(lm_usage_log),breaks=10)

par(mfrow=c(1,3))

plot(fitted(lm_usage_log), residuals(lm_usage_log), xlab="Fitted", ylab="Residuals"); abline(h=0)

hist(residuals(lm_usage_log),breaks=10)

qqnorm(residuals(lm_usage_log), ylab="Residuals"); qqline(residuals(lm_usage_log))


vif(lm_usage_log)

#===========================================================

# log(Y)模型 刪除 CO2 ========================================


lm_usage_log_v1 <- lm(log(Usage_kWh) ~ Lagging_Current + Leading_Current +
                        Lagging_Current_Power_Factor + Leading_Current_Power_Factor +
                        sin(2*pi*NSM/86400) + cos(2*pi*NSM/86400),
                      data = steel)

summary(lm_usage_log_v1)

# 殘差診斷圖
par(mfrow=c(2,2))
plot(lm_usage_log_v1)   
par(mfrow=c(1,1))
hist(residuals(lm_usage_log_v1),breaks=10)

par(mfrow=c(1,3))

plot(fitted(lm_usage_log_v1), residuals(lm_usage_log_v1), xlab="Fitted", ylab="Residuals"); abline(h=0)

hist(residuals(lm_usage_log_v1),breaks=10)

qqnorm(residuals(lm_usage_log_v1), ylab="Residuals"); qqline(residuals(lm_usage_log_v1))


vif(lm_usage_log_v1)

#===========================================================

# log(Y)模型 刪除 CO2, Leading_Current =======================


lm_usage_log_v2 <- lm(log(Usage_kWh) ~ Lagging_Current +
                        Lagging_Current_Power_Factor + Leading_Current_Power_Factor +
                        sin(2*pi*NSM/86400) + cos(2*pi*NSM/86400),
                      data = steel)

summary(lm_usage_log_v2)

# 殘差診斷圖
par(mfrow=c(2,2))
plot(lm_usage_log_v2)   
par(mfrow=c(1,1))
hist(residuals(lm_usage_log_v2),breaks=10)

par(mfrow=c(1,3))

plot(fitted(lm_usage_log_v2), residuals(lm_usage_log_v2), xlab="Fitted", ylab="Residuals"); abline(h=0)

hist(residuals(lm_usage_log_v2),breaks=10)

qqnorm(residuals(lm_usage_log_v2), ylab="Residuals"); qqline(residuals(lm_usage_log_v2))

vif(lm_usage_log_v2)

#===========================================================

# 抓 Cook’s Distance, Leverage (hat values)==================

cd <- cooks.distance(lm_usage_log_v2)
plot(cd, type="h")
abline(h = 4/nrow(df), col="red")


hat <- hatvalues(lm_usage_log_v2)
plot(hat) 
abline(h = 2*mean(hat), col="red")

n <- nrow(steel)
high_cd <- which(cd > 4/n)
high_hat <- which(hat > 2*mean(hat))

# 找出同時在兩邊的
influential <- intersect(high_cd, high_hat)
influential

#===========================================================

# STEEL[-influential, ] v2.1 ===============================

steel_inf <- steel[-influential, ]
nrow(steel_inf)

lm_usage_log_v2.1 <- lm(log(Usage_kWh) ~ Lagging_Current +
                          Lagging_Current_Power_Factor + Leading_Current_Power_Factor +
                          sin(2*pi*NSM/86400) + cos(2*pi*NSM/86400),
                        data = steel_inf)
summary(lm_usage_log_v2.1)

# 殘差診斷圖
par(mfrow=c(2,2))
plot(lm_usage_log_v2.1)   
par(mfrow=c(1,1))
hist(residuals(lm_usage_log_v2.1),breaks=10)

par(mfrow=c(1,3))

plot(fitted(lm_usage_log_v2.1), residuals(lm_usage_log_v2.1), xlab="Fitted", ylab="Residuals"); abline(h=0)

hist(residuals(lm_usage_log_v2.1),breaks=10)

qqnorm(residuals(lm_usage_log_v2.1), ylab="Residuals"); qqline(residuals(lm_usage_log_v2.1))
#==================改善殘差缺乏獨立性的問題==================


# 觀察 lm_usage_log_v2.1 模型中的各變數散佈圖

# 建立新變數
steel_inf$log_Usage <- log(steel_inf$Usage_kWh)
steel_inf$sin_term <- sin(2*pi*steel_inf$NSM/86400)
steel_inf$cos_term <- cos(2*pi*steel_inf$NSM/86400)

vars <- steel_inf[, c("log_Usage", 
                      "Lagging_Current", 
                      "Lagging_Current_Power_Factor", 
                      "Leading_Current_Power_Factor", 
                      "sin_term", 
                      "cos_term")]
# 畫散佈圖矩陣
pairs(vars, main = "Scatterplot Matrix of log(Usage_kWh) and Predictors")

# 發現在 log_Usage = 3 的臨界點前後，資料呈現出不同的分布特徵

# 在 log_Usage = 3 的地方切兩組

steel_inf$group <- ifelse(steel_inf$log_Usage <= 3, "Low", "High")

######## when log_Usage > 3 ######

nrow(subset(steel_inf, group == "High"))

# Lagging_Current_Power_Factor與log_Usage呈現非線性關係

steel_inf$Lagging_Current_Power_Factor_sqr = steel_inf$Lagging_Current_Power_Factor ^ 2

model_high <- lm(log_Usage ~ Lagging_Current +
                   Lagging_Current_Power_Factor_sqr +
                   Leading_Current_Power_Factor +
                   sin_term +
                   cos_term,
                 data = subset(steel_inf, group == "High"))
summary(model_high)

#去掉sin_term, cos_term(p-value過高)

model_high2 <- lm(log_Usage ~ Lagging_Current +
                    Lagging_Current_Power_Factor_sqr +
                    Leading_Current_Power_Factor,
                  data = subset(steel_inf, group == "High"))
summary(model_high2)

#變數略少且殘差仍異常分布，加回CO2變數(與y高度線性相關的變數)測試

model_high3 <- lm(log_Usage ~ CO2 + Lagging_Current +
                    Lagging_Current_Power_Factor_sqr +
                    Leading_Current_Power_Factor,
                  data = subset(steel_inf, group == "High"))
summary(model_high3)

#再檢查一次共線性
vif(model_high3)

#去掉Lagging_Current(VIF > 10)
model_high4 <- lm(log_Usage ~ CO2 +
                    Lagging_Current_Power_Factor_sqr +
                    Leading_Current_Power_Factor,
                  data = subset(steel_inf, group == "High"))
summary(model_high4)
vif(model_high4)

#最終模型散佈圖
data_high <- subset(steel_inf, group == "High")
data_high$Lagging_Current_Power_Factor_sqr <- data_high$Lagging_Current_Power_Factor^2
vars_high <- data_high[, c("log_Usage",
                           "CO2",
                           "Lagging_Current_Power_Factor_sqr",
                           "Leading_Current_Power_Factor")]
pairs(vars_high, 
      main = "Scatterplot Matrix - model_high4 (High group)")

#檢查異常值(結果:無異常)
cooklm <- cooks.distance(model_high4)	
plot(cooklm, xlab="ID number")
cooklm[cooklm > 1.0] 
cooklm[cooklm > 0.5]

#殘差圖
par(mfrow=c(1,3))
plot(fitted(model_high4), residuals(model_high4), xlab="Fitted", ylab="Residuals"); abline(h=0)
hist(residuals(model_high4),breaks=10)
qqnorm(residuals(model_high4), ylab="Residuals"); qqline(residuals(model_high4))

######## when log_Usage <= 3 #######

nrow(subset(steel_inf, group == "Low"))

# 散佈圖顯示Leading_Current_Power_Factor呈右偏

steel_inf$log_Leading_Current_Power_Factor <- log(steel_inf$Leading_Current_Power_Factor)

model_low <- lm(log_Usage ~ Lagging_Current +
                  Lagging_Current_Power_Factor +
                  log_Leading_Current_Power_Factor +
                  sin_term +
                  cos_term,
                data = subset(steel_inf, group == "Low"))

summary(model_low) #R平方僅0.6476，解釋效力弱

