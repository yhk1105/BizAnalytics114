### ============================================================
### 0. 讀取資料 + 基本清理 + Log-transform
### ============================================================

df <- read.csv("framingham.csv")
attach(df)
head(df)
summary(df)

# 檢查每欄的缺失值數量
na_counts <- sapply(df, function(x) sum(is.na(x)))
na_counts[na_counts > 0]
# 處理缺失值：刪除所有含缺失值的列
df <- na.omit(df)
nrow(df)        ##3656
# Nominal -> factor
df$male             <- as.factor(df$male)
df$currentSmoker    <- as.factor(df$currentSmoker)
df$BPMeds           <- as.factor(df$BPMeds)
df$prevalentStroke  <- as.factor(df$prevalentStroke)
df$prevalentHyp     <- as.factor(df$prevalentHyp)
df$diabetes         <- as.factor(df$diabetes)
df$TenYearCHD       <- as.factor(df$TenYearCHD)

### ============================================================
### 1. EDA & 交互作用圖
### ============================================================

# 檢查目標變數分佈
chd_table <- table(df$TenYearCHD)
chd_table

# 觀察Raw Data 
# Continous Variable
## Histogram
par(mfrow=c(2,4))
hist(age)
hist(cigsPerDay)
hist(totChol)
hist(sysBP)
hist(diaBP)
hist(BMI)
hist(heartRate)
hist(glucose)

# Log transform continuous variables
df$log_cigsPerDay  <- log(df$cigsPerDay + 1)   # avoid log(0)
df$log_glucose     <- log(df$glucose)
df$log_totChol     <- log(df$totChol)
df$log_sysBP       <- log(df$sysBP)
df$log_BMI         <- log(df$BMI)
df$log_heartRate   <- log(df$heartRate)

# 移除 RAW 版本，避免進入模型
df$cigsPerDay <- NULL
df$glucose    <- NULL
df$totChol    <- NULL
df$sysBP      <- NULL
df$BMI        <- NULL
df$heartRate  <- NULL
df$education  <- NULL
attach(df)

## Histogram after log transform
dev.new()
par(mfrow=c(2,3))
hist(log_cigsPerDay)
hist(log_totChol)
hist(log_sysBP)
hist(log_BMI)
hist(log_heartRate)
hist(log_glucose)

## Scatterplot
pairs(~ age + log_cigsPerDay + log_totChol + log_sysBP + diaBP + log_BMI + log_heartRate + log_glucose, data = df)
plot(log_sysBP, diaBP)
cor(log_sysBP, diaBP)

## Boxplot
numerical_vars <- c("age", "log_cigsPerDay", "log_totChol", "log_sysBP", "diaBP", "log_BMI", "log_heartRate", "log_glucose")
dev.new()
par(mfrow = c(2, 4))
for (var in numerical_vars){
    formula_str <- paste(var, "~ TenYearCHD")
    fmla <- as.formula(formula_str)
    boxplot(fmla,
            data = df,
            main = paste("Boxplot of", var, "by TenYearCHD"),
            xlab = "Ten Year CHD Risk",
            ylab = var
    )
}

# 類別變數
# table
categorical_vars <- c("TenYearCHD", "male", "currentSmoker", "BPMeds", "prevalentStroke", "prevalentHyp", "diabetes")
for (var in categorical_vars){
    cat(paste("\n--- 變數 (", var, ") 與 TenYearCHD 的列聯表 ---\n"))
    contingency_table <- table(df_clean[[var]], df_clean$TenYearCHD)
    print(contingency_table)
}

##交互作用
# 觀察變數
bin_vars <- c("diabetes", "prevalentHyp", "prevalentStroke",
              "male", "currentSmoker", "BPMeds")

df[bin_vars] <- lapply(df[bin_vars], function(x) factor(x, levels = c(0, 1)))
df$TenYearCHD_num <- as.numeric(as.character(df$TenYearCHD))
df$currentSmoker_num <- as.numeric(as.character(df$currentSmoker))

dev.new()
plot_interaction <- function(cat, cont, main_title, xlab = cont) {

  form <- as.formula(paste("TenYearCHD ~", cat, "*", cont))
  m <- glm(form, data = df, family = binomial)
  x_seq <- seq(min(df[[cont]], na.rm = TRUE), max(df[[cont]], na.rm = TRUE), length = 200)
  lev <- levels(df[[cat]])

  nd0 <- data.frame(x_seq)
  names(nd0)[1] <- cont
  nd0[[cat]] <- factor(lev[1], levels = lev)
  nd1 <- data.frame(x_seq)
  names(nd1)[1] <- cont
  nd1[[cat]] <- factor(lev[2], levels = lev)
  
  p0 <- predict(m, newdata = nd0, type = "response")
  p1 <- predict(m, newdata = nd1, type = "response")
  d0 <- df[df[[cat]] == lev[1], ]
  d1 <- df[df[[cat]] == lev[2], ]

  plot(x_seq, p0, type = "l", col = 2, ylim = c(0, 1), xlab = xlab, ylab = "Predicted Probability", main = main_title)
  lines(x_seq, p1, col = 4)
  points(d0[[cont]], jitter(d0$TenYearCHD_num, factor = 0.15), pch = 1, col = "black")
  points(d1[[cont]], jitter(d1$TenYearCHD_num, factor = 0.15), pch = 17, col = "black")
  legend("topleft", legend = paste(cat, "=", lev), pch = c(1, 17), bty = "n")
  x_lab <- min(x_seq) + 0.7 * (max(x_seq) - min(x_seq)) 
  idx <- which.min(abs(x_seq - x_lab))
  text(x = x_lab, y = p0[idx], labels = paste0(cat, " = ", lev[1]), col = 2, adj = c(0, 0))
  text(x = x_lab, y = p1[idx], labels = paste0(cat, " = ", lev[2]), col = 4, adj = c(0, 0))
}
dev.new()
par(mfrow = c(2, 2))
plot_interaction("male", "currentSmoker_num", main_title = "male × currentSmoker", xlab = "currentSmoker (0/1)")
plot_interaction("diabetes", "age", main_title = "age × diabetes", xlab = "age")
plot_interaction("diabetes", "log_BMI", main_title = "diabetes × log_BMI", xlab = "log_BMI")
plot_interaction("BPMeds", "log_BMI", main_title = "BPMeds × log_BMI", xlab = "log_BMI")
dev.new()
par(mfrow = c(2, 2))
plot_interaction("diabetes", "log_glucose", main_title = "diabetes × log_glucose", xlab = "log_glucose")
plot_interaction("prevalentHyp", "log_glucose", main_title = "prevalentHyp × log_glucose", xlab = "log_glucose")
plot_interaction("prevalentStroke","log_heartRate", main_title = "prevalentStroke × log_heartRate", xlab = "log_heartRate")


### ============================================================
### 2. GLM 單因子分析 WALD'S + LRT
### ============================================================

# 單因子 GLM 模型
all_predictors <- c(
    # 數值變數
    "age", 
    "log_cigsPerDay",
    "log_totChol", 
    "log_sysBP", 
    "diaBP", 
    "log_BMI", 
    "log_heartRate", 
    "log_glucose",    
    
    # 類別變數 
    "male", "currentSmoker", "BPMeds", 
    "prevalentStroke", "prevalentHyp", "diabetes"
)

all_predictors
length(all_predictors)

for (var in all_predictors) {

    formula_str <- paste("TenYearCHD ~", var)
    fmla <- as.formula(formula_str)
    model_univariate <- glm(
        fmla,
        data = df,
        family = binomial
    )
    cat("\n--------------------------------------------------------------\n")
    cat(paste("--- 單因子模型: TenYearCHD ~", var, " ---\n"))
    print(summary(model_univariate))
    cat(paste("\n--- 變數 (", var, ") 的勝算比 (Odds Ratio) ---\n"))
    print(exp(coef(model_univariate)))

    # 6. Wald's Test & C.I. for beta_1
    print(confint.default(model_univariate))

    # 7. LRT / Drop-in-Deviance Test for beta_1 
    df_diff <- model_univariate$df.null - model_univariate$df.residual
    print(1-pchisq(model_univariate$null.deviance-deviance(model_univariate), df_diff))

    cat("--------------------------------------------------------------\n")

}
### ============================================================
### 3. GLM 雙因子分析
### ============================================================

### ============================================================
### 3.1. baseline 模型（控制所有其他變數）
### ============================================================

model_base <- glm(TenYearCHD ~ ., data = df, family = binomial)

summary(model_base)

### ============================================================
### 3.2. 所有交互作用組合
### ============================================================

interaction_pairs <- list(

  # Sex
  c("male", "age"),
  c("male", "currentSmoker"),
  c("male", "log_cigsPerDay"),
  c("male", "BPMeds"),
  c("male", "prevalentStroke"),
  c("male", "prevalentHyp"),
  c("male", "diabetes"),
  c("male", "log_totChol"),
  c("male", "log_sysBP"),
  c("male", "diaBP"),
  c("male", "log_BMI"),
  c("male", "log_heartRate"),
  c("male", "log_glucose"),

  # Age
  c("age", "currentSmoker"),
  c("age", "log_cigsPerDay"),
  c("age", "BPMeds"),
  c("age", "prevalentStroke"),
  c("age", "prevalentHyp"),
  c("age", "diabetes"),
  c("age", "log_totChol"),
  c("age", "log_sysBP"),
  c("age", "diaBP"),
  c("age", "log_BMI"),
  c("age", "log_heartRate"),
  c("age", "log_glucose"),

  # Current Smoker
  c("currentSmoker", "log_cigsPerDay"),
  c("currentSmoker", "BPMeds"),
  c("currentSmoker", "prevalentStroke"),
  c("currentSmoker", "prevalentHyp"),
  c("currentSmoker", "diabetes"),
  c("currentSmoker", "log_totChol"),
  c("currentSmoker", "log_sysBP"),
  c("currentSmoker", "diaBP"),
  c("currentSmoker", "log_BMI"),
  c("currentSmoker", "log_heartRate"),
  c("currentSmoker", "log_glucose"),

  # Cigs Per Day (log)
  c("log_cigsPerDay", "BPMeds"),
  c("log_cigsPerDay", "prevalentStroke"),
  c("log_cigsPerDay", "prevalentHyp"),
  c("log_cigsPerDay", "diabetes"),
  c("log_cigsPerDay", "log_totChol"),
  c("log_cigsPerDay", "log_sysBP"),
  c("log_cigsPerDay", "diaBP"),
  c("log_cigsPerDay", "log_BMI"),
  c("log_cigsPerDay", "log_heartRate"),
  c("log_cigsPerDay", "log_glucose"),

  # BP Meds
  c("BPMeds", "prevalentStroke"),
  c("BPMeds", "prevalentHyp"),
  c("BPMeds", "diabetes"),
  c("BPMeds", "log_totChol"),
  c("BPMeds", "log_sysBP"),
  c("BPMeds", "diaBP"),
  c("BPMeds", "log_BMI"),
  c("BPMeds", "log_heartRate"),
  c("BPMeds", "log_glucose"),

  # Prevalent Stroke
  c("prevalentStroke", "prevalentHyp"),
  c("prevalentStroke", "diabetes"),
  c("prevalentStroke", "log_totChol"),
  c("prevalentStroke", "log_sysBP"),
  c("prevalentStroke", "diaBP"),
  c("prevalentStroke", "log_BMI"),
  c("prevalentStroke", "log_heartRate"),
  c("prevalentStroke", "log_glucose"),

  # Prevalent Hyp
  c("prevalentHyp", "diabetes"),
  c("prevalentHyp", "log_totChol"),
  c("prevalentHyp", "log_sysBP"),
  c("prevalentHyp", "diaBP"),
  c("prevalentHyp", "log_BMI"),
  c("prevalentHyp", "log_heartRate"),
  c("prevalentHyp", "log_glucose"),

  # Diabetes
  c("diabetes", "log_totChol"),
  c("diabetes", "log_sysBP"),
  c("diabetes", "diaBP"),
  c("diabetes", "log_BMI"),
  c("diabetes", "log_heartRate"),
  c("diabetes", "log_glucose"),

  # Tot Chol (log)
  c("log_totChol", "log_sysBP"),
  c("log_totChol", "diaBP"),
  c("log_totChol", "log_BMI"),
  c("log_totChol", "log_heartRate"),
  c("log_totChol", "log_glucose"),

  # Sys BP (log)
  c("log_sysBP", "diaBP"),
  c("log_sysBP", "log_BMI"),
  c("log_sysBP", "log_heartRate"),
  c("log_sysBP", "log_glucose"),

  # Dia BP
  c("diaBP", "log_BMI"),
  c("diaBP", "log_heartRate"),
  c("diaBP", "log_glucose"),

  # BMI (log)
  c("log_BMI", "log_heartRate"),
  c("log_BMI", "log_glucose"),

  # Heart Rate (log)
  c("log_heartRate", "log_glucose")

)

### ============================================================
### 3.3A. 控制所有變數：Wald + LRT
### ============================================================

test_interaction_controlled <- function(A, B) {

  # 含交互作用模型
  f_int <- as.formula(paste0("TenYearCHD ~ . + ", A, ":", B))
  model_int <- glm(f_int, data = df, family = binomial)

  # LRT: baseline vs model_int
  a <- anova(model_base, model_int, test = "Chisq")
  p_LRT <- a$`Pr(>Chi)`[2]

  # Wald test
  summ <- summary(model_int)
  tab  <- summ$coefficients

  pattern <- paste0(A, ".*:", B, "|", B, ".*:", A)
  idx <- grep(pattern, rownames(tab))

  if (length(idx) == 1) {
    p_Wald <- tab[idx, "Pr(>|z|)"]
  } else {
    p_Wald <- NA
  }

  return(data.frame(
    A = A, B = B,
    p_LRT = p_LRT,
    p_Wald = p_Wald
  ))
}


controlled_results <- do.call(
  rbind,
  lapply(interaction_pairs, function(x) test_interaction_controlled(x[1], x[2]))
)


controlled_results$LRT_sig  <- ifelse(controlled_results$p_LRT  < 0.05, "YES", "NO")
controlled_results$Wald_sig <- ifelse(controlled_results$p_Wald < 0.05, "YES", "NO")

controlled_results <- controlled_results[order(controlled_results$p_LRT), ]


### ============================================================
### 3.3B. 不控制其他變數：A+B vs A+B+A×B
### ============================================================

test_interaction_simple <- function(A, B) {

  f_simple <- as.formula(paste0("TenYearCHD ~ ", A, " + ", B))
  model_simple <- glm(f_simple, data = df, family = binomial)

  f_int <- as.formula(paste0("TenYearCHD ~ ", A, " * ", B))
  model_int <- glm(f_int, data = df, family = binomial)

  a <- anova(model_simple, model_int, test = "Chisq")
  p_LRT <- a$`Pr(>Chi)`[2]

  summ <- summary(model_int)
  tab  <- summ$coefficients

  pattern <- paste0(A, ".*:", B, "|", B, ".*:", A)
  idx <- grep(pattern, rownames(tab))

  p_Wald <- ifelse(length(idx)==1, tab[idx, "Pr(>|z|)"], NA)

  return(data.frame(
    A = A, B = B,
    p_LRT = p_LRT,
    p_Wald = p_Wald
  ))
}

simple_results <- do.call(
  rbind,
  lapply(interaction_pairs, function(x) test_interaction_simple(x[1], x[2]))
)

simple_results$LRT_sig  <- ifelse(simple_results$p_LRT  < 0.05, "YES", "NO")
simple_results$Wald_sig <- ifelse(simple_results$p_Wald < 0.05, "YES", "NO")

simple_results <- simple_results[order(simple_results$p_LRT), ]


### ============================================================
### 3.4. 印出結果
### ============================================================

cat("\n\n================ 控制所有變數 ================\n")
print(controlled_results)

cat("\n\n================ 不控制變數 ================\n")
print(simple_results)


### ============================================================
### 3.5. 輸出成 CSV
### ============================================================

write.csv(controlled_results, "interaction_results_controlled_log.csv", row.names=FALSE)
write.csv(simple_results, "interaction_results_simple_log.csv", row.names=FALSE)









###############################



### ============================================================
### 函數：針對單一交互作用做完整分析
### ============================================================

analyze_interaction <- function(A, B, data=df) {
  
  cat("\n\n============================================================\n")
  cat("分析交互作用：", A, " × ", B, "\n")
  cat("============================================================\n\n")
  
  # Baseline model（無交互作用）
  f_base <- as.formula(
    "TenYearCHD ~ male + age + currentSmoker + log_cigsPerDay +
     BPMeds + prevalentStroke + prevalentHyp + diabetes + 
     log_totChol + log_sysBP + diaBP + log_BMI + log_heartRate + log_glucose"
  )
  
  model_base <- glm(f_base, data=data, family=binomial)
  
  # Full model（加入交互作用）
  f_full <- as.formula(
    paste0(
      "TenYearCHD ~ male + age + currentSmoker + log_cigsPerDay +
       BPMeds + prevalentStroke + prevalentHyp + diabetes +
       log_totChol + log_sysBP + diaBP + log_BMI + log_heartRate + log_glucose +
       ", A, ":", B
      ))
  
  model_full <- glm(f_full, data=data, family=binomial)
  
  ### ============================================================
  ### Wald test（summary）
  ### ============================================================
  cat("\n--- Wald test (summary(model_full)) -----------------------\n")
  print(summary(model_full))
  
  ### ============================================================
  ### LRT：Likelihood Ratio Test
  ### ============================================================
  cat("\n--- Likelihood Ratio Test (anova) --------------------------\n")
  print(anova(model_base, model_full, test="Chisq"))
  
  ### ============================================================
  ### Odds Ratio 與 95% CI
  ### ============================================================
  cat("\n--- Odds Ratios --------------------------------------------\n")
  print(exp(coef(model_full)))
  
  cat("\n--- 95% CI for coefficients --------------------------------\n")
  CI <- suppressMessages(confint(model_full))
  print(CI)
  
  cat("\n--- 95% CI for OR ------------------------------------------\n")
  print(exp(CI))
  
  cat("\n============================================================\n\n")
}

#========黃色底線 出現的交互作用pair ==========
analyze_interaction("log_sysBP", "diaBP") #39 收縮壓 × 舒張壓
analyze_interaction("BPMeds", "log_BMI") #31 血壓藥 × BMI

#========藍色底線 出現的交互作用pair ==========
analyze_interaction("diabetes", "log_glucose")
analyze_interaction("prevalentHyp", "log_glucose")
analyze_interaction("prevalentStroke", "log_heartRate")


#我的

# 1) 若曾經 attach(df)，先卸載
if ("df" %in% search()) detach("df", character.only = TRUE)

# 2) 刪掉暫存欄位（不存在就不動）
if ("TenYearCHD_num" %in% names(df)) df$TenYearCHD_num <- NULL
if ("currentSmoker_num" %in% names(df)) df$currentSmoker_num <- NULL

# 3) 確認欄位已不在
c("TenYearCHD_num", "currentSmoker_num") %in% names(df)
summary(df)

finallm1 <- glm(TenYearCHD ~ ., data=df, family=binomial)
summary(finallm1)


# 3. Deviance goodness-of-fit & pseudo R^2
deviance(finallm1); 
df.residual(finallm1)
p_value_gof <- 1 - pchisq(deviance(finallm1), df.residual(finallm1))  # 想看「這個 model 是否夠好」

null_dev <- finallm1$null.deviance
resid_dev <- finallm1$deviance
pseudo_R2 <- 1 - resid_dev / null_dev
pseudo_R2
phi_hat <- deviance(finallm1) / df.residual(finallm1)
phi_hat

int_pairs <- c(
  "log_sysBP:diaBP",
  "BPMeds:log_BMI",
  "diabetes:log_glucose",
  "prevalentHyp:log_glucose",
  "prevalentStroke:log_heartRate"
)

form_rich <- as.formula(
  paste(
    "TenYearCHD ~",
    paste(all_predictors, collapse = " + "),
    "+",
    paste(int_pairs, collapse = " + ")
  )
)

finallm2 <- glm(form_rich, data = df, family = binomial)
summary(finallm2)
anova(finallm1, finallm2, test = "Chisq")


# 4. Deviance goodness-of-fit & pseudo R^2
deviance(finallm2); df.residual(finallm2)
p_value_gof <- 1 - pchisq(deviance(finallm2), df.residual(finallm2))  # 想看「這個 model 是否夠好」

null_dev <- finallm2$null.deviance
resid_dev <- finallm2$deviance
pseudo_R2 <- 1 - resid_dev / null_dev
pseudo_R2
phi_hat <- deviance(finallm2) / df.residual(finallm2)
phi_hat

# Stepwise selection from rich model
finallm3 <- step(
  finallm2,
  direction = "both",  # 或 "backward"
)

summary(finallm3)
AIC(finallm1); AIC(finallm2); AIC(finallm3)

# pseudo R^2 for final model
null_dev_final  <- finallm3$null.deviance
resid_dev_final <- finallm3$deviance
pseudo_R2_final <- 1 - resid_dev_final / null_dev_final
pseudo_R2_final

cooks <- cooks.distance(finallm3)
max(cooks)

# 簡單畫一下
plot(cooks, ylab = "Cook's distance")
abline(h = 0.5, lty = 2)  # 你們之前報告用 0.5 當判準，可以沿用
which(cooks > 0.5)

library(car)
vif(finallm3)
# Deviance residuals
res_dev <- residuals(finallm3, type = "deviance")
res_pear <- residuals(finallm3, type = "pearson")
fitted_prob <- fitted(finallm3)

par(mfrow = c(1, 2))
plot(fitted_prob, res_dev,
     xlab = "Fitted probability",
     ylab = "Deviance residuals")
abline(h = 0, lty = 2)

plot(fitted_prob, res_pear,
     xlab = "Fitted probability",
     ylab = "Pearson residuals")
abline(h = 0, lty = 2)

# 檢查 overdispersion
phi_hat <- deviance(finallm3) / df.residual(finallm3)
phi_hat


cat("\n--- Final Model Coefficients (Log-Odds) ---\n")
print(summary(finallm3)$coefficients)

cat("\n--- Odds Ratios (EXP(beta)) with 95% CI ---\n")
# 計算 OR 與信賴區間
or_table <- exp(cbind(OR = coef(finallm3), confint(finallm3)))
print(or_table)


get_mode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

# 建立一個 "Typical Data" (典型樣本)，將所有變數固定在 中位數(數值) 或 眾數(類別)
# 這是為了在畫圖時控制其他變數不變
typical_data <- df[1, ]
for(col in names(df)) {
  if(is.numeric(df[[col]])) {
    typical_data[[col]] <- median(df[[col]], na.rm = TRUE)
  } else {
    typical_data[[col]] <- get_mode(df[[col]])
  }
}

### ------------------------------------------------------------
### 圖 1：殘差 Q-Q 圖 (Q-Q Plot of Residuals)
### ------------------------------------------------------------
# 目的：檢查殘差分佈是否異常，並偵測 Outliers
# 做法：針對 Deviance Residuals 作圖 (老師簡報 Slide 26, 28)

dev_res <- residuals(finallm2, type = "deviance")
df$SP <- ifelse(df$TenYearCHD=="1", 1, 0)	# survived or died

R.res.1 <- fitted(finallm2)-df$SP
D.res.1 <- residuals(finallm2, type="deviance")	# deviance residuals
P.res.1 <- residuals(finallm2, type="pearson")	# perason residuals

# 輸出殘差表格（可選）
# cbind(df$SP, fitted(finallm2), R.res.1, D.res.1, P.res.1)

# 開啟 PNG 設備，設定為正方形（1200x1200 像素）
png("residual_analysis.png", width = 1200, height = 600)
par(mfrow = c(1, 2))

# 圖 1: Deviance Residuals Q-Q Plot
qqnorm(D.res.1, main = "Q-Q Plot: Deviance Residuals")
qqline(D.res.1, col = "red", lwd = 2)

# 圖 2: Pearson Residuals Q-Q Plot
qqnorm(P.res.1, main = "Q-Q Plot: Pearson Residuals")
qqline(P.res.1, col = "red", lwd = 2)

# 關閉設備
dev.off()

# 恢復預設圖形設定
par(mfrow = c(1, 1))