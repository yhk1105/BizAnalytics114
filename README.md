# BizAnalytics114

商管統計分析（小組作業整理）。本資料夾包含三次小組報告：兩次 In-class Practical + 一次期末專題。

## Practice_1（In-class Practical 1）

- **在分析什麼**：以鋼鐵廠用電/製程指標資料（如 `Usage_kWh`、電流、功率因數、`NSM` 等）探討 **CO₂ 排放**與**用電量**的變動，並建立可解釋的迴歸模型。
- **主要方法**：
  - **EDA**：散佈圖矩陣、直方圖、相關性檢視。
  - **多元線性迴歸 (Linear Regression)**：以 CO₂ 或用電量作為反應變數建立多個候選模型。
  - **資料轉換**：針對高度偏態/大量 0 的變數做 `log`/`log1p` 等轉換、比較模型殘差分布改善。
  - **共線性處理**：使用 **VIF** 檢查共線性，必要時移除/彙整高度相關自變數。
  - **模型診斷與影響點**：殘差圖、QQ plot、Cook’s distance、stepwise selection 等。

## Practice_2（In-class Practical 2）

- **在分析什麼**：以 GoodBelly 行銷/銷售資料為例，建立新反應變數 **Revenue = UnitsSold × AverageRetailPrice**，分析 **月份、地區、陳列 (Endcap)、展示活動 (Demo)、業務代表 (SalesRep)** 等因素對營收的影響，並探討交互作用（例如 Region×Endcap、Month×SalesRep 等）。
- **主要方法**：
  - **EDA**：連續變數直方圖、散佈圖；類別變數交叉表與盒鬚圖（多以 `log(Revenue)` 進行以改善偏態）。
  - **單因子 ANOVA**：檢定各類別變數對 `log(Revenue)` 的平均差異。
  - **Tukey HSD 事後比較**：找出顯著差異的組別配對。
  - **雙因子/交互作用分析**：以線性模型 `lm()` 檢定交互作用並用 `anova()` 比較。
  - **多元線性模型**：納入主效應與多個交互作用，搭配 **stepwise**（AIC）進行變數挑選，並做殘差/影響點診斷（含 Cook’s distance、VIF）。

## Final_project（期末專題）

- **在分析什麼**：以 Kaggle 心血管/Framingham 資料為例，預測個體未來十年是否罹患冠心病（CHD），並解釋 **年齡、性別、吸菸、血壓、膽固醇、血糖、糖尿病等**風險因子與其交互作用對 CHD 風險的影響。
- **主要方法**：
  - **EDA**：CHD 與非 CHD 群體的分布差異、連續/類別變數探索；針對偏態連續變數做 log 轉換。
  - **二元羅吉斯迴歸 (Logistic Regression / GLM binomial)**：
    - **單變數模型**：Wald test、勝算比 (Odds Ratio) 與信賴區間、LRT（drop-in-deviance）。
    - **多變數基準模型**：作為交互作用分析的 baseline。
    - **交互作用檢定**：加入文獻/探索得到的交互作用項，並用 **nested model test (LRT)** 評估是否顯著提升模型。
  - **模型健全性檢查**：適合度檢定（goodness-of-fit）、overdispersion 檢查、共線性（VIF）、離群/影響點（Cook’s distance）、殘差診斷等。
