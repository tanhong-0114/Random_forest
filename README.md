# 運用隨機森林演算法預測大豆田總昆蟲、害蟲之田間豐度動態
# Predicting Aphid Abundance Dynamics in Soybean Agroecosystems Using Random Forest

## 📌 專案概述 (Project Overview)
本專案為農業部 113 年度科技計畫《生物與非生物因子對大豆田害蟲與益蟲相之影響》之核心資料科學產出。本研究透過實地部署之 Internet of Things (IoT) 環境感測器與微氣候氣象站，收集高頻率之土壤理化性質（土壤水分 Moisture、土壤電導度 EC）及微氣候大數據。並運用 **R 語言隨機森林 (Random Forest) 機器學習演算法**，克服傳統線性模型之侷限，成功量化非生物因子對大豆蚜蟲（Aphid）群落豐度波動之關鍵驅動變數，建立高準確度之害蟲預測模型。

This project is the core data science deliverable of the Ministry of Agriculture's 113-year technology project. By deploying field-based IoT environmental sensors and microclimate stations, we collected high-frequency environmental big data (Soil Moisture, Electrical Conductivity, and microclimate variables). A **Random Forest machine learning algorithm** was implemented in R to overcome the limitations of traditional linear models, successfully quantifying critical abiotic drivers and constructing a high-accuracy predictive model for aphid population abundance.

---

## 🛠️ 核心技術與工具 (Tech Stack & Packages)
- **語言 (Language):** R (v4.x+)
- **機器學習與建模 (Machine Learning & Modeling):** `randomForest`, `caret` (用於超參數調校與交叉驗證)
- **資料處理與清洗 (Data Manipulation):** `dplyr`, `tidyr`, `tidyverse`
- **數據視覺化 (Data Visualization):** `ggplot2`, `ggthemes`

---

## 📈 資料 Pipeline 與模型架構 (Data Pipeline & Model Architecture)
1. **數據預處理 (Data Preprocessing):** - 大豆春作（Spring）之連續型田間觀測數據。
  
2. **模型訓練 (Model Training):**
   - 以隨機森林演算法針對昆蟲豐度（Aphid Abundance）進行迴歸預測（Regression Modeling）。
   - 透過特徵重要性分析（Variable Importance Analysis, IncNodePurity / %IncMSE），拆解微氣候對害蟲爆發的驅動權重。
   - 將連續型的昆蟲豐度資料進行對數轉型（Log Transformation）與類別化處理，定義為模型之應變數（`cat_total_abundance_log`）。
2. **模型訓練與特徵分析 (Model Training & Variable Importance):**
   - 以隨機森林演算法針對目標類別進行分類預測，樹木數量設定為 `ntree = 500`。
   - 啟用變數重要性計算（`importance = TRUE`），透過 `varImpPlot()` 輸出特徵重要性排行，釐清土壤環境因子對群落豐度的驅動權重。
3. **驗證機制與成效評估 (Validation & Evaluation):**
   - 導入隨機森林內建之 **Out-of-Bag (OOB)** 進行無偏的泛化誤差（Generalization Error）估計，防範模型過度擬合。
   - 提取模型之混淆矩陣（Confusion Matrix），並透過 `ggplot2` 與 `viridis` 繪製**混淆矩陣熱圖（Confusion Matrix Heatmap)**，直觀評估預測值（Predicted Categories）與真實觀測值（Observed Categories）之間的分類精準度與錯誤率分佈。



## 📂 檔案結構 (File Structure)
*(建議根據您的 GitHub 內容微調 / Please update based on your exact scripts)*
- `Random_forest.R`: 隨機森林模型訓練、超參數調校與交叉驗證核心代碼。
- `data/`: 田間 IoT 與昆蟲相觀測之原始/清洗後數據（如因保密協定未公開，可註明提供範例格式）。
- `output/`: 模型預測結果圖表與特徵重要性視覺化圖檔。

---

## 👥 作者與專案背景 (Author & Context)
- **開發者 (Developer):** 楊丹宏 (Dan-Hong Yang) | 國立臺灣大學昆蟲學系碩士
- **研究室 (Laboratory):** NTU Insect-Plant Interactions Lab (指導教授：林柏安 助理教授、Dr. Steven Wu)
