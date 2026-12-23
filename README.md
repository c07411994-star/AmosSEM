# AmosSEM v1.1.0 — AMOS-Style Structural Equation Modeling for jamovi

**AmosSEM** 是一套專為 **jamovi** 設計、以 **R (`lavaan`)** 為核心的 **AMOS 風格結構方程模型（SEM / CFA）模組**。無需安裝 `semPlot` 或 `semTools` 等龐大繪圖與工具套件，完全以純 R + `lavaan` 實作，可在 jamovi 原生介面內透過表單建構潛在變項、結構路徑、中介效果與多群組恆等性模型，並即時輸出 **AMOS 風格路徑圖**、信效度檢定、常態／離群值診斷與 APA 7th 摘要草稿。

---

## 對標評測：IBM SPSS AMOS vs `jmv::cfa` vs `SEMLj` vs `AmosSEM v1.1.0`

| 功能維度 | IBM SPSS AMOS | jamovi 內建 `jmv::cfa` | jamovi `SEMLj` | **AmosSEM v1.1.0** |
| :--- | :---: | :---: | :---: | :---: |
| 視覺化拖拉畫布建模 | ✅ 原生畫布 | ❌ 表單 | ❌ 表單（可寫語法） | ⚠️ jamovi 表單限制（含 `doNotRun` 暫停編輯防卡頓） |
| 潛在變項 + 結構迴歸路徑（Full SEM） | ✅ | ❌ 僅 CFA | ✅（含二階因素） | ✅（支援一般 SEM 與二階 CFA 階層排版） |
| 估計法（MLR / MLM / WLSMV / DWLS 等） | ⚠️ 缺 WLSMV/MLR | ❌ 固定 ML | ✅ | ✅（7 種估計法 + `treatOrdered` 序數模式 + 自動匹配 SE） |
| 中介效果 + Bootstrap 信賴區間 | ✅（BCa 經典） | ❌ | ✅ | ✅（自動追蹤中介路徑、標準化 CI、隨機種子、**Zhao et al. 2010 自動分類 + % Mediated**） |
| 信度與聚斂／區別效度（α / CR / AVE / FL / HTMT） | ❌ 需外掛/手算 | ❌ 需切到 Reliability | ✅ 依賴 `semTools` | ✅ **純 R 內建零額外依賴**（含誤差相關修正版 CR ω） |
| 單變量偏態／峰度 + Mardia 多變量常態 | ✅ 經典強項 | ❌ | ✅ Mardia | ✅ **完整 AMOS 風格**（含 `c.r.` 與嚴重偏態警示） |
| 馬氏距離離群值（Mahalanobis d²） | ✅（含 `p1` / `p2`） | ❌ | ❌ | ✅（完整復刻 AMOS `p1` 與次序統計量 `p2`） |
| 局部適配殘差診斷（Std. Residuals） | ⚠️ 矩陣不易讀 | ✅ 相關殘差 | ✅ | ✅（自動篩選 `|r|` 或 `|z| ≥ 2.58` 問題題對並排序） |
| 多群組測量與結構恆等性 | ✅ | ❌ | ✅（4 層） | ✅ **5 層巢狀檢定**（Configural → Metric → Scalar → Strict → **Structural** + Chen 2007 判讀） |
| AMOS 風格路徑圖 | ✅（需手動排版） | ⚠️ 無係數標籤 | ⚠️ 依賴 `semPlot` | ✅ **純 R `grid` 繪製**（自動避讓弧線、`e/d` 誤差圓、`R²`、不顯著虛線、三種主題、LR/TB 排版） |
| APA 7th 結果摘要草稿 | ❌ | ❌ | ❌ | ✅ **自動產生可複製 HTML 草稿** |
| 內建教學範例資料集 | ✅ | ❌ | ✅ | ✅ `data/amos_demo.csv`（300 筆含中介、多群組與離群值） |
| 套件相依重量 | 商業付費軟體 | 內建 | 需 `semPlot` + `semTools` | **極輕量**：僅 `jmvcore`, `R6`, `lavaan`, `grid` |

> **v1.1.0 體檢關鍵修正**：
> 1. 修正 `jamovi/amossem.u.yaml` 嚴格對標官方 `jamovi/jmv` 與 `semlj/semlj` 規範（補齊 `ListBox` 的 `valueKey`、`addButton`、`templateName: linreg-block-template`、`TargetLayoutBox` 包覆與 `jamovi/js/amossem.events.js` 自動命名事件）。
> 2. 修正 `seType` 預設為 `default`（`Automatic`），避免強行覆蓋 `MLR`/`MLM`/`WLSMV`/`DWLS` 原生穩健標準誤。
> 3. 補齊 `doNotRun` 編輯暫停閥、指標欄位安全型別轉換（不誤轉 `groupVar`）、`private$.checkpoint()` 中斷保護、`bootSeed` 可重現隨機種子。
> 4. 修正路徑圖二階因素識別、純 CFA 水平置中、共變異數雙向弧線依距離自動外彎（避免穿過中間因素）、`e`/`d` 與 `R²` 防重疊、迴歸標籤錯位與不顯著路徑虛線顯示（保留固定標記負荷量為實線）。

---

## 安裝方式（編譯並匯入 jamovi）

### 事前準備
1. 桌面版 **jamovi**（`2.3.0` 以上版本）。
2. **R**（建議 `4.1` 以上，可搭配 RStudio）。

### 一鍵編譯與安裝
下載或 clone 本專案後，在 R / RStudio 中切換工作目錄至 `AmosSEM`，執行：

```r
source("build_module.R")
```

腳本會自動完成：
1. 安裝 `jmvtools` 與 `lavaan`（若尚未安裝）。
2. 執行 `jmvtools::prepare()` 由 `jamovi/*.yaml` 與 `jamovi/js/amossem.events.js` 編譯介面檔。
3. 執行 `jmvtools::install()` 打包 `.jmo` 並直接安裝進 jamovi。

完成後重開 jamovi，上方功能列即會出現 **AmosSEM → AMOS-Style SEM**，且可從資料夾 `data/amos_demo.csv` 開啟內建範例資料。

---

## 內建範例資料集（`data/amos_demo.csv`）

為方便立即體驗所有報表與診斷功能，內建 300 筆模擬組織調查資料：
- 分組變項：`Group`（`Branch_A` 150 筆 / `Branch_B` 150 筆）
- 潛在因素：
  - `Support`（主管支持）：`s1` ~ `s4`
  - `Engagement`（工作投入）：`e1` ~ `e4`
  - `Performance`（工作績效）：`p1` ~ `p4`
- 結構關係：`Support → Engagement → Performance`（含直接路徑 `Support → Performance`）
- 內建微幅偏態與 2 筆刻意注入的離群值（第 43 列、第 218 列），可直接測試 **Mardia 多變量常態** 與 **Mahalanobis d² 離群值** 偵測。

---

## 快速操作範例

### 範例 1：中介模型 + Bootstrap + Zhao et al. (2010) 自動分類
1. 開啟 `data/amos_demo.csv`。
2. 建議先勾選 **Pause auto-run while editing model**，在 **Latent Variables** 建立 `Support`、`Engagement`、`Performance` 並拖入對應題項（`s1–s4`、`e1–e4`、`p1–p4`）。
3. 在 **Structural Paths (`→`)** 加入：
   - `Support → Engagement`（Label: `a`）
   - `Engagement → Performance`（Label: `b`）
   - `Support → Performance`（Label: `c`）
4. 展開 **Mediation & Indirect Effects**，勾選 **Compute Direct, Indirect & Total Effects**。
5. 展開 **Estimation & Bootstrap**，將 **Standard Errors** 改為 **Bootstrap**（預設隨機種子 `1234`）。
6. 取消勾選暫停鍵，即可一次取得路徑圖、適配度、**α/CR/AVE/Fornell-Larcker/HTMT**、中介分類、標準化 CI 與 **APA 7th 草稿摘要**。

### 範例 2：5 層多群組測量與結構恆等性
1. 將 `Group` 拖入 **Grouping Variable**。
2. 展開 **Multi-Group & Measurement Invariance**，勾選 **Measurement Invariance Comparison**。
3. 報表將依序估計 `Configural → Metric → Scalar → Strict → Structural (Equal Regressions)`，並以 Chen (2007) 標準標示是否通過。

### 範例 3：資料常態與局部適配體檢
1. 展開 **Output, Psychometrics & Diagnostics**。
2. 勾選 **Normality & Mardia Multivariate Test**、**Mahalanobis d² Multivariate Outliers**、**Standardized Residual Correlations** 與 **Modification Indices (MI)**。

---

## 執行自動化測試與 CI

本專案已設定 GitHub Actions CI（[`.github/workflows/r-check.yml`](.github/workflows/r-check.yml)），每次 push 自動執行靜態檢查、R 語法解析、6 項完整 `lavaan` 測試並產出 4 張 AMOS 路徑圖 PNG 供檢視下載。本機亦可直接執行：

```r
source("tests/test_amossem.R")
```

---

## 專案檔案結構

```text
AmosSEM/
├── .github/workflows/
│   └── r-check.yml         # GitHub Actions CI（靜態檢查 + lavaan 測試 + 路徑圖 artifacts）
├── .gitignore
├── DESCRIPTION             # R 套件中繼與相依設定 (v1.1.0)
├── NAMESPACE               # 匯出與匯入宣告
├── build_module.R          # 一鍵編譯並安裝進 jamovi 的腳本
├── README.md               # 對標評測、安裝與使用指南
├── data/
│   └── amos_demo.csv       # 內建 300 筆中介／多群組／離群值範例資料
├── jamovi/
│   ├── 0000.yaml           # jamovi 模組註冊與範例資料登錄
│   ├── amossem.a.yaml      # 所有分析選項定義
│   ├── amossem.u.yaml      # 符合官方規範之 jamovi 原生表單 UI 佈局
│   ├── amossem.r.yaml      # 報表表格、APA 摘要與路徑圖結果定義
│   └── js/
│       └── amossem.events.js # 潛在因素自動命名與焦點事件
├── R/
│   ├── amossem.h.R         # jmvcore 選項與結果 R6 標頭檔
│   ├── amossem.b.R         # 主分析引擎（pause gate、自動 SE、報表與警告）
│   ├── model_builder.R     # GUI 轉 lavaan 語法 + 中介追蹤 + 二階因素識別
│   ├── invariance.R        # 4/5 層多群組測量與結構恆等性比較引擎
│   ├── psychometrics.R     # 純 R α/CR/AVE/HTMT、Mardia、Mahalanobis、殘差、APA 摘要
│   └── amos_diagram.R      # 純 R grid 繪製之 AMOS 風格路徑圖引擎
└── tests/
    └── test_amossem.R      # 6 項自動化 R / lavaan 測試套件
```
