# AmosSEM v1.2.0 — AMOS-Style Structural Equation Modeling for jamovi

**AmosSEM** 是一套專為 **jamovi** 設計、以 **R (`lavaan`)** 為核心的 **AMOS 風格結構方程模型（SEM / CFA）模組**。借鏡 `pathj` 最順手的「拖拉式路徑建構」並徹底解決其調節變項門檻高、需要自行建立交互作用項的痛點，同時以純 R + `lavaan` 實作完整信效度、常態／離群值診斷、5 層恆等性、**AMOS 風格路徑圖** 與 APA 7th 摘要草稿，無需安裝 `semPlot` 或 `semTools`。

---

## v1.2.0 三大使用者體驗升級

1. **借鏡 `pathj` 的零打字拖拉建模（Zero-Typing Drag & Drop）**
   - 定義好 **Latent Variables**（及選填的 **Observed SEM Variables**）後，右側的 **Structural Paths (`Outcome ← Predictors`)**、**Moderation (`X → Y by W`)** 與 **Covariances (`Select Pairs`)** 都會自動出現這些因素與變項，直接拖拉或點選 `→` 即可，完全不必手動輸入名稱！
   - 進階使用者仍可在最下方 **Advanced / Custom Syntax & Labeled Paths** 展開自訂參數標籤或 `lavaan` 語法。
2. **「無腦一步驟」調節效果分析（One-Step Moderation）**
   - **不必懂統計、不必手動算 `X × W`、不必手動中心化！**
   - 只要拖入三個欄位：**`Predictor (X)`**、**`Outcome (Y)`**、**`Moderated by (W)`**，系統自動完成：
     - 自動平均數中心化（`modCentering`）與雙重平均中心化乘積指標（Double-Mean-Centering，Lin et al., 2010；Marsh et al., 2004 配對法）或快速合成平均數交互作用。
     - 自動支援 **潛在×潛在**、**潛在×觀測**、**觀測×潛在**、**觀測×觀測**，以及 **二元類別調節變項**（自動 0/1 虛擬編碼並以原始組別名稱報告斜率）。
     - 自動補齊 `X → Y`、`W → Y`、`(X × W) → Y` 三條路徑（絕不重複）。
     - 自動輸出 **Simple Slopes 表格**（`-1 SD / Mean / +1 SD` 或二元兩組，Delta-method SE & CI）、**Hayes (2015) Index of Moderated Mediation (`IMM`)** 與純 R 繪製之 **Simple Slopes 交互作用圖**。
     - 自動從 CR/AVE/Fornell-Larcker/HTMT 與常態／離群值診斷中排除合成交互項，確保報表乾淨正確。
3. **修復 4 個以上潛在變項無法往下捲動（macOS）**
   - 將 `factors` 清單高度加大為 `largest`（437px），並透過 `jamovi/js/amossem.events.js` 注入 CSS 覆寫 jamovi macOS 的 `.mac-scroll-fix { overflow-y: hidden }` 問題，常駐顯示捲軸並在新增因素時自動捲動至新欄位。

---

## 對標評測：IBM SPSS AMOS vs `jmv::cfa` vs `pathj` / `SEMLj` vs `AmosSEM v1.2.0`

| 功能維度 | IBM SPSS AMOS | jamovi `jmv::cfa` | `pathj` / `SEMLj` | **AmosSEM v1.2.0** |
| :--- | :---: | :---: | :---: | :---: |
| 路徑建構操作 | 畫布拖拉 | 表單（僅 CFA） | 拖拉 `Supplier`（極順手） | ✅ **借鏡 `pathj` 零打字拖拉**（含 4+ 因素捲動修復） |
| 調節變項設定（Moderation） | 手動建交互項 | ❌ | ⚠️ 需懂統計自行擺放 `X, W, X:W` | ✅ **拖拉 `X, Y, W` 一步自動完成**（含二元調節） |
| 簡單斜率圖 + 調節中介 IMM | ❌ 需外掛/手算 | ❌ | ⚠️ 依賴額外套件或語法 | ✅ **純 R 內建**（Simple Slopes + Hayes IMM + 互動圖） |
| 估計法（MLR / MLM / WLSMV / DWLS） | ⚠️ 缺 WLSMV/MLR | ❌ 固定 ML | ✅ | ✅（7 種估計法 + `treatOrdered` + 自動匹配 SE） |
| 中介效果 + Bootstrap 信賴區間 | ✅（BCa） | ❌ | ✅ | ✅（自動追蹤中介路徑 + **Zhao et al. 2010 自動分類**） |
| 信效度（α / CR / AVE / FL / HTMT） | ❌ 需外掛 | ❌ | ✅（需 `semTools`） | ✅ **純 R 零額外依賴**（自動排除 `Mod_*` 合成項） |
| Mardia 多變量常態 + Mahalanobis `d²` | ✅ 經典強項 | ❌ | ⚠️ 無 Mahalanobis `p1/p2` | ✅ **完整 AMOS 風格**（含 `p1` 與次序統計量 `p2`） |
| 多群組恆等性檢定 | ✅ | ❌ | ✅（4 層） | ✅ **5 層巢狀檢定**（Configural → Strict → **Structural**） |
| AMOS 風格路徑圖 | ✅（需手動排版） | ⚠️ 無係數 | ⚠️ 需 `semPlot` | ✅ **純 R `grid`**（弧線避讓、`e/d`、`R²`、不顯著虛線） |
| APA 7th 結果摘要草稿 | ❌ | ❌ | ❌ | ✅ **自動產生 HTML 草稿**（含中介與調節） |

---

## 安裝方式

### 方式 A（推薦給一般使用者）：直接下載打包好的 `.jmo` 側載（免裝 R！）
1. 前往 [**GitHub Releases 最新版本下載頁**](https://github.com/c07411994-star/AmosSEM/releases/latest)。
2. 打開 jamovi → 右上角 `⋮` → `About` 查看版號，並下載對應的 `.jmo` 檔（**不用解壓縮**）：
   - **macOS Apple Silicon (M1–M4)**：`AmosSEM-macos-arm64-jamovi2.7.jmo`（jamovi 2.7.x）或 `AmosSEM-macos-arm64-jamovi28.jmo`（jamovi 28.x）
   - **Windows 64-bit**：`AmosSEM-win-x64-jamovi2.7.jmo`（jamovi 2.7.x）或 `AmosSEM-win-x64-jamovi28.jmo`（jamovi 28.x）
3. 打開 **jamovi** → 右上角 **`+`（Modules）** → **Manage installed** → **Sideload** → 選擇 `.jmo` 檔即可。

### 方式 B：從 R / RStudio 本機編譯安裝
```r
# 若是從 GitHub 更新既有資料夾，先在終端機執行 git pull，再於 RStudio：
setwd(dirname(file.choose()))   # 點選 AmosSEM 資料夾內的 build_module.R
source("build_module.R")        # 內建 600 秒逾時保護，自動呼叫 prepare/install
```

---

## 內建範例資料集（`data/amos_demo.csv`）

300 筆模擬組織調查資料（16 欄），可直接測試 **4 個潛在因素、捲動、調節、調節中介與離群值**：
- 分組 / 類別調節變項：`Group`（`Branch_A` 150 筆 / `Branch_B` 150 筆）
- 4 個潛在因素：
  - `Support`（主管支持）：`s1` ~ `s4`
  - `Engagement`（工作投入）：`e1` ~ `e4`
  - `Performance`（工作績效）：`p1` ~ `p4`
  - `Autonomy`（工作自主性，調節變項）：`w1` ~ `w3`
- 內建結構關係：
  - 直接調節：`Autonomy` 正向調節 `Support → Performance`
  - 第一階段調節中介：`Support → Engagement → Performance`（`Support → Engagement` 受 `Autonomy` 調節）
  - 2 筆離群值：第 43 列、第 218 列（可用於測試 Mahalanobis `d²` 偵測）

---

## 快速操作範例（零打字！）

1. 開啟 `data/amos_demo.csv`。
2. 在 **Latent Variables** 建立 `Support`、`Engagement`、`Performance`、`Autonomy`，拖入對應題項（`s1–s4`、`e1–e4`、`p1–p4`、`w1–w3`），可順暢上下捲動。
3. 展開 **Structural Paths (`→`)**，直接在 **Outcome: Engagement ←** 拖入 `Support`，在 **Outcome: Performance ←** 拖入 `Engagement` 與 `Support`。
4. 展開 **Moderation (`X → Y by W`)**，按 **Add Moderation (X → Y by W)**，把 `Support` 拖到 **Predictor (X)**、`Performance` 拖到 **Outcome (Y)**、`Autonomy` 拖到 **Moderated by (W)**。
5. 右側立即自動輸出：
   - AMOS 風格路徑圖（自動顯示 `Support × Autonomy`）
   - `Simple Slopes` 條件斜率表（`-1 SD`、`Mean`、`+1 SD`）與互動顯著性檢定
   - `Simple Slopes Interaction Plot` 交互作用圖
   - `Index of Moderated Mediation (Hayes, 2015)`（當同時存在中介路徑時自動顯示）
   - 信效度表（`α / CR / AVE / Fornell-Larcker / HTMT`，已自動排除合成交互項）與 APA 7th 草稿。

---

## 執行自動化測試

GitHub Actions CI（[`.github/workflows/r-check.yml`](.github/workflows/r-check.yml)）會於每次 push 自動執行靜態一致性檢查、`NAMESPACE` 匯出驗證與 **8 項完整 `lavaan` 測試**：

```r
source("tests/test_amossem.R")
```
