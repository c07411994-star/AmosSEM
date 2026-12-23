# AmosSEM v1.3.2 — AMOS-Style Structural Equation Modeling for jamovi

**AmosSEM** 是一套專為 **jamovi** 設計、以 **R (`lavaan`)** 為核心的 **AMOS 風格結構方程模型（SEM / CFA）模組**。借鏡 `pathj` 最順手的「拖拉式路徑建構」，並加入 **一鍵控制變項（Control Variables / Covariates）** 與 **無腦一步驟調節效果分析**，同時以純 R + `lavaan` 實作完整信效度、常態／離群值診斷、5 層恆等性、**AMOS 風格路徑圖** 與 APA 7th 摘要草稿，無需安裝 `semPlot` 或 `semTools`。

---

## v1.3.2 最新優化：修復觀察變項同步與精簡 UI/UX 排版

- **v1.3.2 修復與優化**：
  - 修復將變項放入 **`Observed Variables`** 時未同步出現於 **`1. Structural Paths`**／`Moderation`／`Covariances` 的問題（移除 `setCustomVariables` 同步遞迴，並將 `structuralModels` 標題元件改為標準 `Label` 讓 `Outcome: ... ←` 即時更新）。
  - 縮小 **`Latent Variables`** 區塊高度（`largest` → `large`，減半但保留 4+ 因子流暢捲動），放大 **`Observed Variables`**（`small` → `normal`），將區塊編號 `1.`–`9.` 並以雙欄整理選項、預設收合次要進階面板，讓畫面更清爽。
- **v1.3.1 修復**：修正 jamovi 開啟分析時於 `private$.init()` 誤呼叫 `tbl$getColumn("std_ci_lower")` 所致之閃退錯誤（改為先檢查 `names(tbl$columns)` 並於無調節項時預設隱藏調節表格），且 CI 改為安裝真實 `jmvcore` 並執行完整端對端測試。

只要將人口統計或背景變項（如 `Age`、`Edu`、中文類別如 `教育程度`）拖入左側 **`Control Variables (Covariates)`** 欄位，其餘**全部自動完成**：
- **自動控制路徑**：一鍵將控制變項加入所有內生變項（中介與依變項 `All Endogenous`，預設），或切換為僅控制最終依變項（`Final Outcomes Only`）。
- **類別變項自動虛擬編碼（Dummy Coding）**：支援 2–10 類之文字／類別變項（含中文名稱與類別），自動以首類為參照組建立 0/1 虛擬變項，並於報表與圖中顯示易讀標籤（例如 `Edu (Master vs Bachelor)`）。
- **自動與外生潛在因素共變**：預設開啟 `Allow Controls to Covary with Exogenous Latents`（保留 `lavaan` 的 `fixed.x = TRUE` 特性，不強制常態假設；WLSMV 次序模式會自動省略）。
- **乾淨的報表與路徑圖**：
  - 迴歸係數表新增 **`Path Type`** 欄位，依 `Focal → Moderation → Control` 順序排列。
  - **AMOS 路徑圖**預設隱藏控制變項箭頭避免雜亂（頁尾標註 `Controls (hidden): ...`），可隨時勾選 **`Show Control Variable Paths in Diagram`** 一鍵展開。
  - **自動中介追蹤、Hayes IMM 調節中介與 APA 7th 摘要**皆自動將控制變項與核心假設路徑區分開來，摘要會自動補上 *"All structural paths were estimated while controlling for ..."*。

---

## 核心使用者體驗亮點（v1.2.0 – v1.3.2）

1. **借鏡 `pathj` 的零打字拖拉建模（Zero-Typing Drag & Drop）**
   - 定義好 **Latent Variables**（及選填的 **Observed SEM Variables**）後，右側 **Structural Paths (`Outcome ← Predictors`)**、**Moderation (`X → Y by W`)** 與 **Covariances (`Select Pairs`)** 自動帶出所有因素與變項，直接拖拉或點選 `→` 即可，免手動打字。
2. **「無腦一步驟」調節效果分析（One-Step Moderation）**
   - 在 3 欄式表格直接拖入 **`Predictor (X)`**、**`Outcome (Y)`**、**`Moderated by (W)`**，自動完成平均數中心化、雙重平均中心化配對乘積指標（Lin et al., 2010；Marsh et al., 2004）或合成交互項、二元類別 0/1 編碼、**Simple Slopes 條件斜率表**、**Hayes (2015) IMM 調節中介指數** 與純 R 交互作用圖。
3. **修復 4 個以上潛在變項無法往下捲動（macOS）**
   - 將 `factors` 清單高度調整為緊湊且可捲動的 `large`（221px），並透過 `jamovi/js/amossem.events.js` 覆寫 jamovi macOS `.mac-scroll-fix` 捲動鎖定問題，常駐捲軸並於新增因素時自動捲動對焦。

---

## 對標評測：IBM SPSS AMOS vs `jmv::cfa` vs `pathj` / `SEMLj` vs `AmosSEM v1.3.2`

| 功能維度 | IBM SPSS AMOS | jamovi `jmv::cfa` | `pathj` / `SEMLj` | **AmosSEM v1.3.2** |
| :--- | :---: | :---: | :---: | :---: |
| 一鍵控制變項（Covariates） | 手動拉箭頭 | ❌ | 手動逐條設定 | ✅ **拖入一欄自動套用**（含自動虛擬編碼＋圖表一鍵隱藏） |
| 路徑建構操作 | 畫布拖拉 | 表單（僅 CFA） | 拖拉 `Supplier` | ✅ **借鏡 `pathj` 零打字拖拉**（含 4+ 因素捲動修復） |
| 調節變項設定（Moderation） | 手動建交互項 | ❌ | ⚠️ 需懂統計手擺 `X, W, X:W` | ✅ **拖拉 `X, Y, W` 一步自動完成**（含二元調節） |
| 簡單斜率圖 + 調節中介 IMM | ❌ 需外掛/手算 | ❌ | ⚠️ 依賴額外套件或語法 | ✅ **純 R 內建**（Simple Slopes + Hayes IMM + 互動圖） |
| 估計法（MLR / MLM / WLSMV / DWLS） | ⚠️ 缺 WLSMV/MLR | ❌ 固定 ML | ✅ | ✅（7 種估計法 + `treatOrdered` + 自動匹配 SE） |
| 中介效果 + Bootstrap 信賴區間 | ✅（BCa） | ❌ | ✅ | ✅（自動追蹤中介路徑 + **Zhao et al. 2010 自動分類**） |
| 信效度（α / CR / AVE / FL / HTMT） | ❌ 需外掛 | ❌ | ✅（需 `semTools`） | ✅ **純 R 零額外依賴**（自動排除 `Mod_*` 合成項） |
| Mardia 多變量常態 + Mahalanobis `d²` | ✅ 經典強項 | ❌ | ⚠️ 無 Mahalanobis `p1/p2` | ✅ **完整 AMOS 風格**（含 `p1` 與次序統計量 `p2`） |
| 多群組恆等性檢定 | ✅ | ❌ | ✅（4 層） | ✅ **5 層巢狀檢定**（Configural → Strict → **Structural**） |
| AMOS 風格路徑圖 | ✅（需手動排版） | ⚠️ 無係數 | ⚠️ 需 `semPlot` | ✅ **純 R `grid`**（弧線避讓、`e/d`、`R²`、控制項切換） |
| APA 7th 結果摘要草稿 | ❌ | ❌ | ❌ | ✅ **自動產生 HTML 草稿**（含控制變項、中介與調節） |

---

## 安裝方式

### 方式 A（推薦給一般使用者）：直接下載打包好的 `.jmo` 側載（免裝 R！）
1. 前往 [**GitHub Releases 最新版本下載頁**](https://github.com/c07411994-star/AmosSEM/releases/latest)。
2. 打開 jamovi → 右上角 `⋮` → `About` 查看版號，並下載對應的 `.jmo` 檔（**不用解壓縮**）：
   - **macOS Apple Silicon (M1–M4)**：`AmosSEM-macos-arm64-jamovi2.7.jmo`（jamovi 2.7.x）或 `AmosSEM-macos-arm64-jamovi28.jmo`（jamovi 28.x）
   - **Windows 64-bit**：`AmosSEM-win-x64-jamovi2.7.jmo`（jamovi 2.7.x）或 `AmosSEM-win-x64-jamovi28.jmo`（jamovi 28.x）
3. 打開 **jamovi** → 右上角 **`+`（Modules）** → **Manage installed** → **Sideload** → 選擇 `.jmo` 檔即可。

### 方式 B：從 R / RStudio 一行自動下載安裝（適合 macOS / Windows 開發或搶先體驗）
```r
options(timeout = 600)
zip_file <- tempfile(fileext = ".zip")
download.file("https://github.com/c07411994-star/AmosSEM/archive/refs/heads/v1.1-amossem.zip", zip_file)
out_dir <- file.path(tempdir(), "AmosSEM_latest")
unlink(out_dir, recursive = TRUE)
unzip(zip_file, exdir = out_dir)
bm <- list.files(out_dir, pattern = "^build_module\\.R$", recursive = TRUE, full.names = TRUE)[1]
setwd(dirname(bm))
source("build_module.R")
```

---

## 內建範例資料集（`data/amos_demo.csv`）

300 筆模擬組織調查資料（18 欄），可直接測試 **4 個潛在因素、捲動、控制變項、調節、調節中介與離群值**：
- 分組 / 類別調節變項：`Group`（`Branch_A` 150 筆 / `Branch_B` 150 筆）
- 示範控制變項（Covariates）：
  - `Age`（連續變項，23–58 歲）
  - `Edu`（3 類類別變項：`Bachelor` / `Master` / `PhD`）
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

## 快速操作範例（零打字＋一鍵控制變項！）

1. 開啟 `data/amos_demo.csv`。
2. 在 **Latent Variables** 建立 `Support`、`Engagement`、`Performance`、`Autonomy`，拖入對應題項（`s1–s4`、`e1–e4`、`p1–p4`、`w1–w3`）。
3. 展開 **Structural Paths (`→`)**，在 **Outcome: Engagement ←** 拖入 `Support`，在 **Outcome: Performance ←** 拖入 `Engagement` 與 `Support`。
4. 把 `Age` 與 `Edu` 拖進 **`Control Variables (Covariates)`** — 系統立刻自動控制 `Engagement` 與 `Performance`（含 `Edu` 自動虛擬編碼及與 `Support` 的共變關係）。
5. 展開 **Moderation (`X → Y by W`)**，按 **Add Moderation**，在 3 欄表格拖入 `Support` ｜ `Performance` ｜ `Autonomy`。
6. 右側立即輸出：標示 **`Path Type`**（`Focal` / `Moderation` / `Control`）的迴歸表、乾淨的 AMOS 路徑圖（可勾選 **`Show Control Variable Paths in Diagram`** 切換顯示）、Simple Slopes 表與交互作用圖、Hayes IMM 調節中介、信效度與 APA 7th 草稿。

---

## 執行自動化測試

GitHub Actions CI（[`.github/workflows/r-check.yml`](.github/workflows/r-check.yml)）會於每次 push 自動執行 YAML 語法檢查、靜態一致性檢查、`NAMESPACE` 匯出驗證與 **9 項完整 `lavaan` 測試**：

```r
source("tests/test_amossem.R")
```
