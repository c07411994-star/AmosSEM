# easySEM v1.6.0 — AMOS-Style Structural Equation Modeling for jamovi

**easySEM** 是一套專為 **jamovi** 設計、以 **R (`lavaan`)** 為核心的 **AMOS 風格結構方程模型（SEM / Path Analysis / CFA）模組**。借鏡 `pathj` 最順手的「拖拉式路徑建構＋**全自動多重中介辨識**」，並內建 **自動平行中介殘差共變（`M1 ↔ M2`）**、**無腦一步驟調節分析（One-Step Moderation `X → Y by W`）** 與 **一鍵控制變項（Control Variables / Covariates）**，同時以純 R + `lavaan` 實作完整信效度、常態／離群值診斷、多群組恆等性（含次序資料 `thresholds` / `theta` 參數化）、**多核心 Bootstrap 平行加速與智慧結果快取**、**AMOS 風格路徑圖** 與 APA 7th 摘要草稿，無需安裝 `semPlot` 或 `semTools`。

---

## v1.6.0 改名為 easySEM

- 套件原名 **AmosSEM**，自本版起改名為 **easySEM**；統計功能與 v1.5.1 相同。
- jamovi 會將它視為新模組：請先移除 AmosSEM，再安裝 easySEM。
- 以 AmosSEM 建立的 `.omv` 檔仍保留原有結果，但可能需要在 easySEM 重新設定分析才能重跑；若需重現舊分析，請保留舊版安裝檔。
- R 指令由 `AmosSEM::amossem()` 改為 `easySEM::easysem()`。

> AMOS、SPSS 為 IBM 的產品名稱。easySEM 是獨立開發的開源模組，與 IBM 無關，也未經其授權或背書。

---

## v1.5.1 統計與報告修正

- **外生潛在因素與觀察預測變項的共變**：只要模型同時有兩者作為預測變項，就會自動估計共變，不再限於調節或控制變項模型；自動加入的共變會列在註解。使用者自訂語法（如 `F ~~ 0*Z`）與關閉控制變項共變的設定優先。次序（WLSMV）模式不自動加入，改為顯示警告。
- **恆等性檢定的 ΔCFI / ΔRMSEA**：整張表固定使用同一種指標（robust、scaled 或未校正），不再逐層混用，並於表註標明。
- **二分題項的多群組恆等性**：單一閾值無法分開檢定負荷量、閾值與殘差，改為聯合檢定。
- **APA 摘要草稿**：未標準化係數與其 CI 改為三位小數；`β` 附上自己的 CI；間接效果不顯著時不再報告 `% Mediated`；適配度用語同時檢查 TLI 與 SRMR，低自由度時提醒 RMSEA／TLI 不穩定。

> 若先前版本的模型含「潛在因素＋觀察變項」同為預測變項、且沒有調節或控制變項，請重跑，結果可能改變。

---

## v1.5.0 全面統計與穩定性體檢修正（13 項核心改進）

- **4 項關鍵統計設定錯誤修正**：
  1. **潛在 X × 觀察 W 調節自動補齊共變**：外生潛在因素（含交互作用潛在項）自動與外生觀察調節項建立共變（保留 `fixed.x = TRUE`），避免誤將兩者相關設為 0 而扭曲 CFI 與路徑係數。
  2. **次序資料（Ordinal / WLSMV）恆等性檢定修正**：改採 `parameterization = "theta"` 並於 Scalar 階層正確限制 `thresholds + intercepts`，同時加上嚴格嵌套防護（`Δdf ≤ 0` 絕不誤判為 `Supported`）。
  3. **遺漏值分析樣本中心化**：先鎖定實際分析樣本（listwise `complete.cases`），再計算中心化平均數與標準差；並於簡單斜率中直接使用 `lavInspect(fit, "case.idx")` / `sampstat` 驗證實際平均。
  4. **多群組簡單斜率各組真實平均**：不再將總平均標示為各組 `"Mean"`，改為分別於每一組自己的分析樣本平均數與 ±1 SD（`Group Low / Group Mean / Group High`）進行探測。
- **6 項報告與推論方式強化**：
  5. **雙階段調節中介（Hayes PROCESS Model 58）**：同一調節變項 `W` 同時調節 `X → M` 與 `M → Y` 時，改報低／中／高 `W`（或二元 0/1）之**條件間接效果與高低差異檢定**，取代不適用的線性 IMM。
  6. **簡單斜率與 IMM 直接套用 Bootstrap 抽樣**：勾選 Bootstrap 時直接從 `lavInspect(fit, "boot")` 計算百分位／BC／常態信賴區間與 SE，免重跑模型；互動圖頁腳同步標示 Bootstrap／Delta-method。
  7. **標準化 CI 版本透明化**：於 `lavaan >= 0.7` 主動傳入 `boot_ci_type` 確保 `Std. CI` 與未標準化方法一致，於 `lavaan < 0.7` 明確標註使用常態近似，並於摘要與表註顯示 `lavaan` 版本。
  8. **交互作用標準化係數加註**：`regressionsTable` 註記 `std.all` 使用 `SD(X×W)/SD(Y)`，並同步計算列出教科書版乘積標準差公式 `β_std = B × SD(X) × SD(W) / SD(Y)`。
  9. **`BCa` 正名為 `BC`**：`lavaan` 之 `bca.simple` 不含加速校正，介面顯示已更正為 **`Bias-Corrected (BC)`**（保留內部名稱 `bca.simple` 相容舊檔）。
  10. **關閉置中（`W = 0`）提示**：於 `indirectTable` 與 `regressionsTable` 明確加註受調節路徑的條件主效果與間接效果係數是在 `W = 0`（原始尺度）或 `Mean(W)`（已置中）下估計。
- **3 項穩定性與測試嚴謹度提升**：
  11. **變項名稱含空格／連字號／符號自動別名**：例如 `"BO total"`、`"TI-6"`、`"PE (score)"` 內部自動轉為安全代號傳給 `lavaan`，所有表格、圖表、APA 摘要與註記自動還原顯示原名（純中文變項名維持原生支援）。
  12. **強化測試套件防假通過**：Test 3／10d／11f 全面驗證收斂狀態、有限配適度與 `df` 嚴格遞增，並新增 **Test 14（14a–14j）** 涵蓋全部 13 項修正。
  13. **修正 `lavaan 0.6-17` `do.call()` 相容性**：全數改用 `do.call("sem", args, envir = asNamespace("lavaan"))`（`amos_call_lavaan_sem()`），避免舊版 `match.call()` 序列化錯誤。

---

## v1.4.3 自動多重中介＋防出血卡片與輸入框加寬 ＋ v1.4.2 多核心加速

- **v1.4.3 `pathj` 式全自動多重中介辨識與介面再修正**：
  - **1. Structural Paths & Auto-Mediation（主流程）**：只要像 `pathj` 一樣拖好每條結構路徑，系統即自動偵測**所有單一、平行多重與序列（混合）中介效果**、計算 Specific/Total Indirect、`% Mediated` 與 Zhao et al. (2010) 分類。
  - **新增 `Auto-Covary Parallel Mediators`（預設開啟）**：同一對 `(X, Y)` 下若有 2 個以上平行中介變項且彼此間無直接／遞移有向路徑，會自動補上 `M_i ~~ M_j` 殘差共變（序列鏈不會誤加）；同時把 `Use Bootstrap CIs (Multi-Core)` 直接放在 Section `1.`，Section `2.` 升為 **One-Step Moderation**，Section `3.` 保留為選用的 **Quick Mediation Shortcut**。
  - **徹底修正 `X/Y/W` 與 `X/M/Y` 拖拉框水平出血**：將 3 欄橫向表格改為單欄垂直卡片排版（`LayoutBox` + `valueKey`），縮短全部 `TargetLayoutBox` 標題並補上防溢出 CSS。
  - **加寬數字與字串輸入框**：`Bootstrap Samples` 與 `Random Seed` 由 `25px`（`small`）加寬至 `100px`（`large`），`5000`／`10000`／`1234` 皆可一次完整顯示；其餘門檻／核心數／組別欄位亦加寬至 `50px`（`normal`）。
- **v1.4.2 多核心 Bootstrap 平行加速與智慧結果快取（Performance Boost）**：
  - **預設開啟多核心平行加速（`Parallel Multi-Core Speedup`）**：突破 CRAN `lavaan` 預設僅使用 2 核心的限制，Auto 模式（`CPU Cores = 0`）自動依系統偵測核心數啟用「總核心數 − 1」（macOS/Linux 使用 `multicore`、Windows 使用 `snow`；自動安全限幅避免超過 `lavaan` 上限）。
  - **完全可重現（`iseed`）與自動單核心降級**：平行模式下自動透過 `lavaan` 的 `iseed` 確保每次重跑信賴區間一致（`bootSeed = 0` 則保持隨機且跳過快取）；若環境不支援平行運算，會自動無痛降級為單核心執行並顯示提示。
  - **智慧記憶體模型快取（Smart Fit Cache）**：以精確模型／資料／設定複合鍵快取最近 2 筆估計結果；跑完 Bootstrap 後切換路徑圖樣式、`CI Type`（`perc`/`bca.simple`/`norm`）、`CI %` 或勾選常態／離群值／殘差診斷皆**瞬間秒開免重算**，且 `modelInfo` 會直接顯示核心數、耗時或 `cached` 標記。
- **v1.4.1 版面防出血優化（Zero-Overflow UI）**：
  - 將 **`2. One-Step Mediation`**、**`3. One-Step Moderation`**、**`6. Estimation & Bootstrap`** 與 **`8. AMOS Path Diagram`** 中含下拉選單的過寬雙欄改為單欄垂直堆疊，並精簡全部選項、勾選框與下拉選單文字及數字框寬度，讓所有區塊都完整留在 jamovi 預設左側面板可視寬度內，不再水平裁切出血。
- **全新「2. One-Step Mediation (`X → M → Y`)」無腦一步驟中介面板**：
  - 在 3 欄式表格直接拖入 **`Predictor (X)`**、**`Mediator(s) (M)`**、**`Outcome (Y)`**，支援 **單一中介**、**平行多重中介**（同一列拖入多個 `M`，系統自動依 Preacher & Hayes, 2008 / PROCESS Model 4 補上中介殘差共變 `M1 ~~ M2`，並計算 Specific Indirect、Total Indirect、`% Mediated` 與 Zhao et al., 2010 分類）以及 **序列中介**（多列串接自動去重追蹤）。
  - 內建 **`Include Direct Path (X → Y)`**（預設勾選；關閉時正確標示 `Direct Omitted` 不誤判為完全中介）、**`Use Bootstrap CI for Mediation`** 一鍵切換 Bootstrap 信賴區間，以及預設開啟的 **`Compute Indirect, Direct & Total Effects`**（無中介鏈時自動隱藏表格且不額外標註 `b_1*` 標籤）。
  - 與 **`3. One-Step Moderation`** 及 **`Control Variables`** 無縫整合：同時設定中介與第一／二階段調節時，自動計算 **Hayes (2015) IMM 調節中介指數**，且自動排除純調節變項 `W` 與控制變項誤入中介路徑。
- **徹底修復 `jus: '3.0'` 下 `Structural Paths` / `Mediation` / `Moderation` / `Covariances` 空白不同步**：
  - 修正 jamovi `jus: '3.0'` 執行環境中 `utils` 為詞法全域變數（非 `this`/`context` 方法）所造成的供應器不同步與 `covSupplier` 錯誤，補上單一潛在因素重新命名自動追蹤、新變項不竊取既有預測項與完整過期變項清理。
- **AMOS 路徑圖與統計引擎全面強化**：
  - **經典中介三角形排版與避讓弧線**：`X → M → Y`（含直接路徑 `X → Y`）自動將單一中介節點 `M` 上提形成經典 AMOS／Hayes 三角形，跨層箭頭不再穿透 `M`；多重中介跨層直連自動改繪柔順曲線箭頭。
  - **修復觀察中介變項誤差圓重疊**：所有結構節點（潛在與觀察）之 `e`/`d` 殘差圓統一置於上方（由上而下模式則置於左側），`R²` 標章置於右下方，且依最大層節點數動態縮放高度。
  - **徹底解決中文／CJK 變項名稱碰撞**：交互項與自動定義參數全面改用精確複合鍵與無碰撞 ASCII 命名並搭配顯示對照表，同時修正飽和模型（`df = 0`）APA 敘述、觀察路徑多群組恆等性序列與 `doNotRun` 預覽一致性。

---

## 一鍵控制變項（Control Variables / Covariates）

只要將人口統計或背景變項（如 `Age`、`Edu`、中文類別如 `教育程度`）拖入左側 **`Control Variables (Covariates)`** 欄位，其餘**全部自動完成**：
- **自動控制路徑**：一鍵將控制變項加入所有內生變項（中介與依變項 `All Endogenous`，預設），或切換為僅控制最終依變項（`Final Outcomes Only`）。
- **類別變項自動虛擬編碼（Dummy Coding）**：支援 2–10 類之文字／類別變項（含中文名稱與類別），自動以首類為參照組建立 0/1 虛擬變項，並於報表、殘差表、MI 表與路徑圖中顯示易讀標籤（例如 `Edu (Master vs Bachelor)`）。
- **自動與外生潛在因素共變**：預設開啟 `Allow Controls to Covary with Exogenous Latents`（保留 `lavaan` 的 `fixed.x = TRUE` 特性，不強制常態假設；WLSMV 次序模式會自動省略），且若控制變項與焦點預測／中介／調節變項重複會自動防護跳過並提示。
- **乾淨的報表與路徑圖**：
  - 迴歸係數表提供 **`Path Type`** 欄位，依 `Focal → Moderation → Control` 順序排列。
  - **AMOS 路徑圖**預設隱藏控制變項箭頭避免雜亂（頁尾標註 `Controls (hidden): ...`），可隨時勾選 **`Show Control Variable Paths in Diagram`** 一鍵展開。
  - **自動中介追蹤、Hayes IMM 調節中介與 APA 7th 摘要**皆自動將控制變項與核心假設路徑區分開來，摘要會自動補上 *"All structural paths were estimated while controlling for ..."*。

---

## 核心使用者體驗亮點（v1.2.0 – v1.4.3）

1. **借鏡 `pathj` 的零打字拖拉建模＋自動多重中介（Zero-Typing Drag & Drop）**
   - 定義好 **Latent Variables**（及選填的 **Observed Variables**）後，右側 **1. Structural Paths & Auto-Mediation (`X → Y`)**、**2. One-Step Moderation (`X → Y by W`)**、**3. Quick Mediation Shortcut (Optional)** 與 **4. Covariances (`Select 2 items →`)** 自動帶出所有因素與變項，直接拖拉即可，免手動打字。
2. **「無腦一步驟」調節與選用中介捷徑**
   - **調節**：單欄垂直卡片拖入 `X`、`Y`、`W`，自動完成平均數中心化、雙重平均中心化配對乘積指標（Lin et al., 2010；Marsh et al., 2004）或合成交互項、二元類別 0/1 編碼、**Simple Slopes 條件斜率表**、**Hayes (2015) IMM 調節中介指數** 與純 R 交互作用圖。
   - **中介**：可在 Section `1.` 拖好路徑後直接全自動偵測所有單一／平行／序列中介（含 `M1 ~~ M2` 殘差共變與 1-click Bootstrap），亦可使用 Section `3.` 捷徑快速填寫 `X`、`M(多)`、`Y`。
3. **修復 4 個以上潛在變項無法往下捲動（macOS）**
   - 保留緊湊且可捲動的清單高度，並透過 `jamovi/js/easysem.events.js` 覆寫 jamovi macOS `.mac-scroll-fix` 捲動鎖定問題，常駐捲軸並於新增項目時自動捲動對焦。

---

## 與其他工具的比較

以下依各模組公開原始碼整理（2026 年 12 月）；各工具持續更新，請以其最新版本為準。

| 功能 | IBM SPSS AMOS | `pathj` | `SEMLj` | `jAMM` / `medmod` | **easySEM** |
| :--- | :--- | :--- | :--- | :--- | :--- |
| 潛在變項 SEM | ✅ | ❌（觀察變項路徑分析） | ✅ | ❌（觀察變項） | ✅ |
| 間接效果 | ✅ | ✅ 自動 | ✅ 自動 | ✅ 自動 | ✅ 自動，附 Zhao et al. 分類 |
| 調節中介 | 自訂估計式 | 可加交互項，無 IMM | 可用語法 | ✅ `jAMM` 條件中介與簡單效果（`medmod` 無） | ✅ `X, Y, W` 設定，附 IMM 與條件間接效果 |
| 潛在交互作用（自動建立配對乘積指標） | 手動建立 | ❌ | 未見專用設定 | ❌ | ✅ |
| 控制變項專用欄位 | 手動拉箭頭 | 逐條設定 | 逐條設定 | 作為共變量 | ✅ |
| Mahalanobis `d²`（含 `p1` / `p2`） | ✅ | ❌ | ❌ | ❌ | ✅ |
| APA 結果草稿 | ❌ | ❌ | ❌ | ❌ | ✅（仍需人工核對） |
| 多層次／叢集、ESEM、形成性指標 | 有限或無 | ❌ | ✅ | ❌ | ❌ |

**何時改用其他模組**：需要多層次或叢集資料、ESEM、形成性指標時用 `SEMLj`；只有觀察變項時，單純的中介或調節用 `medmod`、調節中介用 `jAMM` 已足夠。

---

## 安裝方式

### 方式 A（推薦給一般使用者）：直接下載打包好的 `.jmo` 側載（免裝 R！）
1. 前往 [**GitHub Releases 最新版本下載頁**](https://github.com/c07411994-star/AmosSEM/releases/latest)。
2. 打開 jamovi → 右上角 `⋮` → `About` 查看版號，並下載對應的 `.jmo` 檔（**不用解壓縮**）：
   - **macOS Apple Silicon (M1–M4)**：`easySEM-macos-arm64-jamovi2.7.jmo`（jamovi 2.7.x）或 `easySEM-macos-arm64-jamovi28.jmo`（jamovi 28.x）
   - **Windows 64-bit**：`easySEM-win-x64-jamovi2.7.jmo`（jamovi 2.7.x）或 `easySEM-win-x64-jamovi28.jmo`（jamovi 28.x）
3. 打開 **jamovi** → 右上角 **`+`（Modules）** → **Manage installed** → **Sideload** → 選擇 `.jmo` 檔即可。

### 方式 B：從 R / RStudio 一行自動下載安裝（適合 macOS / Windows 開發或搶先體驗）
```r
options(timeout = 600)
zip_file <- tempfile(fileext = ".zip")
download.file("https://github.com/c07411994-star/AmosSEM/archive/refs/heads/v1.1-amossem.zip", zip_file)
out_dir <- file.path(tempdir(), "easySEM_latest")
unlink(out_dir, recursive = TRUE)
unzip(zip_file, exdir = out_dir)
bm <- list.files(out_dir, pattern = "^build_module\\.R$", recursive = TRUE, full.names = TRUE)[1]
setwd(dirname(bm))
source("build_module.R")
```

---

## 內建範例資料集（`data/amos_demo.csv`）

300 筆模擬組織調查資料（18 欄），可直接測試 **4 個潛在因素、一步驟中介、控制變項、調節、調節中介與離群值**：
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
  - 中介效果：`Support → Engagement → Performance`
  - 直接調節：`Autonomy` 正向調節 `Support → Performance`
  - 第一階段調節中介：`Support → Engagement → Performance`（`Support → Engagement` 受 `Autonomy` 調節）
  - 2 筆離群值：第 43 列、第 218 列（可用於測試 Mahalanobis `d²` 偵測）

---

## 快速操作範例（零打字＋一步驟中介／調節＋一鍵控制變項！）

1. 開啟 `data/amos_demo.csv`。
2. 在 **Latent Variables** 建立 `Support`、`Engagement`、`Performance`、`Autonomy`，拖入對應題項（`s1–s4`、`e1–e4`、`p1–p4`、`w1–w3`）；若做純觀察變項路徑分析，則直接將欄位拖進 **Observed Variables**。
3. 展開 **2. One-Step Mediation (`X → M → Y`)**，按 **`+ Add Mediation`**，在 3 欄表格拖入 `Support` ｜ `Engagement` ｜ `Performance`（可勾選 **`Use Bootstrap CI for Mediation`**）。
4. 把 `Age` 與 `Edu` 拖進 **`Control Variables (Covariates)`** — 系統立刻自動控制 `Engagement` 與 `Performance`（含 `Edu` 自動虛擬編碼及與 `Support` 的共變關係）。
5. 展開 **3. One-Step Moderation (`X → Y by W`)**，按 **`+ Add Moderation`**，在 3 欄表格拖入 `Support` ｜ `Engagement` ｜ `Autonomy`。
6. 右側立即輸出：中介效果表（Specific / Total Indirect、`% Mediated`、Zhao et al. 2010 分類）、標示 **`Path Type`**（`Focal` / `Moderation` / `Control`）的迴歸表、經典三角形排版的 AMOS 路徑圖、Simple Slopes 表與交互作用圖、Hayes IMM 調節中介、信效度與 APA 7th 草稿。

---

## 執行自動化測試

GitHub Actions CI（[`.github/workflows/r-check.yml`](.github/workflows/r-check.yml)）會於每次 push 自動執行 YAML 語法檢查、靜態一致性檢查、Node.js 前端 `jus: '3.0'` 事件測試、`NAMESPACE` 匯出驗證與完整 `lavaan` + `jmvcore` 整合測試：

```r
source("tests/test_easysem.R")
```

---

## 作者

林敬馥（Jing-Fu Lin）
