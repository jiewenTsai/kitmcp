# kitmcp

`kitmcp` 是為 **KIT（台灣幼兒發展調查資料庫）工作坊**設計的本機隱私保護 MCP（Model Context Protocol）伺服器，將 `kitverse`（`kits`、`kitJoin` 等）分析流程封裝為受護欄保護的 7 個本機工具，讓 AI 助手（Claude Desktop、Antigravity、Claude Code、Gemini CLI、Codex、Cursor）**在不讀取個案原始資料列、不把受限資料上傳雲端**的前提下，協助完成資料檢視、併檔、PCM/WLE 計分、SEM 語法生成與彙總繪圖。

## 7 個 MCP 工具

- `kit_search_codebook`：搜尋內建結構化 KIT 題庫（支援中／英文關鍵字、構念邊界與反向題／計分陷阱提示）。
- `kit_inspect_dir`：安全檢視本機 `.sav` / `.csv` 資料夾中繼資料（僅回傳檔名、變數名與筆數摘要，不回傳任何個案 ID 或資料列）。
- `kit_convert_file`：轉換 `.sav` / `.csv`，自動處理 KIT 遺漏值編碼與範圍稽核，回傳不透明 `artifact_id`。
- `kit_join_prepare`：多波次縱貫資料併檔／堆疊（預設全樣本 `full` join 並阻擋重複 ID）。
- `kit_score_wle`：透過 `kits` 引擎執行純 Rasch PCM / WLE 計分（內建單維構念汙染阻擋、BFS 連通性檢查與診斷旗標）。
- `kit_sem_syntax`：產生帶 SI 信度校正的 `lavaan` 語法（支援 `lgm`、`lbm`、`riclpm`）。
- `kit_plot`：從 `score_artifact_id` 繪製僅含彙總統計量的 PNG 圖表（`trajectory`、`ability_dist`、`item_fit`）。

---

## 安裝步驟（Windows / macOS / Ubuntu）

### 1. 前置需求

- **R >= 4.1.0**
  - Windows：建議安裝 R 與 [Rtools](https://cran.r-project.org/bin/windows/Rtools/)；請盡量將 R 與資料夾放在**純英文、無空白**的路徑（例如 `C:/kit_workshop/`），避開 OneDrive 同步資料夾或含中文／空白的使用者目錄造成套件編譯或路徑解析問題。
  - macOS：建議安裝 R（`brew install --cask r` 或 CRAN 官方安裝檔）；若需編譯套件，請先執行 `xcode-select --install`。
  - Ubuntu / Debian：建議透過 CRAN apt repository 安裝新版 R，並預先安裝系統相依函式庫：
    ```bash
    sudo apt-get update
    sudo apt-get install -y r-base r-base-dev libcurl4-openssl-dev libssl-dev libxml2-dev
    ```

### 2. 安裝相依套件與 `kitmcp`

在 R 或 RStudio 中執行：

```r
# 基礎相依套件
install.packages(c("jsonlite", "callr", "haven", "lavaan", "ggplot2", "remotes"))

# 可選（建議安裝，可啟用 Posit mcptools/ellmer 後端；未安裝亦會自動 fallback 到內建 stdio 引擎）
install.packages(c("ellmer", "mcptools"))

# 安裝 kitverse 核心計算套件與 kitmcp
remotes::install_github("jiewenTsai/kits")
remotes::install_github("jiewenTsai/kitmcp")
```

### 3. 環境診斷

安裝完成後，在 R 中執行以下指令確認 `Rscript` 路徑與相依套件是否就緒：

```r
kitmcp::kit_mcp_doctor()
```

---

## 設定 AI 客戶端（自動產生本機路徑）

`kitmcp` 內建跨平台設定檔路徑偵測與設定產生器，支援 `"antigravity"`、`"claude_desktop"`、`"claude_code"`、`"gemini_cli"`、`"codex"`、`"cursor"`。

在 R 中執行（以 Claude Desktop 為例）：

```r
# 1. 查看設定檔應該放在這台電腦的哪個路徑
kitmcp::kit_mcp_config_path("claude_desktop")

# 2. 印出對應這台電腦 Rscript 絕對路徑的設定內容
cat(kitmcp::kit_mcp_config("claude_desktop"), "\n")
```

如果你把套件裝在自訂資料夾（例如專案內的 `rlib/`），可傳入 `lib_paths`：

```r
cat(kitmcp::kit_mcp_config("claude_desktop", lib_paths = "C:/kit_workshop/rlib"), "\n")
```

各作業系統的 Claude Desktop 設定檔預設位置：
- **Windows**：`%APPDATA%/Claude/claude_desktop_config.json`
- **macOS**：`~/Library/Application Support/Claude/claude_desktop_config.json`
- **Ubuntu / Linux**：`~/.config/Claude/claude_desktop_config.json`

將產生的 `mcpServers` 內容貼入對應設定檔並重新啟動 AI 客戶端即可使用。

---

## 隱私、資料授權與輸出規範

1. **不含原始資料（需自行申請）**：KIT（幼兒發展調查資料庫）原始資料須依官方規定提出申請並簽署使用規範，**`kitmcp` 套件本身不附帶任何受試者或真實資料檔**（僅含題庫結構與護欄規則）。請在分析時自行指定您本機已獲授權之 `.sav` / `.csv` 路徑。
2. **資料不離機**：`kit_inspect_dir`、`kit_convert_file`、`kit_join_prepare`、`kit_score_wle` 皆在本機 R 子行程執行；原始 `.sav` / `.csv` 資料列與個案編號不會回傳給模型。請勿將受限真實資料（如 `*.sav`）上傳至公開雲端或 Git 倉庫。
3. **來源與警語標記**：工具回傳結果會附上 `[來源：...]` 標記（與必要時的警語，例如樣本/IRB 範圍或診斷警示），協助研究過程中追溯每個數字與圖表的依據。

### 建議貼入 AI 客戶端的 3 行規則（Project Instructions / `CLAUDE.md` / `GEMINI.md`）

為了確保每次 AI 回覆都在結尾穩定附上來源與警語，建議將以下規則貼入專案規則或對話指示中：

```markdown
凡使用 `kitmcp` 工具（含查題庫、檢視資料夾、計分、SEM 語法、繪圖）後，請在回覆的最後一行原封不動附上工具回傳的 `provenance_footer`（格式如 `[來源：...]` 或 `[來源：... ｜ 警語：...]`），不得省略或改寫。
```
