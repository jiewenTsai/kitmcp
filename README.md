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
  - Ubuntu / Debian：建議安裝新版 R 與常見系統相依函式庫：
    ```bash
    sudo apt-get update
    sudo apt-get install -y r-base r-base-dev libcurl4-openssl-dev libssl-dev libxml2-dev libfontconfig1-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev
    ```

### 2. 安裝 `kitmcp`（自動帶入相依套件）

在 R 或 RStudio 中執行：

```r
install.packages("remotes")
remotes::install_github("jiewenTsai/kitmcp")
```

- **教室共用 Wi-Fi 遇到 GitHub `HTTP 403 rate limit` 時**：請在 GitHub 建立一組唯讀 Personal Access Token，於安裝前執行 `Sys.setenv(GITHUB_PAT = "你的_token")`。
- **Windows 若需安裝到純英文自訂資料夾（避開 OneDrive／中文路徑）**：
  ```r
  dir.create("C:/kit_workshop/rlib", recursive = TRUE, showWarnings = FALSE)
  .libPaths(c("C:/kit_workshop/rlib", .libPaths()))
  install.packages("remotes", lib = "C:/kit_workshop/rlib")
  remotes::install_github("jiewenTsai/kitmcp", lib = "C:/kit_workshop/rlib")
  ```
- **可選引擎**：若已安裝 `ellmer` 與 `mcptools` 可使用 Posit 後端；未安裝亦會自動使用 `kitmcp` 內建 stdio 引擎，功能與護欄完全相同。

### 3. 環境診斷與無資料快速驗收（尚未拿到 KIT 資料也可用）

安裝完成後，先跑診斷：

```r
kitmcp::kit_mcp_doctor()
```

在等待 KIT 申請核准期間，可用 5 行合成資料確認本機引擎運作正常：

```r
tmp <- tempfile(); dir.create(tmp)
d <- data.frame(id = sprintf("S%03d", 1:60), wave = "T1",
                a01 = sample(1:4, 60, TRUE), a02 = sample(1:4, 60, TRUE), a03 = sample(1:4, 60, TRUE))
f <- file.path(tmp, "demo.csv"); write.csv(d, f, row.names = FALSE)
kitmcp::kit_score_wle(f, items = c("a01", "a02", "a03"), out_dir = tmp)$status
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

如果你把套件裝在自訂資料夾（例如 `C:/kit_workshop/rlib`），或使用 Claude Desktop 等無專案工作目錄的客戶端想鎖定單一資料夾（`KITMCP_ROOT`），可傳入 `lib_paths` 與 `workspace`：

```r
cat(kitmcp::kit_mcp_config("claude_desktop",
                           lib_paths = "C:/kit_workshop/rlib",
                           workspace = "C:/kit_workshop/my_project"), "\n")
```

各作業系統的 Claude Desktop 設定檔預設位置：
- **Windows**：`%APPDATA%/Claude/claude_desktop_config.json`
- **macOS**：`~/Library/Application Support/Claude/claude_desktop_config.json`
- **Ubuntu / Linux**：`~/.config/Claude/claude_desktop_config.json`

> **注意（請勿覆蓋既有設定）**：若設定檔中已經有其他 MCP Server，請只把輸出中的 `"kitmcp": { ... }` 這一筆合併進既有的 `"mcpServers": { ... }` 物件內，再重新啟動 AI 客戶端。

---

## 隱私、資料授權與輸出規範

1. **不含原始資料（需自行申請）**：KIT（幼兒發展調查資料庫）原始資料須依官方規定提出申請並簽署使用規範，**`kitmcp` 套件本身不附帶任何受試者或真實資料檔**（僅含題庫結構與護欄規則）。請在分析時自行指定您本機已獲授權之 `.sav` / `.csv` 路徑。
2. **資料不離機與工作區沙盒**：`kitmcp` 預設**只允許存取當前對話工作目錄（`getwd()` / `KITMCP_ROOT`）與暫存輸出目錄**，任何跨資料夾或 `../` 跳脫路徑都會直接阻擋；原始 `.sav` / `.csv` 資料列與個案編號不會回傳給模型。請勿將受限真實資料（如 `*.sav`）上傳至公開雲端或 Git 倉庫。
3. **固定輸出結構與可點擊來源／警語**：每次回覆皆依固定結構呈現，最後一行原封不動附上工具回傳的可點擊 `[來源：...]`（必要時附帶 `警語：...`）。

### 建議貼入 AI 客戶端的規則（Project Instructions / `CLAUDE.md` / `GEMINI.md`）

```markdown
凡使用 `kitmcp` 工具後，請固定依此四段輸出：(1) 重點彙總指標（禁列個案 ID 或原始資料列），(2) warnings 或 blocked_reasons（若有），(3) 可重現 R / lavaan 語法（若有回傳），(4) 最後一行原封不動附上工具回傳的 `provenance_footer`（`[來源：...]` 或 `[來源：... ｜ 警語：...]`），不得省略或改寫。
```
