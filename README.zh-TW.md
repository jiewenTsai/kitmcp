# kitmcp

> **實驗性（Experimental）**：`kitmcp` 目前為實驗性開發階段（`0.1.x`），核心計分使用 `kits`，介面與護欄規則仍可能隨工作坊迭代調整。

[English](README.md) | 繁體中文

`kitmcp` 是為 **KIT（台灣幼兒發展調查資料庫）工作坊**設計的本機隱私保護 MCP（Model Context Protocol）伺服器，整合於 `kitverse` 生態系中，讓 AI 助手（Claude Desktop、Antigravity、Claude Code、Gemini CLI、Codex、Cursor）**在不讀取個案原始資料列、不把受限資料上傳雲端**的前提下，協助完成題庫查詢、資料夾檢視、轉檔、多波次併檔、PCM/WLE 計分、`lavaan` 語法生成與彙總繪圖。

---

## 安裝（建議從 `kitverse` 統一開始）

`kitmcp` 已納入 **[kitverse](https://github.com/jiewenTsai/kitverse)** 核心套件。只要安裝 `kitverse`，就會一併裝好 `kits`、`kitsUI`、`kitJoin`、`kitDesign`、`kitmcp` 以及所有相依套件（`jsonlite`、`callr`、`haven`、`ggplot2` 等）。

- **Windows**（PowerShell）：
  ```powershell
  irm https://raw.githubusercontent.com/jiewenTsai/kitverse/main/windows/install.ps1 | iex
  ```
- **macOS / Ubuntu**（終端機）：
  ```bash
  # macOS
  curl -fsSL https://raw.githubusercontent.com/jiewenTsai/kitverse/main/unix/install.sh | bash
  # Ubuntu
  wget -qO- https://raw.githubusercontent.com/jiewenTsai/kitverse/main/unix/install.sh | bash
  ```
- **已安裝 R（任何系統）**：
  ```r
  source("https://raw.githubusercontent.com/jiewenTsai/kitverse/main/install.R")
  ```

---

## 環境診斷、無資料驗收與 AI 連線設定

```r
library(kitverse)

# 1. 檢查環境與相依套件
kit_mcp_doctor()

# 2. 尚未拿到 KIT 資料時，可用 5 行合成資料確認計分引擎正常
tmp <- tempfile(); dir.create(tmp)
d <- data.frame(id = sprintf("S%03d", 1:60), wave = "T1",
                a01 = sample(1:4, 60, TRUE), a02 = sample(1:4, 60, TRUE), a03 = sample(1:4, 60, TRUE))
f <- file.path(tmp, "demo.csv"); write.csv(d, f, row.names = FALSE)
kit_score_wle(f, items = c("a01", "a02", "a03"), out_dir = tmp)$status

# 3. 自動安全註冊到本機已安裝的 AI 工具（會保留其他 MCP 設定並先備份 .bak）
kit_mcp_register()
```

- **如果先裝 `kitverse`，之後才裝 Claude Desktop / Antigravity / Cursor / Claude Code**：裝好 AI 工具後，只要雙擊桌面的「**KIT 工具更新**」捷徑（或在 R 執行 `kitmcp::kit_mcp_register()`），就會自動完成連線，重開 AI 工具即可使用。
- 若需手動查看設定內容，可執行 `kit_mcp_config_path("claude_desktop")` 與 `cat(kit_mcp_config("claude_desktop"), "\n")`；若要移除連線則執行 `kit_mcp_unregister()`。

詳細跨平台進階設定、隱私沙盒與 AI 規則片段請見英文主文件 [README.md](README.md)。
