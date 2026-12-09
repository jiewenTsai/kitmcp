# kitmcp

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

# 3. 產生這台電腦的 MCP 設定（桌面版建議以 workspace 鎖定工作資料夾）
kit_mcp_config_path("claude_desktop")
cat(kit_mcp_config("claude_desktop", workspace = "C:/你的研究專案資料夾"), "\n")
```

> **注意**：若設定檔內已有其他 MCP Server，請只把 `"kitmcp": { ... }` 合併進既有的 `"mcpServers"` 物件中，不要覆蓋原檔。

詳細跨平台進階設定、隱私沙盒與 AI 規則片段請見英文主文件 [README.md](README.md)。
