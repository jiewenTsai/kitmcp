# kitmcp

> **Experimental**: `kitmcp` is currently in active experimental development (`0.3.x`). Core calibration/scoring uses `kits`, and guardrails/interfaces may evolve across workshop iterations.

English | [繁體中文](README.zh-TW.md)

`kitmcp` is the local, privacy-preserving **Model Context Protocol (MCP)** server for the **KIT (Kids in Taiwan)** research ecosystem (`kitverse`). It exposes `kits` and longitudinal data/SEM workflows as 9 guardrailed local tools so AI assistants (Claude Desktop, Antigravity, Claude Code, Gemini CLI, Codex, Cursor) can assist with full 2,603-item codebook lookup, directory inspection, file conversion, multi-wave joins, PCM/WLE scoring, item drift/DIF checks, `lavaan` syntax generation, and aggregate plotting **without reading participant rows or uploading restricted data to the cloud**.

## 9 MCP Tools

- `kit_search_codebook`: Search the built-in 2,603-item KIT codebook (`parent`, `childcare_teacher`, `child_adolescent`; Chinese/English aliases & wave boundary matching) with token-safe `offset`/`limit` pagination, subscale boundaries, and trap warnings.
- `kit_inspect_dir`: Safely inspect local `.sav` / `.csv` directory metadata inside the approved workspace (fast schema/sample scan by default, column preview truncation, never returns participant IDs or rows).
- `kit_convert_file`: Convert `.sav` / `.csv` with KIT missing-code recoding (`7777`, `8888`, `9995`, `9996`, `9999`), UTF-8 BOM safe handling, and range auditing; returns an opaque `artifact_id`.
- `kit_join_prepare`: Merge or stack multi-wave KIT files with duplicate-ID and duplicate-wave blocking and full-sample `full` join default.
- `kit_score_wle`: Run pure `kits` Rasch PCM/WLE calibration and scoring (`kits::kits_item()`, `kits::kits_subj()`) with construct-pollution blocking, reverse-item guard, BFS wave-connectivity check, per-wave `n >= 10` privacy gate, and diagnostic flags.
- `kit_check_drift`: Check cross-wave item drift via `kits::kits_drift()` with privacy-safe summary table and reproducible R code.
- `kit_check_dif`: Check group Differential Item Functioning (DIF) via `kits::kits_dif()` with `n >= 10` per-group privacy gate.
- `kit_sem_syntax`: Generate guardrailed `lavaan` longitudinal syntax (`lgm`, `lbm`, `riclpm`) with Single-Indicator (SI) reliability correction.
- `kit_plot`: Render privacy-safe aggregate PNG plots (`trajectory`, `ability_dist`, `item_fit`, `item_map` via `kits` `autoplot`) from `score_artifact_id`.

---

## Install (Recommended: Start from `kitverse`)

`kitmcp` is included as a core package in **[kitverse](https://github.com/jiewenTsai/kitverse)**. Installing `kitverse` once installs R dependencies (`jsonlite`, `callr`, `haven`, `ggplot2`, `kits`, etc.) together with `kits`, `kitsUI`, `kitJoin`, `kitDesign`, and `kitmcp`.

### 1. Install `kitverse` (Windows / macOS / Ubuntu)

- **Windows** (PowerShell):
  ```powershell
  irm https://raw.githubusercontent.com/jiewenTsai/kitverse/main/windows/install.ps1 | iex
  ```
- **macOS / Ubuntu** (Terminal):
  ```bash
  # macOS
  curl -fsSL https://raw.githubusercontent.com/jiewenTsai/kitverse/main/unix/install.sh | bash
  # Ubuntu
  wget -qO- https://raw.githubusercontent.com/jiewenTsai/kitverse/main/unix/install.sh | bash
  ```
- **R already installed (any OS)**:
  ```r
  source("https://raw.githubusercontent.com/jiewenTsai/kitverse/main/install.R")
  ```

<details>
<summary>Standalone install (without kitverse)</summary>

```r
install.packages("remotes")
remotes::install_github("jiewenTsai/kitmcp")
```

- **Shared classroom Wi-Fi (`HTTP 403` GitHub rate limit)**: set a read-only Personal Access Token before installing: `Sys.setenv(GITHUB_PAT = "your_token")`.
- **Ubuntu system libraries** (if compiling from source):
  ```bash
  sudo apt-get update
  sudo apt-get install -y r-base r-base-dev libcurl4-openssl-dev libssl-dev libxml2-dev libfontconfig1-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev
  ```
- **Windows custom ASCII library path** (recommended to avoid OneDrive / spaces / non-ASCII paths):
  ```r
  dir.create("C:/kit_workshop/rlib", recursive = TRUE, showWarnings = FALSE)
  .libPaths(c("C:/kit_workshop/rlib", .libPaths()))
  install.packages("remotes", lib = "C:/kit_workshop/rlib")
  remotes::install_github("jiewenTsai/kitmcp", lib = "C:/kit_workshop/rlib")
  ```

</details>

### 2. Verify Setup & Synthetic Dry-Run (No KIT Data Needed)

Open R and load `kitverse`:

```r
library(kitverse)
kit_mcp_doctor()
```

While waiting for KIT data approval, you can verify the local scoring engine in 5 lines using synthetic data:

```r
tmp <- tempfile(); dir.create(tmp)
d <- data.frame(id = sprintf("S%03d", 1:60), wave = "T1",
                a01 = sample(1:4, 60, TRUE), a02 = sample(1:4, 60, TRUE), a03 = sample(1:4, 60, TRUE))
f <- file.path(tmp, "demo.csv"); write.csv(d, f, row.names = FALSE)
kit_score_wle(f, items = c("a01", "a02", "a03"), out_dir = tmp)$status
```

---

## Configure Your AI Client

### Automatic Registration (Recommended)

`kitmcp` detects installed AI clients (`antigravity`, `claude_desktop`, `claude_code`, `gemini_cli`, `codex`, `cursor`) and safely merges only the `kitmcp` entry (with `.bak` backup; never overwrites other MCP servers or account settings):

```r
library(kitverse)
kit_mcp_register()   # auto-detects installed AI tools and registers kitmcp
```

- **Installed `kitverse` first, and installed an AI IDE later?** Simply double-click the **"KIT 工具更新"** desktop shortcut (or run `kitmcp::kit_mcp_register()` in R) after installing the AI tool, then restart the AI tool.
- To lock a specific folder for desktop clients like Claude Desktop: `kit_mcp_register(workspace = "C:/path/to/your_project")`.
- To remove registration cleanly: `kit_mcp_unregister()`.

<details>
<summary>Manual JSON / TOML snippet</summary>

```r
library(kitverse)

# 1. Print the config file path for your OS
kit_mcp_config_path("claude_desktop")

# 2. Generate the MCP config entry (lock workspace for desktop clients)
cat(kit_mcp_config("claude_desktop", workspace = "C:/path/to/your_project"), "\n")
```

Default `claude_desktop` config locations:
- **Windows**: `%APPDATA%/Claude/claude_desktop_config.json`
- **macOS**: `~/Library/Application Support/Claude/claude_desktop_config.json`
- **Ubuntu / Linux**: `~/.config/Claude/claude_desktop_config.json`

> **Do not overwrite existing servers**: If your config file already has other entries inside `"mcpServers"`, merge only the `"kitmcp": { ... }` block into `"mcpServers"` and restart your AI client.

</details>

---

## Data Governance, Privacy & Output Structure

1. **No Raw Data Bundled (Application Required)**: Access to KIT data requires official application and approval. **`kitmcp` does not bundle any participant or real KIT data files** (only codebook metadata and guardrails). Point tools to your locally approved `.sav` / `.csv` files.
2. **Workspace Path Sandbox & Local Execution**: `kitmcp` restricts file reads/writes to the active conversation workspace (`getwd()` or `KITMCP_ROOT`) and the temporary artifact directory, blocking `../` traversal or arbitrary disk access. Participant rows and IDs are never returned to the LLM.
3. **Soft Package Guardrail (`kitverse`-First)**: `kitmcp` instructs AI clients (and exposes `kit_check_packages()`) to stay within `kitverse` / `kitmcp` approved packages (`kits`, `kitJoin`, `kitsUI`, `lavaan`, `haven`, `ggplot2`, etc.) rather than pulling arbitrary local packages such as `TAM` or `mirt`. External packages are soft-blocked first and only permitted with an explicit user override and a disclaimer that results are not guaranteed to match `kitverse` expectations.
4. **Structured Output & Clickable Provenance**: Every tool enforces a 4-part output contract (`summary_metrics`, `warnings_or_blocked`, `reproducible_r_code`, and a verbatim clickable `provenance_footer` listing the R source link and packages used).

### Recommended AI Client Rule (`CLAUDE.md` / `GEMINI.md` / Project Instructions)

```markdown
After calling any `kitmcp` tool, structure your reply in 4 sections: (1) present numerical metrics and multi-wave/multi-file/multi-item summaries as a **Markdown table** (not bullet lists, and never raw participant IDs or rows; reuse `summary_table_md` if returned), (2) any `warnings` or `blocked_reasons`, (3) `reproducible_r_code` or `lavaan_syntax` if returned, and (4) the exact `provenance_footer` verbatim on the last line without omitting or altering it.
```
