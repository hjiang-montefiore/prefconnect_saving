# PrefConnect Savings Calculator

**Montefiore Health System — Supply Chain Services**

An interactive R Shiny application for validating realized savings from the Medline PrefConnect preference card optimization initiative. Compares PO purchasing data between a baseline period and a tracking period to quantify consumption changes at the item level.

---

## Overview

PrefConnect modifies surgical supply preference cards — changing items from "Open" (auto-opened before every case) to "Hold" (opened only on surgeon request) or removing items entirely. This tool validates whether those changes actually reduced purchasing by comparing PO data across two user-defined time windows.

### What It Does

1. **Accepts material inputs** — single item or bulk upload with per-item date ranges
2. **Pulls PO data** from `MHS_POH_ENHANCED` via SQL Server, matching across three part-number columns (VENDOR_MATERIAL_NUM, PREMIER_MANUFACTURER_CATALOG_NUMBER, MANUFACTURER_PART_NUM) with tilde-aware ID expansion
3. **Lets users review and filter** — select/deselect vendor-item-UOM combinations, apply cascading column filters
4. **Calculates annualized savings** — `(baseline avg daily spend − tracking avg daily spend) × 365`
5. **Visualizes results** — interactive Plotly charts (item comparison + monthly trend) and exportable Excel workbook with pivot tables

### Savings Formula

```
Annualized Savings = (Baseline Avg Daily Spend − Tracking Avg Daily Spend) × 365
```

- **Positive** = consumption reduced (savings)
- **Negative** = consumption increased (cost increase)
- **Zero baseline + nonzero tracking** = new spend introduced (shows as −100% change)

---

## Quick Start

### Prerequisites

- **R** ≥ 4.4.0
- **RStudio** (recommended for interactive use)
- **SQL Server ODBC driver** configured with a DSN named `SQLServerMIT`
- Network access to `MISCPrdAdhocDB` (PRIME database)

### Installation

```bash
git clone https://github.com/your-org/prefconnect-savings-calculator.git
cd prefconnect-savings-calculator
```

Install R dependencies:

```r
install.packages(c(
  "shiny", "shinyWidgets", "DT", "tidyverse", "readxl", "openxlsx",
  "lubridate", "DBI", "odbc", "glue", "scales", "plotly", "yaml"
))
```

### Configuration

```bash
cp config.yml.example config.yml
```

Edit `config.yml` with your database credentials:

```yaml
database:
  user: your_service_account_username
  pwd: your_password_here
```

> **⚠️ NEVER commit `config.yml` to Git.** It contains database credentials and is excluded by `.gitignore`.

### Run

```r
library(shiny)
runApp("app.R")
```

---

## Application Workflow

### Step 1: Material Input

Two input modes:

| Mode | Use Case |
|------|----------|
| **Single Material** | Quick test — type one manufacturer catalog number (e.g., `EGIA45AMT`) with baseline and tracking date ranges |
| **Multiple Materials** | Bulk analysis — upload an Excel/CSV file with per-item date ranges. Download the template for the required format |

**Upload template columns:**

| Column | Required | Format | Description |
|--------|----------|--------|-------------|
| `material_number` | Yes | Text | Manufacturer catalog number (supports tilde format like `EGIA45AMT~EGIA45AMT`) |
| `product_description` | No | Text | Item description for reference |
| `baseline_start` | Yes | YYYY-MM-DD | Baseline period start date |
| `baseline_end` | Yes | YYYY-MM-DD | Baseline period end date |
| `tracking_start` | Yes | YYYY-MM-DD | Tracking period start date |
| `tracking_end` | Yes | YYYY-MM-DD | Tracking period end date |

**Validation rules:**
- Material number cannot be empty
- End dates must be after start dates

### Step 2: PO Data Review

After validation, the app queries `MHS_POH_ENHANCED` and displays matched PO records grouped by `VENDOR_ID × VENDOR_MATERIAL_NUM × PO_UOM`.

- **Checkboxes** to include/exclude specific vendor-item combinations
- **Select All / Deselect All** buttons for bulk toggling
- Shows PO count, total quantity, total spend, average price, and date range per item

### Step 3: Extra Filtering (Optional)

- **"No, proceed to savings"** — skip filters and calculate immediately
- **"Yes, add filters"** — reveals cascading filter controls:
  - Pick any PO column → multi-select from available values (scoped to current data)
  - Stack multiple filters (Filter 1, Filter 2, ...)
  - Remove last filter to undo

**PO Data by Period** (always visible) — two tabs:
- **Item Summary** — aggregated by Period × Vendor × Material × UOM
- **PO Line Detail** — individual PO lines with `PO_NUM1`, `PO_NUM2`, `PO_LINE`

### Step 4: Savings Results

- **Metric cards** — Annualized Savings, Monthly Savings, Items Validated
- **Interactive Plotly charts:**
  - *Baseline vs Tracking Daily Spend* — horizontal bar chart, top 15 items by impact
  - *Monthly Spend Trend* — bar chart with shaded baseline/tracking windows
- **Savings detail table** with column filters
- **Excel export** with 6 tabs (see below)

---

## Excel Export Structure

| Tab | Contents |
|-----|----------|
| **Savings_Detail** | Item-level: BL/TR POs, qty, spend, daily rate, % change, monthly/annual savings |
| **Pivot_By_Vendor** | Vendor rollup: items, daily spend, savings, % change |
| **Monthly_Trend** | Month × PO count × qty × spend × period label |
| **Pivot_Item_Period** | Item × BL/TR PO count, qty, spend (wide format) + delta |
| **Materials_Input** | Input parameters (material numbers, date ranges) |
| **PO_Raw** | All filtered PO line-level records |

All tabs use Montefiore navy headers (#002855), dollar/percent/number formatting, and frozen header rows.

---

## Technical Details

### Material ID Matching

Montefiore's item master uses tilde-delimited manufacturer IDs (e.g., `EGIA45AMT~EGIA45AMT`). PO data and Epic may store only the first portion (`EGIA45AMT`). The app expands each input ID into three search variants:

| Variant | Example | Why |
|---------|---------|-----|
| Raw | `EGIA45AMT~EGIA45AMT` | Exact match if PO stores full tilde format |
| Pre-tilde | `EGIA45AMT` | PO and Epic typically store this portion |
| Alphanumeric-stripped | `EGIA45AMTEGIA45AMT` | Catches formatting variations (hyphens, spaces) |

All variants are uploaded to a SQL Server global temp table (`##mat_shiny`) with case-insensitive collation (`SQL_Latin1_General_CP1_CI_AS`) and a nonclustered index for join performance.

### PO Query Pattern

Uses the spine analysis framework conventions:

- **`column_reorder_order()`** — inspects column metadata to place `varchar(max)` columns last in the SELECT list, preventing ODBC driver truncation
- **`CROSS APPLY (VALUES ...)`** — unpivots three part-number columns into one virtual column for efficient temp table join
- **`DISTINCT`** — deduplicates PO rows that match on multiple columns

### Key-Matching Between Steps

The app uses string-coerced composite keys (`paste(VENDOR_ID, VENDOR_MATERIAL_NUM, PO_UOM, sep = "|||")`) instead of `dplyr::semi_join` to avoid silent type-mismatch drops between `group_by` summarized data and raw PO data.

### Database Connection

Connects via ODBC using a DSN-based connection string with credentials from `config.yml`:

```
DSN=SQLServerMIT;UID=DM_MONTYNT\{user};PWD={pwd}
```

Target table: `PRIME.dbo.MHS_POH_ENHANCED` (138 columns, Purchase Order History)

---

## File Structure

```
prefconnect-savings-calculator/
├── app.R                    # Main Shiny application
├── config.yml               # Database credentials (NOT in Git)
├── config.yml.example       # Credential template
├── .gitignore               # Excludes config.yml, .RData, outputs
├── README.md                # This file
└── CHANGELOG.md             # Version history
```

---

## Troubleshooting

### "No PO records found"
- Verify the material number exists in `MHS_POH_ENHANCED`
- Check that your date range covers actual PO activity
- Non-tilde vendor codes (e.g., `4150`) may not match — try the full tilde format

### Tracking period shows zero
- Check the PO date range in the console diagnostic output
- If the latest PO predates your tracking start, there's no data to compare
- Adjust tracking dates to overlap with actual PO activity

### "Invalid object name '##mat_shiny'"
- ODBC connection pooling can drop temp tables between statements
- The app handles this by creating temp tables in the same connection session
- If persistent, check ODBC driver version and DSN configuration

### Database connection fails
- Verify `config.yml` credentials
- Confirm the `SQLServerMIT` DSN is configured in ODBC Data Sources
- Check network access to the database server

### Console diagnostic output
The app prints detailed diagnostics to the R console at each step transition:
```
Step 2→3: 161 of 161 PO rows, date range 2024-10-03 to 2026-02-26
═══ calculate_savings() ═══
rv$po_raw rows:      161
rv$po_selected rows: 161
rv$po_filtered rows: 57
...
```

---

## Dependencies

| Package | Version | Purpose |
|---------|---------|---------|
| shiny | ≥ 1.8.0 | Web framework |
| shinyWidgets | ≥ 0.8.0 | Enhanced UI controls (radioGroupButtons, pickerInput) |
| DT | ≥ 0.31 | Interactive data tables |
| tidyverse | ≥ 2.0.0 | Data manipulation (dplyr, tidyr, stringr, readr, ggplot2) |
| readxl | ≥ 1.4.0 | Excel file reading |
| openxlsx | ≥ 4.2.0 | Excel file writing with formatting |
| lubridate | ≥ 1.9.0 | Date handling |
| DBI | ≥ 1.2.0 | Database interface |
| odbc | ≥ 1.4.0 | ODBC database driver |
| glue | ≥ 1.7.0 | String interpolation |
| scales | ≥ 1.3.0 | Number formatting |
| plotly | ≥ 4.10.0 | Interactive charts |
| yaml | ≥ 2.3.0 | Config file parsing |

---

## Author

**Supply Chain Analytics** — Montefiore Health System

---

## License

Internal use only. Not for distribution outside Montefiore Health System.
