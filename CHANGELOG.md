# Changelog

All notable changes to the PrefConnect Savings Calculator.

## [1.0.0] — 2026-03-30

### Added
- Four-step wizard flow: Material Input → PO Review → Filtering → Savings Results
- Single material and bulk upload (Excel/CSV) input modes with downloadable template
- PO data extraction from `MHS_POH_ENHANCED` via CROSS APPLY unpivot + temp table join
- Tilde-aware material ID expansion (raw + pre-tilde + alphanumeric-stripped)
- `column_reorder_order()` to prevent ODBC varchar(max) truncation
- HTML checkbox-based item include/exclude on Step 2 with Select All / Deselect All
- Cascading column filters on Step 3 (each filter scoped to data after prior filters)
- PO Data by Period view with two tabs: Item Summary and PO Line Detail
- Savings calculation: `(baseline avg daily spend − tracking avg daily spend) × 365`
- Negative savings supported (cost increases shown, not clamped to zero)
- Interactive Plotly charts: item comparison bar chart + monthly spend trend with shaded period windows
- Excel export with 6 tabs: Savings Detail, Pivot by Vendor, Monthly Trend, Pivot Item×Period, Materials Input, PO Raw
- Montefiore navy (#002855) themed UI with Inter font
- Console diagnostic output at every step transition for debugging
- `config.yml` for externalized database credentials
- `.gitignore` excluding credentials, R artifacts, and output files

### Technical Decisions
- Used string-coerced composite keys (`paste(..., sep="|||")`) instead of `semi_join` to prevent type-mismatch row drops between grouped summaries and raw PO data
- Avoided `pivot_wider` for savings calculation due to edge cases with NaN leakage from empty periods — used explicit `left_join` of separately-aggregated baseline and tracking summaries
- `formatCurrency` called with named `digits =` parameter to avoid positional argument collision with `currency` parameter
- Period assignment uses `as.Date()` coercion on both PO dates and input dates to prevent POSIXct vs Date comparison failures
