# ══════════════════════════════════════════════════════════════════════════════
#  PrefConnect Savings Calculator — R Shiny App
#  Montefiore Health System | Supply Chain Analytics
#
#  Wizard Flow:
#    Step 1: Material Input (single or bulk upload)
#    Step 2: PO Data Review & Item Matching
#    Step 3: Extra Filtering (optional)
#    Step 4: Savings Calculation
# ══════════════════════════════════════════════════════════════════════════════

library(shiny)
library(shinyWidgets)
library(DT)
library(tidyverse)
library(readxl)
library(openxlsx)
library(lubridate)
library(DBI)
library(odbc)
library(glue)
library(scales)
library(plotly)


# ══════════════════════════════════════════════════════════════════════════════
# HELPERS (from spine analysis framework)
# ══════════════════════════════════════════════════════════════════════════════

column_reorder_order <- function(con, tbl_name) {
  rs   <- dbSendQuery(con, paste('SELECT TOP 0 * FROM', tbl_name))
  info <- dbColumnInfo(rs) %>% as_tibble()
  dbClearResult(rs)
  list(reorder  = info %>% arrange(desc(type)) %>% pull(name),
       original = info %>% pull(name))
}

upload_material_temp <- function(con, material_vec, temp_name = '##mat_shiny') {
  tryCatch(dbExecute(con, glue("IF OBJECT_ID('tempdb..{temp_name}') IS NOT NULL DROP TABLE {temp_name}")),
           error = function(e) NULL)
  dbExecute(con, glue("CREATE TABLE {temp_name} (PartNum VARCHAR(100) COLLATE SQL_Latin1_General_CP1_CI_AS)"))
  chunks <- split(material_vec, ceiling(seq_along(material_vec) / 900))
  for (ch in chunks) {
    values <- paste0("('", gsub("'", "''", ch), "')", collapse = ",\n")
    dbExecute(con, glue("INSERT INTO {temp_name} (PartNum) VALUES {values}"))
  }
  dbExecute(con, glue("CREATE NONCLUSTERED INDEX ix_{gsub('#','',temp_name)}_pn ON {temp_name} (PartNum)"))
  length(material_vec)
}

# Expand material IDs: raw + pre-tilde + stripped
expand_material_ids <- function(ids) {
  ids <- unique(as.character(ids))
  pre_tilde <- ids[grepl('~', ids)] %>% str_split_fixed('~', 2) %>% .[, 1]
  stripped  <- gsub('[^A-Za-z0-9]', '', c(ids, pre_tilde))
  union(ids, pre_tilde) %>% union(stripped) %>% unique()
}


# ══════════════════════════════════════════════════════════════════════════════
# UI
# ══════════════════════════════════════════════════════════════════════════════

ui <- fluidPage(
  
  # ── Montefiore theme ──
  tags$head(tags$style(HTML("
    @import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap');

    body { font-family: 'Inter', Arial, sans-serif; background: #f7f8fa; color: #333; }

    .navbar { background: #002855 !important; border: none; }
    .navbar-brand { color: #fff !important; font-weight: 700; font-size: 18px; }
    .navbar .navbar-nav > li > a { color: #ccc !important; }

    .wizard-header {
      background: linear-gradient(135deg, #002855, #1B4F8A);
      color: white; padding: 24px 32px; border-radius: 8px;
      margin-bottom: 24px;
    }
    .wizard-header h2 { margin: 0 0 4px 0; font-weight: 700; font-size: 22px; }
    .wizard-header p  { margin: 0; opacity: 0.8; font-size: 14px; }

    .step-card {
      background: white; border-radius: 8px; padding: 28px;
      box-shadow: 0 1px 3px rgba(0,0,0,0.08); margin-bottom: 20px;
    }
    .step-card h4 { color: #002855; font-weight: 600; margin-top: 0; }

    .step-indicator {
      display: flex; gap: 8px; margin-bottom: 20px;
    }
    .step-dot {
      width: 36px; height: 36px; border-radius: 50%;
      display: flex; align-items: center; justify-content: center;
      font-weight: 600; font-size: 14px;
      background: #e0e4e8; color: #999;
    }
    .step-dot.active  { background: #002855; color: white; }
    .step-dot.done    { background: #28a745; color: white; }

    .btn-navy {
      background: #002855; color: white; border: none;
      padding: 10px 28px; border-radius: 6px; font-weight: 600;
    }
    .btn-navy:hover { background: #1B4F8A; color: white; }

    .btn-outline-navy {
      background: white; color: #002855; border: 2px solid #002855;
      padding: 10px 28px; border-radius: 6px; font-weight: 600;
    }
    .btn-outline-navy:hover { background: #002855; color: white; }

    .validation-ok   { color: #28a745; font-weight: 600; }
    .validation-fail { color: #dc3545; font-weight: 600; }

    .savings-card {
      background: linear-gradient(135deg, #002855, #1B4F8A);
      color: white; border-radius: 8px; padding: 20px; text-align: center;
    }
    .savings-card .big-number { font-size: 36px; font-weight: 700; }
    .savings-card .label { font-size: 13px; opacity: 0.8; }

    .dataTables_wrapper { font-size: 13px; }
    .table > thead > tr > th { background: #002855; color: white; }
  "))),
  
  navbarPage(
    title = "PrefConnect Savings Calculator",
    id    = "nav",
    
    # ════════════════════════════════════════════════════════════════════════
    # STEP 1: Material Input
    # ════════════════════════════════════════════════════════════════════════
    tabPanel("Step 1: Materials", value = "step1",
             div(class = "wizard-header",
                 h2("Step 1: Material Input"),
                 p("Enter a single material or upload a file with multiple materials and date ranges.")
             ),
             
             # Step indicators
             div(class = "step-indicator",
                 div(class = "step-dot active", "1"),
                 div(class = "step-dot", "2"),
                 div(class = "step-dot", "3"),
                 div(class = "step-dot", "4")
             ),
             
             div(class = "step-card",
                 radioGroupButtons("input_mode", "Input Mode:",
                                   choices  = c("Single Material" = "single", "Multiple Materials (Upload)" = "multi"),
                                   selected = "single", justified = TRUE,
                                   status   = "primary"
                 ),
                 
                 # ── Single material input ──
                 conditionalPanel("input.input_mode == 'single'",
                                  fluidRow(
                                    column(6, textInput("single_material", "Material Number", placeholder = "e.g., EGIA45AMT")),
                                    column(6, textInput("single_desc", "Product Description (optional)", placeholder = "e.g., STAPLER 45MM"))
                                  ),
                                  fluidRow(
                                    column(3, dateInput("single_bl_start", "Baseline Start", value = "2024-10-01")),
                                    column(3, dateInput("single_bl_end",   "Baseline End",   value = "2024-12-31")),
                                    column(3, dateInput("single_tr_start", "Tracking Start", value = "2026-01-01")),
                                    column(3, dateInput("single_tr_end",   "Tracking End",   value = "2026-03-31"))
                                  )
                 ),
                 
                 # ── Multiple materials upload ──
                 conditionalPanel("input.input_mode == 'multi'",
                                  fluidRow(
                                    column(6,
                                           downloadButton("download_template", "Download Template", class = "btn-outline-navy"),
                                           br(), br(),
                                           fileInput("upload_file", "Upload Material File (.xlsx or .csv)",
                                                     accept = c(".xlsx", ".csv"))
                                    ),
                                    column(6,
                                           div(style = "background:#f0f4f8; padding:16px; border-radius:6px; font-size:13px;",
                                               strong("Template columns:"), br(),
                                               code("material_number"), " — Manufacturer catalog number", br(),
                                               code("product_description"), " — Item description (optional)", br(),
                                               code("baseline_start"), " — Baseline period start (YYYY-MM-DD)", br(),
                                               code("baseline_end"), " — Baseline period end", br(),
                                               code("tracking_start"), " — Tracking period start", br(),
                                               code("tracking_end"), " — Tracking period end"
                                           )
                                    )
                                  ),
                                  DTOutput("upload_preview")
                 ),
                 
                 hr(),
                 uiOutput("validation_msg"),
                 br(),
                 actionButton("btn_step1_next", "Validate & Continue →", class = "btn-navy")
             )
    ),
    
    # ════════════════════════════════════════════════════════════════════════
    # STEP 2: PO Data Review
    # ════════════════════════════════════════════════════════════════════════
    tabPanel("Step 2: PO Review", value = "step2",
             div(class = "wizard-header",
                 h2("Step 2: PO Data Review"),
                 p("Review matched PO records. Select which items to include in the savings calculation.")
             ),
             
             div(class = "step-indicator",
                 div(class = "step-dot done", "✓"),
                 div(class = "step-dot active", "2"),
                 div(class = "step-dot", "3"),
                 div(class = "step-dot", "4")
             ),
             
             div(class = "step-card",
                 uiOutput("po_status"),
                 br(),
                 fluidRow(
                   column(3, actionButton("btn_select_all",   "Select All",   class = "btn-outline-navy", style = "width:100%")),
                   column(3, actionButton("btn_deselect_all", "Deselect All", class = "btn-outline-navy", style = "width:100%")),
                   column(6)
                 ),
                 br(),
                 DTOutput("po_review_table"),
                 br(),
                 fluidRow(
                   column(6, actionButton("btn_step2_back", "← Back", class = "btn-outline-navy")),
                   column(6, align = "right",
                          actionButton("btn_step2_next", "Confirm Selection & Continue →", class = "btn-navy"))
                 )
             )
    ),
    
    # ════════════════════════════════════════════════════════════════════════
    # STEP 3: Extra Filtering
    # ════════════════════════════════════════════════════════════════════════
    tabPanel("Step 3: Filters", value = "step3",
             div(class = "wizard-header",
                 h2("Step 3: Extra Filtering (Optional)"),
                 p("Add filters on any PO column to narrow the dataset further.")
             ),
             
             div(class = "step-indicator",
                 div(class = "step-dot done", "✓"),
                 div(class = "step-dot done", "✓"),
                 div(class = "step-dot active", "3"),
                 div(class = "step-dot", "4")
             ),
             
             div(class = "step-card",
                 # Ask first: do you want to add filters?
                 radioGroupButtons("want_filters", "Would you like to add extra filters?",
                                   choices  = c("No, proceed to savings" = "no", "Yes, add filters" = "yes"),
                                   selected = "no", justified = TRUE, status = "primary"
                 ),
                 
                 conditionalPanel("input.want_filters == 'yes'",
                                  hr(),
                                  h4("Active Filters"),
                                  uiOutput("active_filters_display"),
                                  hr(),
                                  h4(textOutput("new_filter_label", inline = TRUE)),
                                  fluidRow(
                                    column(4, selectInput("filter_col", "Choose Column:", choices = NULL)),
                                    column(8, uiOutput("filter_values_ui"))
                                  ),
                                  fluidRow(
                                    column(6, actionButton("btn_add_filter", "Apply This Filter", class = "btn-outline-navy")),
                                    column(6, align = "right",
                                           actionButton("btn_remove_last_filter", "Remove Last Filter", class = "btn-outline-navy"))
                                  )
                 ),
                 
                 hr(),
                 h4("PO Data by Period"),
                 div(style = "font-size:13px; color:#666; margin-bottom:8px;",
                     textOutput("filter_row_count")
                 ),
                 tabsetPanel(id = "po_preview_tabs", type = "tabs",
                             tabPanel("Item Summary",
                                      br(),
                                      DTOutput("preview_item_summary")
                             ),
                             tabPanel("PO Line Detail",
                                      br(),
                                      DTOutput("preview_po_lines")
                             )
                 ),
                 
                 br(),
                 fluidRow(
                   column(6, actionButton("btn_step3_back", "← Back", class = "btn-outline-navy")),
                   column(6, align = "right",
                          actionButton("btn_step3_next", "Calculate Savings →", class = "btn-navy"))
                 )
             )
    ),
    
    # ════════════════════════════════════════════════════════════════════════
    # STEP 4: Savings Results
    # ════════════════════════════════════════════════════════════════════════
    tabPanel("Step 4: Results", value = "step4",
             div(class = "wizard-header",
                 h2("Step 4: Savings Results"),
                 p("Annualized savings based on PO consumption change between baseline and tracking periods.")
             ),
             
             div(class = "step-indicator",
                 div(class = "step-dot done", "✓"),
                 div(class = "step-dot done", "✓"),
                 div(class = "step-dot done", "✓"),
                 div(class = "step-dot active", "4")
             ),
             
             div(class = "step-card",
                 fluidRow(
                   column(4, div(class = "savings-card",
                                 div(class = "label", "Annualized Savings"),
                                 div(class = "big-number", textOutput("total_annual_savings", inline = TRUE))
                   )),
                   column(4, div(class = "savings-card",
                                 div(class = "label", "Monthly Savings"),
                                 div(class = "big-number", textOutput("total_monthly_savings", inline = TRUE))
                   )),
                   column(4, div(class = "savings-card",
                                 div(class = "label", "Items Validated"),
                                 div(class = "big-number", textOutput("items_count", inline = TRUE))
                   ))
                 ),
                 br(),
                 
                 # ── Charts ──
                 fluidRow(
                   column(6,
                          div(class = "step-card",
                              h4("Baseline vs Tracking: Daily Spend by Item"),
                              plotlyOutput("chart_item_comparison", height = "400px")
                          )
                   ),
                   column(6,
                          div(class = "step-card",
                              h4("Monthly Spend Trend"),
                              plotlyOutput("chart_monthly_trend", height = "400px")
                          )
                   )
                 ),
                 
                 h4("Item-Level Savings Detail"),
                 DTOutput("savings_table"),
                 br(),
                 h4("Methodology"),
                 div(style = "background:#f0f4f8; padding:16px; border-radius:6px; font-size:13px;",
                     p(strong("Baseline Period:"), "Average daily spend from PO data during the baseline window."),
                     p(strong("Tracking Period:"), "Average daily spend from PO data during the tracking window."),
                     p(strong("Annualized Savings:"), "(Baseline avg daily spend − Tracking avg daily spend) × 365"),
                     p(strong("Positive savings:"), "Tracking spend is lower than baseline — consumption reduced."),
                     p(strong("Negative savings:"), "Tracking spend is higher than baseline — consumption increased (cost increase).")
                 ),
                 br(),
                 fluidRow(
                   column(4, actionButton("btn_step4_back", "← Back", class = "btn-outline-navy")),
                   column(4, downloadButton("download_results", "Download Results (.xlsx)", class = "btn-navy")),
                   column(4, align = "right",
                          actionButton("btn_restart", "Start Over", class = "btn-outline-navy"))
                 )
             )
    )
  )
)


# ══════════════════════════════════════════════════════════════════════════════
# SERVER
# ══════════════════════════════════════════════════════════════════════════════

server <- function(input, output, session) {
  
  # ── Reactive values ──
  rv <- reactiveValues(
    materials    = NULL,
    po_raw       = NULL,
    po_items     = NULL,
    po_selected  = NULL,
    po_filtered  = NULL,
    po_with_periods = NULL,
    filters      = list(),
    savings      = NULL
  )
  
  # ════════════════════════════════════════════════════════════════════════
  # STEP 1: Material Input
  # ════════════════════════════════════════════════════════════════════════
  
  output$download_template <- downloadHandler(
    filename = function() "PrefConnect_Material_Template.xlsx",
    content  = function(file) {
      template <- tibble(
        material_number     = c("EGIA45AMT~EGIA45AMT", "CVPLP2000~CVPLP2000"),
        product_description = c("STAPLER 45MM", "CORD ELECTROSURGICAL"),
        baseline_start      = c("2024-10-01", "2024-10-01"),
        baseline_end        = c("2024-12-31", "2024-12-31"),
        tracking_start      = c("2026-01-01", "2026-01-01"),
        tracking_end        = c("2026-03-31", "2026-03-31")
      )
      wb <- createWorkbook()
      addWorksheet(wb, "Materials")
      writeDataTable(wb, "Materials", template, tableStyle = "TableStyleMedium2")
      setColWidths(wb, "Materials", cols = 1:6, widths = "auto")
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  output$upload_preview <- renderDT({
    req(input$upload_file)
    ext <- tools::file_ext(input$upload_file$name)
    df <- if (ext == "csv") {
      read_csv(input$upload_file$datapath, col_types = cols(.default = "c"))
    } else {
      read_excel(input$upload_file$datapath, col_types = "text")
    }
    datatable(df, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$validation_msg <- renderUI({ NULL })
  
  observeEvent(input$btn_step1_next, {
    errors <- c()
    
    if (input$input_mode == "single") {
      if (trimws(input$single_material) == "")
        errors <- c(errors, "Material number is required.")
      if (input$single_bl_end <= input$single_bl_start)
        errors <- c(errors, "Baseline end date must be after start date.")
      if (input$single_tr_end <= input$single_tr_start)
        errors <- c(errors, "Tracking end date must be after start date.")
      if (length(errors) == 0) {
        rv$materials <- tibble(
          material_number     = trimws(input$single_material),
          product_description = trimws(input$single_desc),
          baseline_start      = input$single_bl_start,
          baseline_end        = input$single_bl_end,
          tracking_start      = input$single_tr_start,
          tracking_end        = input$single_tr_end
        )
      }
    } else {
      req(input$upload_file)
      ext <- tools::file_ext(input$upload_file$name)
      df <- tryCatch({
        if (ext == "csv") read_csv(input$upload_file$datapath, col_types = cols(.default = "c"))
        else read_excel(input$upload_file$datapath, col_types = "text")
      }, error = function(e) { errors <<- c(errors, paste("File read error:", e$message)); NULL })
      
      if (!is.null(df)) {
        required_cols <- c("material_number", "baseline_start", "baseline_end",
                           "tracking_start", "tracking_end")
        missing <- setdiff(required_cols, names(df))
        if (length(missing) > 0) {
          errors <- c(errors, paste("Missing columns:", paste(missing, collapse = ", ")))
        } else {
          df <- df %>%
            mutate(across(c(baseline_start, baseline_end, tracking_start, tracking_end), as.Date))
          if (any(is.na(df$material_number) | df$material_number == ""))
            errors <- c(errors, "Some rows have empty material numbers.")
          if (any(df$baseline_end <= df$baseline_start, na.rm = TRUE))
            errors <- c(errors, "Some baseline end dates are before start dates.")
          if (any(df$tracking_end <= df$tracking_start, na.rm = TRUE))
            errors <- c(errors, "Some tracking end dates are before start dates.")
          if (!"product_description" %in% names(df)) df$product_description <- ""
          if (length(errors) == 0)
            rv$materials <- df %>%
              select(material_number, product_description,
                     baseline_start, baseline_end, tracking_start, tracking_end)
        }
      }
    }
    
    if (length(errors) > 0) {
      output$validation_msg <- renderUI({
        div(class = "validation-fail", icon("exclamation-triangle"),
            lapply(errors, function(e) div(e)))
      })
    } else {
      output$validation_msg <- renderUI({
        div(class = "validation-ok", icon("check-circle"),
            glue("{nrow(rv$materials)} material(s) validated successfully."))
      })
      pull_po_data()
      updateTabsetPanel(session, "nav", selected = "step2")
    }
  })
  
  
  # ════════════════════════════════════════════════════════════════════════
  # STEP 2: PO Data Pull & Review
  # ════════════════════════════════════════════════════════════════════════
  
  config <- yaml::read_yaml('config.yml')
  con_string = paste0(
    "DSN=SQLServerMIT;UID=DM_MONTYNT\\",
    config$database$user,
    ";",
    "PWD=",
    config$database$pwd
  )
  
  
  
  
  
  pull_po_data <- function() {
    req(rv$materials)
    
    withProgress(message = "Pulling PO data...", value = 0.1, {
      mat <- rv$materials
      all_ids  <- expand_material_ids(mat$material_number)
      min_date <- as.character(min(mat$baseline_start))
      max_date <- as.character(max(mat$tracking_end))
      
      incProgress(0.2, detail = "Connecting to database...")
      con <- tryCatch(
        DBI::dbConnect(odbc::odbc(), .connection_string = con_string),
        error = function(e) { showNotification(paste("DB Error:", e$message), type = "error"); NULL })
      req(con)
      
      incProgress(0.1, detail = "Uploading material lookup...")
      upload_material_temp(con, all_ids, '##mat_shiny')
      
      incProgress(0.1, detail = "Building query...")
      poh_cols <- column_reorder_order(con, 'MHS_POH_ENHANCED')
      select_sql <- paste0('p.[', poh_cols$reorder, ']', collapse = ',\n       ')
      
      query <- glue_sql(paste0("
        SELECT DISTINCT ", select_sql, "
        FROM MHS_POH_ENHANCED p
        CROSS APPLY (VALUES
          (p.VENDOR_MATERIAL_NUM),
          (p.PREMIER_MANUFACTURER_CATALOG_NUMBER),
          (p.MANUFACTURER_PART_NUM)
        ) v(PartNum)
        INNER JOIN ##mat_shiny m ON m.PartNum = v.PartNum
        WHERE p.CREATE_DATE >= {min_date}
          AND p.CREATE_DATE <= {max_date}
      "), .con = con)
      
      incProgress(0.3, detail = "Executing query...")
      result <- tryCatch(
        dbGetQuery(con, query) %>% as_tibble() %>% select(all_of(poh_cols$original)),
        error = function(e) { showNotification(paste("Query Error:", e$message), type = "error"); NULL })
      
      dbDisconnect(con)
      incProgress(0.2, detail = "Processing results...")
      
      if (!is.null(result) && nrow(result) > 0) {
        result <- result %>%
          mutate(
            Current_Unit_Price = as.numeric(NET_PRICE),
            QTY                = as.numeric(PO_QUANTITY),
            Current_Ext_Price  = Current_Unit_Price * QTY,
            PO_Date            = as.Date(CREATE_DATE)
          )
        rv$po_raw <- result
        
        rv$po_items <- result %>%
          group_by(VENDOR_ID, VENDOR_MATERIAL_NUM, PO_UOM) %>%
          summarise(
            VENDOR_NAME      = last(VENDOR_NAME, order_by = PO_Date),
            ITEM_DESCRIPTION = last(ITEM_DESCRIPTION, order_by = PO_Date),
            MANUFACTURER_PART_NUM = first(MANUFACTURER_PART_NUM),
            PREMIER_MANUFACTURER_CATALOG_NUMBER = first(PREMIER_MANUFACTURER_CATALOG_NUMBER),
            PO_Count         = n(),
            Total_QTY        = sum(QTY, na.rm = TRUE),
            Total_Spend      = sum(Current_Ext_Price, na.rm = TRUE),
            Avg_Price        = mean(Current_Unit_Price[Current_Unit_Price > 0], na.rm = TRUE),
            First_PO         = min(PO_Date),
            Last_PO          = max(PO_Date),
            .groups = 'drop'
          ) %>%
          mutate(Include = TRUE) %>%
          relocate(Include)
        
      } else {
        rv$po_raw   <- tibble()
        rv$po_items <- tibble()
        showNotification("No PO records found for these materials and dates.", type = "warning")
      }
    })
  }
  
  output$po_status <- renderUI({
    req(rv$po_items, nrow(rv$po_items) > 0)
    n_inc <- sum(rv$po_items$Include)
    div(class = "validation-ok",
        glue("{nrow(rv$po_raw)} PO records across {nrow(rv$po_items)} vendor/item/UOM combinations."),
        br(), glue("{n_inc} of {nrow(rv$po_items)} items included. Click checkboxes to toggle."))
  })
  
  make_checkboxes <- function(include_vec) {
    sapply(seq_along(include_vec), function(i) {
      as.character(tags$input(
        type = "checkbox", checked = if (include_vec[i]) NA else NULL,
        onclick = sprintf("Shiny.setInputValue('toggle_include', {row: %d, ts: Date.now()})", i)))
    })
  }
  
  output$po_review_table <- renderDT({
    req(rv$po_items, nrow(rv$po_items) > 0)
    display <- rv$po_items %>%
      mutate(Include = make_checkboxes(Include)) %>%
      select(Include, VENDOR_ID, VENDOR_NAME, VENDOR_MATERIAL_NUM,
             ITEM_DESCRIPTION, PO_UOM, MANUFACTURER_PART_NUM,
             PO_Count, Total_QTY, Total_Spend, Avg_Price, First_PO, Last_PO)
    datatable(display, escape = FALSE, selection = "none", rownames = FALSE,
              options = list(pageLength = 20, scrollX = TRUE,
                             columnDefs = list(list(targets = 0, className = "dt-center", width = "50px", orderable = FALSE)))
    ) %>%
      formatCurrency(c("Total_Spend", "Avg_Price"), digits = 2) %>%
      formatRound("Total_QTY", digits = 0)
  })
  
  observeEvent(input$toggle_include, {
    row <- input$toggle_include$row
    if (!is.null(row) && row >= 1 && row <= nrow(rv$po_items))
      rv$po_items$Include[row] <- !rv$po_items$Include[row]
  })
  
  observeEvent(input$btn_select_all, { req(rv$po_items); rv$po_items$Include <- TRUE })
  observeEvent(input$btn_deselect_all, { req(rv$po_items); rv$po_items$Include <- FALSE })
  
  observeEvent(input$btn_step2_back, { updateTabsetPanel(session, "nav", selected = "step1") })
  observeEvent(input$btn_step2_next, {
    req(rv$po_items, rv$po_raw)
    included <- rv$po_items %>% filter(Include == TRUE)
    if (nrow(included) == 0) {
      showNotification("Please include at least one item.", type = "warning"); return() }
    
    # String-coerced key matching to prevent type mismatch
    include_keys <- paste(as.character(included$VENDOR_ID),
                          as.character(included$VENDOR_MATERIAL_NUM),
                          as.character(included$PO_UOM), sep = "|||")
    rv$po_selected <- rv$po_raw %>%
      mutate(.k = paste(as.character(VENDOR_ID), as.character(VENDOR_MATERIAL_NUM),
                        as.character(PO_UOM), sep = "|||")) %>%
      filter(.k %in% include_keys) %>% select(-.k)
    
    cat(glue("  Step 2→3: {nrow(rv$po_selected)} of {nrow(rv$po_raw)} PO rows, ",
             "date range {min(rv$po_selected$PO_Date)} to {max(rv$po_selected$PO_Date)}\n"))
    
    filterable_cols <- setdiff(names(rv$po_selected),
                               c("Current_Unit_Price", "QTY", "Current_Ext_Price", "PO_Date"))
    updateSelectInput(session, "filter_col", choices = filterable_cols)
    
    rv$po_filtered <- rv$po_selected
    rv$filters <- list()
    updateTabsetPanel(session, "nav", selected = "step3")
  })
  
  
  # ════════════════════════════════════════════════════════════════════════
  # STEP 3: Extra Filtering (cascading)
  # ════════════════════════════════════════════════════════════════════════
  
  get_currently_filtered <- reactive({
    data <- rv$po_selected
    req(data)
    for (f in rv$filters)
      data <- data %>% filter(as.character(!!sym(f$column)) %in% f$values)
    data
  })
  
  output$new_filter_label <- renderText({
    glue("Add Filter {length(rv$filters) + 1}")
  })
  
  output$filter_values_ui <- renderUI({
    req(input$filter_col)
    data <- get_currently_filtered()
    req(nrow(data) > 0)
    vals <- data %>% pull(!!sym(input$filter_col)) %>% unique() %>% na.omit() %>%
      as.character() %>% sort()
    pickerInput("filter_vals", paste("Select values for", input$filter_col),
                choices = vals, selected = vals, multiple = TRUE,
                options = list(`actions-box` = TRUE, `live-search` = TRUE,
                               `count-selected-text` = "{0} of {1} selected"))
  })
  
  observeEvent(input$btn_add_filter, {
    req(input$filter_col, input$filter_vals)
    n <- length(rv$filters) + 1
    rv$filters[[n]] <- list(name = paste("Filter", n),
                            column = input$filter_col, values = input$filter_vals)
    rv$po_filtered <- get_currently_filtered()
    showNotification(glue("Filter {n}: {input$filter_col} ({length(input$filter_vals)} values). ",
                          "{nrow(rv$po_filtered)} rows remaining."), type = "message")
  })
  
  observeEvent(input$btn_remove_last_filter, {
    n <- length(rv$filters)
    if (n > 0) {
      removed <- rv$filters[[n]]
      rv$filters[[n]] <- NULL
      rv$po_filtered <- get_currently_filtered()
      showNotification(glue("Removed {removed$name}. {nrow(rv$po_filtered)} rows remaining."), type = "message")
    } else {
      showNotification("No filters to remove.", type = "warning")
    }
  })
  
  output$active_filters_display <- renderUI({
    if (length(rv$filters) == 0)
      return(div(style = "color:#999; font-style:italic;", "No filters applied yet."))
    tags$div(lapply(seq_along(rv$filters), function(i) {
      f <- rv$filters[[i]]; n_vals <- length(f$values)
      div(style = "background:#f0f4f8; padding:8px 12px; border-radius:4px; margin-bottom:6px; font-size:13px;",
          tags$strong(glue("Filter {i}: ")),
          tags$span(glue("{f$column} — {n_vals} value(s) selected")),
          if (n_vals <= 5) tags$span(style = "color:#666;", glue(" [{paste(f$values, collapse=', ')}]")))
    }))
  })
  
  output$filter_row_count <- renderText({
    data <- get_currently_filtered()
    req(data)
    total <- nrow(rv$po_selected)
    remaining <- nrow(data)
    n_filt <- length(rv$filters)
    
    mat <- rv$materials
    bl_s <- as.Date(mat$baseline_start[1]); bl_e <- as.Date(mat$baseline_end[1])
    tr_s <- as.Date(mat$tracking_start[1]); tr_e <- as.Date(mat$tracking_end[1])
    
    dated <- data %>% mutate(PO_Date = as.Date(PO_Date),
                             Period = case_when(PO_Date >= bl_s & PO_Date <= bl_e ~ 'Baseline',
                                                PO_Date >= tr_s & PO_Date <= tr_e ~ 'Tracking', TRUE ~ 'Outside'))
    n_bl <- sum(dated$Period == 'Baseline'); n_tr <- sum(dated$Period == 'Tracking')
    
    glue("{remaining} of {total} PO rows ({n_filt} filter(s))  |  ",
         "Baseline: {n_bl}  |  Tracking: {n_tr}  |  ",
         "BL: {bl_s} → {bl_e}  |  TR: {tr_s} → {tr_e}")
  })
  
  output$filtered_preview <- renderDT({ NULL })  # placeholder, replaced by tabs below
  
  # Helper: get period-assigned filtered data
  get_period_data <- reactive({
    data <- get_currently_filtered()
    req(data, nrow(data) > 0)
    mat <- rv$materials
    bl_s <- as.Date(mat$baseline_start[1]); bl_e <- as.Date(mat$baseline_end[1])
    tr_s <- as.Date(mat$tracking_start[1]); tr_e <- as.Date(mat$tracking_end[1])
    data %>%
      mutate(PO_Date = as.Date(PO_Date),
             Period = case_when(
               PO_Date >= bl_s & PO_Date <= bl_e ~ 'Baseline',
               PO_Date >= tr_s & PO_Date <= tr_e ~ 'Tracking',
               TRUE ~ 'Outside')) %>%
      filter(Period != 'Outside')
  })
  
  # ── Tab 1: Item Summary ──
  output$preview_item_summary <- renderDT({
    data <- get_period_data()
    if (is.null(data) || nrow(data) == 0)
      return(datatable(tibble(Message = "No PO rows in selected periods.")))
    
    # Use Current_Ext_Price if PO_SPEND doesn't exist
    if (!"PO_SPEND" %in% names(data) && "Current_Ext_Price" %in% names(data))
      data <- data %>% mutate(PO_SPEND = Current_Ext_Price)
    
    summary <- data %>%
      group_by(Period, VENDOR_ID, VENDOR_NAME, VENDOR_MATERIAL_NUM, ITEM_DESCRIPTION, PO_UOM) %>%
      summarise(
        PO_Count    = n(),
        Total_QTY   = sum(QTY, na.rm = TRUE),
        Total_Spend = sum(PO_SPEND, na.rm = TRUE),
        Avg_Price   = mean(Current_Unit_Price[Current_Unit_Price > 0], na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      arrange(Period, VENDOR_MATERIAL_NUM)
    
    dt <- datatable(summary, rownames = FALSE, filter = "top",
                    options = list(pageLength = 15, scrollX = TRUE))
    dt <- dt %>%
      formatCurrency(c("Total_Spend", "Avg_Price"), digits = 2) %>%
      formatRound("Total_QTY", digits = 0)
    dt
  })
  
  # ── Tab 2: PO Line Detail ──
  output$preview_po_lines <- renderDT({
    data <- get_period_data()
    if (is.null(data) || nrow(data) == 0)
      return(datatable(tibble(Message = "No PO rows in selected periods.")))
    
    if (!"PO_SPEND" %in% names(data) && "Current_Ext_Price" %in% names(data))
      data <- data %>% mutate(PO_SPEND = Current_Ext_Price)
    
    safe_cols <- intersect(
      c("Period", "PO_NUM1", "PO_NUM2", "PO_LINE",
        "VENDOR_ID", "VENDOR_NAME", "COMPANY_ID", "GR_SHIPTO",
        "VENDOR_MATERIAL_NUM", "ITEM_DESCRIPTION",
        "PO_QUANTITY", "PO_SPEND", "PO_UOM", "PO_Date"),
      names(data))
    
    dt <- datatable(data %>% select(any_of(safe_cols)), rownames = FALSE, filter = "top",
                    options = list(pageLength = 20, scrollX = TRUE))
    if ("PO_SPEND" %in% safe_cols) dt <- dt %>% formatCurrency("PO_SPEND", digits = 2)
    if ("PO_QUANTITY" %in% safe_cols) dt <- dt %>% formatRound("PO_QUANTITY", digits = 0)
    dt
  })
  
  observeEvent(input$btn_step3_back, { updateTabsetPanel(session, "nav", selected = "step2") })
  observeEvent(input$btn_step3_next, {
    # Sync po_filtered with the latest cascading filter state
    rv$po_filtered <- get_currently_filtered()
    cat(glue("  Step 3→4: po_filtered synced to {nrow(rv$po_filtered)} rows\n"))
    calculate_savings()
    updateTabsetPanel(session, "nav", selected = "step4")
  })
  
  
  # ════════════════════════════════════════════════════════════════════════
  # STEP 4: Savings Calculation
  # ════════════════════════════════════════════════════════════════════════
  
  calculate_savings <- function() {
    req(rv$po_filtered, rv$materials)
    po  <- rv$po_filtered
    mat <- rv$materials
    
    # Diagnostic: catch data loss between steps
    cat(glue("\n  ═══ calculate_savings() ═══\n"))
    cat(glue("  rv$po_raw rows:      {nrow(rv$po_raw)}\n"))
    cat(glue("  rv$po_selected rows: {if(!is.null(rv$po_selected)) nrow(rv$po_selected) else 'NULL'}\n"))
    cat(glue("  rv$po_filtered rows: {nrow(po)}\n"))
    cat(glue("  po_filtered date range: {min(po$PO_Date, na.rm=T)} to {max(po$PO_Date, na.rm=T)}\n"))
    cat(glue("  po_filtered unique VENDOR_MATERIAL_NUM: {paste(unique(po$VENDOR_MATERIAL_NUM), collapse=', ')}\n"))
    cat(glue("  Filters active: {length(rv$filters)}\n"))
    
    bl_s <- as.Date(mat$baseline_start[1]); bl_e <- as.Date(mat$baseline_end[1])
    tr_s <- as.Date(mat$tracking_start[1]); tr_e <- as.Date(mat$tracking_end[1])
    bl_days <- as.numeric(bl_e - bl_s) + 1
    tr_days <- as.numeric(tr_e - tr_s) + 1
    
    po_dated <- po %>%
      mutate(PO_Date = as.Date(PO_Date),
             Period = case_when(
               PO_Date >= bl_s & PO_Date <= bl_e ~ 'Baseline',
               PO_Date >= tr_s & PO_Date <= tr_e ~ 'Tracking',
               TRUE ~ 'Outside')) %>%
      filter(Period != 'Outside')
    
    n_bl <- sum(po_dated$Period == 'Baseline')
    n_tr <- sum(po_dated$Period == 'Tracking')
    cat(glue("  Savings: {nrow(po)} total → {n_bl} Baseline + {n_tr} Tracking\n"))
    cat(glue("  PO date range: {min(po$PO_Date)} to {max(po$PO_Date)}\n"))
    cat(glue("  Baseline: {bl_s} to {bl_e} | Tracking: {tr_s} to {tr_e}\n"))
    
    if (n_bl == 0 && n_tr == 0) {
      showNotification(glue("No PO rows in either period. PO dates: {min(po$PO_Date)} to {max(po$PO_Date)}"),
                       type = "warning", duration = 15)
      rv$savings <- tibble(); return()
    }
    
    # Build savings: simple group_by per period, then manual join
    # NO pivot_wider, NO dynamic column names — explicit and debuggable
    
    bl_agg <- po_dated %>% filter(Period == 'Baseline') %>%
      group_by(VENDOR_MATERIAL_NUM, ITEM_DESCRIPTION, VENDOR_NAME) %>%
      summarise(bl_pos = n(), bl_qty = sum(QTY, na.rm = TRUE),
                bl_spend = sum(Current_Ext_Price, na.rm = TRUE), .groups = 'drop')
    
    tr_agg <- po_dated %>% filter(Period == 'Tracking') %>%
      group_by(VENDOR_MATERIAL_NUM, ITEM_DESCRIPTION, VENDOR_NAME) %>%
      summarise(tr_pos = n(), tr_qty = sum(QTY, na.rm = TRUE),
                tr_spend = sum(Current_Ext_Price, na.rm = TRUE), .groups = 'drop')
    
    # All unique items
    all_items <- po_dated %>% distinct(VENDOR_MATERIAL_NUM, ITEM_DESCRIPTION, VENDOR_NAME)
    
    savings <- all_items %>%
      left_join(bl_agg, by = c("VENDOR_MATERIAL_NUM", "ITEM_DESCRIPTION", "VENDOR_NAME")) %>%
      left_join(tr_agg, by = c("VENDOR_MATERIAL_NUM", "ITEM_DESCRIPTION", "VENDOR_NAME")) %>%
      mutate(
        # Replace NA with 0 for all numeric cols
        bl_pos   = replace_na(bl_pos, 0),
        bl_qty   = replace_na(bl_qty, 0),
        bl_spend = replace_na(bl_spend, 0),
        tr_pos   = replace_na(tr_pos, 0),
        tr_qty   = replace_na(tr_qty, 0),
        tr_spend = replace_na(tr_spend, 0),
        # Compute derived
        bl_days     = bl_days,
        tr_days     = tr_days,
        bl_daily    = if_else(bl_days > 0, bl_spend / bl_days, 0),
        tr_daily    = if_else(tr_days > 0, tr_spend / tr_days, 0),
        pct_change  = if_else(bl_daily > 0, (tr_daily - bl_daily) / bl_daily,
                              if_else(tr_daily > 0, -1, NA_real_)),
        monthly_sav = (bl_daily - tr_daily) * 365 / 12,
        annual_sav  = (bl_daily - tr_daily) * 365
      ) %>%
      arrange(desc(annual_sav))
    
    # Diagnostic: print the full result
    cat("  ── Savings tibble ──\n")
    print(as.data.frame(savings))
    
    rv$savings <- savings
    
    showNotification(glue("Savings: {nrow(savings)} items. {n_bl} BL + {n_tr} TR POs."), type = "message")
  }
  
  # ── Results display ──
  output$total_annual_savings <- renderText({
    req(rv$savings, nrow(rv$savings) > 0)
    paste0("$", formatC(round(sum(rv$savings$annual_sav, na.rm = TRUE)),
                        format = "f", digits = 0, big.mark = ","))
  })
  
  output$total_monthly_savings <- renderText({
    req(rv$savings, nrow(rv$savings) > 0)
    paste0("$", formatC(round(sum(rv$savings$monthly_sav, na.rm = TRUE)),
                        format = "f", digits = 0, big.mark = ","))
  })
  
  output$items_count <- renderText({
    req(rv$savings, nrow(rv$savings) > 0)
    sum(rv$savings$annual_sav > 0)
  })
  
  output$savings_table <- renderDT({
    req(rv$savings, nrow(rv$savings) > 0)
    display <- rv$savings %>% select(
      Material = VENDOR_MATERIAL_NUM, Description = ITEM_DESCRIPTION, Vendor = VENDOR_NAME,
      `BL POs` = bl_pos, `BL Qty` = bl_qty,
      `BL Spend` = bl_spend, `BL Days` = bl_days,
      `BL $/Day` = bl_daily,
      `TR POs` = tr_pos, `TR Qty` = tr_qty,
      `TR Spend` = tr_spend, `TR Days` = tr_days,
      `TR $/Day` = tr_daily,
      `Change %` = pct_change, `Monthly $` = monthly_sav, `Annual $` = annual_sav)
    
    datatable(display, rownames = FALSE, filter = "top",
              options = list(pageLength = 25, scrollX = TRUE, order = list(list(15, 'desc')))) %>%
      formatCurrency(c("BL Spend", "BL $/Day", "TR Spend", "TR $/Day", "Monthly $", "Annual $"), digits = 2) %>%
      formatPercentage("Change %", 1) %>% formatRound(c("BL Qty", "TR Qty"), 0)
  })
  
  # ── Charts (interactive plotly) ──
  output$chart_item_comparison <- renderPlotly({
    req(rv$savings, nrow(rv$savings) > 0)
    
    plot_data <- rv$savings %>%
      mutate(Label = str_trunc(paste0(VENDOR_MATERIAL_NUM, " — ", ITEM_DESCRIPTION), 40),
             delta = bl_daily - tr_daily) %>%
      slice_max(abs(delta), n = 15) %>%
      arrange(delta)
    
    plot_ly(plot_data, y = ~reorder(Label, delta)) %>%
      add_bars(x = ~bl_daily, name = "Baseline",
               marker = list(color = "#002855"),
               hovertemplate = "<b>%{y}</b><br>Baseline: $%{x:,.2f}/day<extra></extra>") %>%
      add_bars(x = ~tr_daily, name = "Tracking",
               marker = list(color = "#17a2b8"),
               hovertemplate = "<b>%{y}</b><br>Tracking: $%{x:,.2f}/day<extra></extra>") %>%
      layout(
        barmode = "group",
        xaxis = list(title = "Avg Daily Spend ($)", tickformat = "$,.0f"),
        yaxis = list(title = ""),
        legend = list(orientation = "h", x = 0.3, y = 1.12),
        margin = list(l = 200),
        plot_bgcolor = "white", paper_bgcolor = "white"
      )
  })
  
  output$chart_monthly_trend <- renderPlotly({
    req(rv$po_filtered, rv$materials)
    
    mat <- rv$materials
    bl_s <- as.Date(mat$baseline_start[1]); bl_e <- as.Date(mat$baseline_end[1])
    tr_s <- as.Date(mat$tracking_start[1]); tr_e <- as.Date(mat$tracking_end[1])
    
    trend <- rv$po_filtered %>%
      mutate(PO_Date = as.Date(PO_Date),
             Year_Month = floor_date(PO_Date, "month")) %>%
      group_by(Year_Month) %>%
      summarise(Total_Spend = sum(Current_Ext_Price, na.rm = TRUE),
                Total_QTY   = sum(QTY, na.rm = TRUE),
                PO_Count    = n(), .groups = 'drop') %>%
      mutate(
        Period = case_when(
          Year_Month >= floor_date(bl_s, "month") & Year_Month <= bl_e ~ "Baseline",
          Year_Month >= floor_date(tr_s, "month") & Year_Month <= tr_e ~ "Tracking",
          TRUE ~ "Outside"
        ),
        Color = case_when(Period == "Baseline" ~ "#002855",
                          Period == "Tracking" ~ "#17a2b8",
                          TRUE ~ "#ccc"),
        Month_Label = format(Year_Month, "%b %y")
      )
    
    plot_ly(trend) %>%
      add_bars(x = ~Year_Month, y = ~Total_Spend, color = ~Period,
               colors = c("Baseline" = "#002855", "Tracking" = "#17a2b8", "Outside" = "#ccc"),
               text = ~paste0("$", formatC(Total_Spend, format = "f", digits = 0, big.mark = ","),
                              "\n", PO_Count, " POs\n", Total_QTY, " units"),
               hovertemplate = "<b>%{x|%b %Y}</b><br>%{text}<extra></extra>") %>%
      # Baseline window shading
      layout(
        shapes = list(
          list(type = "rect", x0 = bl_s, x1 = bl_e, y0 = 0, y1 = 1,
               yref = "paper", fillcolor = "#002855", opacity = 0.05,
               line = list(width = 0)),
          list(type = "rect", x0 = tr_s, x1 = tr_e, y0 = 0, y1 = 1,
               yref = "paper", fillcolor = "#17a2b8", opacity = 0.05,
               line = list(width = 0))
        ),
        xaxis = list(title = "", tickformat = "%b %y", dtick = "M2"),
        yaxis = list(title = "Monthly Spend ($)", tickformat = "$,.0f"),
        legend = list(orientation = "h", x = 0.2, y = 1.12),
        plot_bgcolor = "white", paper_bgcolor = "white",
        bargap = 0.15
      )
  })
  
  # ── Download with pivot tables ──
  output$download_results <- downloadHandler(
    filename = function() paste0("PrefConnect_Savings_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content  = function(file) {
      wb <- createWorkbook()
      hdr <- createStyle(fontName = 'Arial', fontSize = 11, fontColour = '#FFFFFF',
                         fgFill = '#002855', halign = 'center', textDecoration = 'bold',
                         border = 'TopBottomLeftRight')
      dol <- createStyle(numFmt = '$#,##0.00')
      pct <- createStyle(numFmt = '0.0%')
      num <- createStyle(numFmt = '#,##0')
      
      write_tab <- function(wb, name, df, mc = NULL, pc = NULL, nc = NULL) {
        addWorksheet(wb, name)
        writeDataTable(wb, name, x = df, tableStyle = 'TableStyleMedium2')
        addStyle(wb, name, hdr, rows = 1, cols = 1:ncol(df), gridExpand = TRUE)
        setColWidths(wb, name, cols = 1:ncol(df), widths = 'auto')
        freezePane(wb, name, firstRow = TRUE)
        nr <- nrow(df) + 1
        if (!is.null(mc)) addStyle(wb, name, dol, rows = 2:nr, cols = mc, gridExpand = TRUE, stack = TRUE)
        if (!is.null(pc)) addStyle(wb, name, pct, rows = 2:nr, cols = pc, gridExpand = TRUE, stack = TRUE)
        if (!is.null(nc)) addStyle(wb, name, num, rows = 2:nr, cols = nc, gridExpand = TRUE, stack = TRUE)
      }
      
      # Tab 1: Savings Detail
      if (!is.null(rv$savings) && nrow(rv$savings) > 0) {
        sav_out <- rv$savings %>%
          select(Material = VENDOR_MATERIAL_NUM, Description = ITEM_DESCRIPTION, Vendor = VENDOR_NAME,
                 `BL POs` = bl_pos, `BL Qty` = bl_qty,
                 `BL Spend` = bl_spend, `BL $/Day` = bl_daily,
                 `TR POs` = tr_pos, `TR Qty` = tr_qty,
                 `TR Spend` = tr_spend, `TR $/Day` = tr_daily,
                 `Change %` = pct_change, `Monthly $` = monthly_sav, `Annual $` = annual_sav)
        write_tab(wb, "Savings_Detail", sav_out,
                  mc = c(6,7,10,11,13,14), pc = 12, nc = c(4,5,8,9))
      }
      
      # Tab 2: Pivot by Vendor
      if (!is.null(rv$savings) && nrow(rv$savings) > 0) {
        pivot_vendor <- rv$savings %>%
          group_by(Vendor = VENDOR_NAME) %>%
          summarise(Items = n(),
                    BL_Daily_Spend = sum(bl_daily, na.rm = TRUE),
                    TR_Daily_Spend = sum(tr_daily, na.rm = TRUE),
                    Monthly_Savings = sum(monthly_sav, na.rm = TRUE),
                    Annual_Savings  = sum(annual_sav, na.rm = TRUE),
                    .groups = 'drop') %>%
          mutate(Pct_Change = if_else(BL_Daily_Spend > 0,
                                      (TR_Daily_Spend - BL_Daily_Spend) / BL_Daily_Spend, NA_real_)) %>%
          arrange(desc(Annual_Savings))
        write_tab(wb, "Pivot_By_Vendor", pivot_vendor,
                  mc = c(3,4,5,6), pc = 7, nc = 2)
      }
      
      # Tab 3: Monthly Trend
      if (!is.null(rv$po_filtered) && nrow(rv$po_filtered) > 0) {
        mat <- rv$materials
        bl_s <- as.Date(mat$baseline_start[1]); bl_e <- as.Date(mat$baseline_end[1])
        tr_s <- as.Date(mat$tracking_start[1]); tr_e <- as.Date(mat$tracking_end[1])
        
        monthly <- rv$po_filtered %>%
          mutate(PO_Date = as.Date(PO_Date),
                 Year_Month = format(floor_date(PO_Date, "month"), "%Y-%m")) %>%
          group_by(Year_Month) %>%
          summarise(PO_Count = n(),
                    Total_QTY = sum(QTY, na.rm = TRUE),
                    Total_Spend = sum(Current_Ext_Price, na.rm = TRUE),
                    .groups = 'drop') %>%
          mutate(Period = case_when(
            Year_Month >= format(bl_s, "%Y-%m") & Year_Month <= format(bl_e, "%Y-%m") ~ "Baseline",
            Year_Month >= format(tr_s, "%Y-%m") & Year_Month <= format(tr_e, "%Y-%m") ~ "Tracking",
            TRUE ~ "Outside"
          )) %>%
          arrange(Year_Month)
        write_tab(wb, "Monthly_Trend", monthly, mc = 4, nc = 2:3)
      }
      
      # Tab 4: Pivot by Item × Period (wide format)
      if (!is.null(rv$po_filtered) && nrow(rv$po_filtered) > 0) {
        mat <- rv$materials
        bl_s <- as.Date(mat$baseline_start[1]); bl_e <- as.Date(mat$baseline_end[1])
        tr_s <- as.Date(mat$tracking_start[1]); tr_e <- as.Date(mat$tracking_end[1])
        
        item_period <- rv$po_filtered %>%
          mutate(PO_Date = as.Date(PO_Date),
                 Period = case_when(
                   PO_Date >= bl_s & PO_Date <= bl_e ~ "Baseline",
                   PO_Date >= tr_s & PO_Date <= tr_e ~ "Tracking",
                   TRUE ~ "Outside")) %>%
          filter(Period != "Outside") %>%
          group_by(VENDOR_MATERIAL_NUM, ITEM_DESCRIPTION, VENDOR_NAME, Period) %>%
          summarise(PO_Count = n(), Total_QTY = sum(QTY, na.rm = TRUE),
                    Total_Spend = sum(Current_Ext_Price, na.rm = TRUE), .groups = 'drop') %>%
          pivot_wider(id_cols = c(VENDOR_MATERIAL_NUM, ITEM_DESCRIPTION, VENDOR_NAME),
                      names_from = Period,
                      values_from = c(PO_Count, Total_QTY, Total_Spend),
                      values_fill = 0)
        
        for (s in c("_Baseline", "_Tracking"))
          for (p in c("PO_Count", "Total_QTY", "Total_Spend")) {
            cn <- paste0(p, s); if (!cn %in% names(item_period)) item_period[[cn]] <- 0 }
        
        item_period <- item_period %>%
          mutate(Spend_Delta = Total_Spend_Baseline - Total_Spend_Tracking) %>%
          arrange(desc(Spend_Delta))
        
        write_tab(wb, "Pivot_Item_Period", item_period,
                  mc = which(grepl("Spend", names(item_period))),
                  nc = which(grepl("Count|QTY", names(item_period))))
      }
      
      # Tab 5: Materials Input
      addWorksheet(wb, "Materials_Input")
      writeDataTable(wb, "Materials_Input", rv$materials, tableStyle = "TableStyleMedium2")
      
      # Tab 6: PO Raw (filtered)
      if (!is.null(rv$po_filtered) && nrow(rv$po_filtered) > 0) {
        addWorksheet(wb, "PO_Raw")
        writeDataTable(wb, "PO_Raw", rv$po_filtered, tableStyle = "TableStyleLight1")
        freezePane(wb, "PO_Raw", firstRow = TRUE)
      }
      
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # Navigation
  observeEvent(input$btn_step4_back, { updateTabsetPanel(session, "nav", selected = "step3") })
  observeEvent(input$btn_restart, {
    rv$materials <- NULL; rv$po_raw <- NULL; rv$po_items <- NULL
    rv$po_selected <- NULL; rv$po_filtered <- NULL; rv$po_with_periods <- NULL
    rv$filters <- list(); rv$savings <- NULL
    updateTabsetPanel(session, "nav", selected = "step1")
  })
}


shinyApp(ui, server)