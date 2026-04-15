# PMDA eCTD -- Japanese Text Handler
#
# Shiny app that ingests SDTM/ADaM datasets containing Japanese text, replaces
# Japanese values with a compliant placeholder string for the English-language
# folder (sdtm/ or adam/), and preserves the originals in the *_j folder
# (sdtm_j/ or adam_j/). Output is available as a ZIP download or by writing to
# a local directory. A per-dataset audit report records every column replaced.

# ---- UTF-8 setup -------------------------------------------------------------
# R >= 4.2 on Windows uses UTF-8 natively. Set CTYPE explicitly for safety.
suppressWarnings({
  if (.Platform$OS.type == "windows") {
    try(Sys.setlocale("LC_CTYPE", ".UTF-8"), silent = TRUE)
  } else {
    try(Sys.setlocale("LC_ALL", "en_US.UTF-8"), silent = TRUE)
  }
})
options(encoding = "UTF-8")

# ---- Packages ----------------------------------------------------------------
library(shiny)
library(bslib)
library(haven)
library(readr)
library(DT)
library(zip)

source("R/processing.R")

# ---- Helpers -----------------------------------------------------------------
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Make a safe Shiny input ID from an arbitrary filename.
safe_id <- function(nm) paste0("f_", gsub("[^A-Za-z0-9_]", "_", nm))

# ---- Theme -------------------------------------------------------------------
app_theme <- bs_theme(
  version      = 5,
  bootswatch   = "flatly",
  primary      = "#1f4e79",
  base_font    = font_google("Inter"),
  heading_font = font_google("Inter"),
  "card-border-radius" = "0.75rem",
  "btn-border-radius"  = "0.5rem"
)

app_css <- HTML("
  .small-note { color: #6b7280; font-size: 0.85em; margin-top: 0.25rem; }
  .status-ok  { color: #1a7f37; font-weight: 500; }
  .status-err { color: #b42318; font-weight: 500; }
  .section-lead { color: #4b5563; margin-bottom: 1rem; }
  .badge-soft {
    display: inline-block; padding: 0.15rem 0.55rem; border-radius: 999px;
    font-size: 0.75em; font-weight: 500; background: #eef2ff; color: #3730a3;
    margin-right: 0.25rem;
  }
  .badge-soft.adam { background: #ecfdf5; color: #065f46; }
  .badge-soft.raw  { background: #fff7ed; color: #9a3412; }
  .kpi-num { font-size: 1.6rem; font-weight: 600; color: #1f4e79; line-height: 1; }
  .kpi-lbl { font-size: 0.8rem; color: #6b7280; text-transform: uppercase; letter-spacing: 0.04em; }
  .welcome-card h3 { margin-top: 0; }
  .dataTables_wrapper { font-size: 0.9em; }
  .nav-tabs .nav-link.active { font-weight: 600; }
")

# ---- UI ----------------------------------------------------------------------
ui <- page_sidebar(
  title = "PMDA eCTD Japanese Text Handler",
  theme = app_theme,
  fillable = TRUE,

  tags$head(tags$style(app_css)),

  sidebar = sidebar(
    width = 360,
    open = "always",
    title = NULL,

    card(
      card_header("1. Upload"),
      fileInput("files", NULL,
                multiple  = TRUE,
                accept    = c(".sas7bdat", ".xpt", ".csv"),
                buttonLabel = "Browse files",
                placeholder = "No files selected"),
      p(class = "small-note",
        "Accepts .sas7bdat, .xpt, .csv. Multiple files per session."),
      tags$hr(style = "margin: 0.5rem 0;"),
      tags$div(
        tags$div(strong("Sample datasets:"), style = "margin-bottom: 0.35rem;"),
        downloadLink("download_sample_qs",
                     "\u2193 qs_sample.xpt (SDTM, Japanese QSTEST/QSTESTCD)"),
        tags$br(),
        downloadLink("download_sample_ae",
                     "\u2193 ae_sample.xpt (SDTM, Japanese AETERM)")
      )
    ),

    card(
      card_header("2. Output format"),
      radioButtons("output_format", NULL,
                   choices = c("XPT (.xpt) \u2014 recommended" = "xpt",
                               "SAS (.sas7bdat)"               = "sas7bdat",
                               "CSV (.csv)"                    = "csv"),
                   selected = "xpt"),
      p(class = "small-note",
        "XPT is the PMDA-accepted transport format. SAS7BDAT write is ",
        "experimental in haven and may not round-trip to SAS perfectly.")
    ),

    card(
      card_header("3. Export"),
      downloadButton("download_zip", "Download ZIP",
                     class = "btn-primary", icon = icon("download")),
      tags$br(), tags$br(),
      textInput("target_dir",
                "Or write to directory:",
                width = "100%",
                placeholder = "C:/path/to/output"),
      actionButton("write_dir", "Write to directory",
                   icon = icon("folder-open")),
      tags$br(), tags$br(),
      uiOutput("write_status")
    )
  ),

  uiOutput("main_content")
)

# ---- Server ------------------------------------------------------------------
server <- function(input, output, session) {

  files_data <- reactiveVal(list())

  # Sample dataset downloads.
  make_sample_handler <- function(fname) {
    downloadHandler(
      filename = function() fname,
      content  = function(file) {
        src <- file.path("data", fname)
        if (!file.exists(src)) {
          stop(sprintf("Sample file %s not found. Run data/generate_sample.R.",
                       fname))
        }
        file.copy(src, file, overwrite = TRUE)
      },
      contentType = "application/octet-stream"
    )
  }
  output$download_sample_qs <- make_sample_handler("qs_sample.xpt")
  output$download_sample_ae <- make_sample_handler("ae_sample.xpt")

  # Load uploaded files.
  observeEvent(input$files, {
    req(input$files)
    loaded <- files_data()
    for (i in seq_len(nrow(input$files))) {
      nm <- input$files$name[i]
      dp <- input$files$datapath[i]
      df <- tryCatch(read_dataset(dp), error = function(e) e)
      if (inherits(df, "error")) {
        showNotification(
          paste0("Failed to read ", nm, ": ", conditionMessage(df)),
          type = "error", duration = 8
        )
        next
      }
      loaded[[nm]] <- list(
        df      = df,
        jp_cols = detect_japanese_columns(df),
        domain  = domain_from_name(nm),
        class   = infer_class(nm)
      )
    }
    files_data(loaded)
  })

  # Per-file processed view (selection, class, original, placeholder).
  current_state <- reactive({
    fd <- files_data()
    if (length(fd) == 0) return(NULL)
    st <- list()
    for (nm in names(fd)) {
      info <- fd[[nm]]
      sid  <- safe_id(nm)
      sel  <- input[[paste0("jp_", sid)]] %||% info$jp_cols
      cls  <- input[[paste0("class_", sid)]] %||% info$class
      st[[nm]] <- list(
        info        = info,
        selected    = sel,
        class       = cls,
        placeholder = replace_japanese(info$df, sel)
      )
    }
    st
  })

  # Column-level summary across all files (per current selections).
  unified_report <- reactive({
    st <- current_state()
    if (is.null(st)) return(NULL)
    parts <- list()
    for (nm in names(st)) {
      e <- st[[nm]]
      rep <- build_report(e$info$df, e$placeholder, e$selected,
                          dataset = nm, class = e$class,
                          domain = e$info$domain)
      if (!is.null(rep) && nrow(rep) > 0) parts[[nm]] <- rep
    }
    if (length(parts) == 0) return(NULL)
    do.call(rbind, parts)
  })

  # Row-level audit log (one row per actual change) across all files.
  unified_row_audit <- reactive({
    st <- current_state()
    if (is.null(st)) return(NULL)
    ts <- Sys.time()
    parts <- list()
    for (nm in names(st)) {
      e <- st[[nm]]
      rows <- build_row_audit(e$info$df, e$placeholder, e$selected,
                              dataset = nm, class = e$class,
                              domain = e$info$domain, timestamp = ts)
      if (!is.null(rows) && nrow(rows) > 0) parts[[nm]] <- rows
    }
    if (length(parts) == 0) return(NULL)
    do.call(rbind, parts)
  })

  # Session metadata (for the bundle/write-to-dir output).
  build_session_meta_text <- function() {
    st <- current_state()
    files_summary <- lapply(names(st %||% list()), function(nm) {
      e <- st[[nm]]
      list(name = nm, class = e$class, domain = e$info$domain,
           rows = nrow(e$info$df), cols = ncol(e$info$df),
           jp_cols = length(e$selected))
    })
    build_session_metadata(files_summary)
  }

  # ----- Main content ---------------------------------------------------------
  output$main_content <- renderUI({
    fd <- files_data()
    if (length(fd) == 0) {
      return(
        card(
          class = "welcome-card",
          card_body(
            h3("Welcome"),
            p(class = "section-lead",
              "Upload SDTM, ADaM, or raw datasets containing Japanese text. ",
              "The app detects Japanese columns automatically, lets you ",
              "confirm the selection, and exports two folders per class:"),
            tags$ul(
              tags$li(tags$b("sdtm / adam / raw"),
                      " -- English-compliant placeholders"),
              tags$li(tags$b("sdtm_j / adam_j / raw_j"),
                      " -- original Japanese text preserved")
            ),
            p(class = "small-note",
              "Don't have a file handy? Use the sample QS dataset link in the ",
              "sidebar to try the workflow.")
          )
        )
      )
    }

    # One tab per file, plus a Report tab.
    file_tabs <- lapply(names(fd), function(nm) {
      info <- fd[[nm]]
      sid  <- safe_id(nm)
      char_cols <- names(info$df)[vapply(info$df, is.character, logical(1))]
      cls_badge_class <- switch(info$class,
        adam = "badge-soft adam",
        raw  = "badge-soft raw",
        "badge-soft"
      )

      nav_panel(
        title = nm,
        layout_columns(
          col_widths = c(4, 8),
          card(
            card_header("Configuration"),
            card_body(
              div(
                span(class = cls_badge_class, toupper(info$class)),
                span(class = "badge-soft", paste("Domain:", info$domain)),
                span(class = "badge-soft",
                     paste0(nrow(info$df), " rows \u00d7 ", ncol(info$df), " cols"))
              ),
              tags$hr(),
              selectInput(
                paste0("class_", sid), "Target folder class",
                choices  = c("SDTM" = "sdtm", "ADaM" = "adam", "Raw" = "raw"),
                selected = info$class
              ),
              p(class = "small-note",
                "Raw datasets are split into ",
                tags$code("raw/"), " (placeholder) and ",
                tags$code("raw_j/"), " (originals), the same pattern as sdtm/adam."),
              checkboxGroupInput(
                paste0("jp_", sid),
                "Japanese columns to replace",
                choices  = char_cols,
                selected = info$jp_cols
              ),
              p(class = "small-note",
                "Checked columns are replaced with placeholders in the English folder. ",
                "Originals are preserved in the *_j folder.")
            )
          ),
          card(
            card_header("Preview"),
            card_body(
              navset_tab(
                nav_panel("Original",
                          DT::dataTableOutput(paste0("prev_", sid))),
                nav_panel("Placeholder",
                          DT::dataTableOutput(paste0("prevp_", sid))),
                nav_panel("Column summary",
                          DT::dataTableOutput(paste0("report_", sid))),
                nav_panel("Row audit",
                          DT::dataTableOutput(paste0("rowaudit_", sid)))
              )
            )
          )
        )
      )
    })

    report_tab <- nav_panel(
      title = "Summary",
      icon  = icon("clipboard-list"),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        fill = FALSE,
        uiOutput("kpi_files"),
        uiOutput("kpi_columns"),
        uiOutput("kpi_rows"),
        uiOutput("kpi_unique")
      ),
      card(
        card_header(
          "Column summary",
          div(style = "float: right;",
              downloadButton("download_report", "Download CSV",
                             class = "btn-sm btn-outline-primary"))
        ),
        card_body(
          p(class = "section-lead",
            "One row per column containing Japanese text. Shows how many rows ",
            "were affected, how the column was handled, and an example ",
            "original-to-replacement pair."),
          DT::dataTableOutput("report_table")
        )
      ),
      card(
        card_header(
          "Row-level audit log (GxP)",
          div(style = "float: right;",
              downloadButton("download_rowaudit", "Download CSV",
                             class = "btn-sm btn-outline-primary"))
        ),
        card_body(
          p(class = "section-lead",
            "One row per field change, with subject key (USUBJID), sequence ",
            "(xxSEQ), column, original value, replacement value, rule applied, ",
            "timestamp, and user. This is the traceability record for ",
            "each replacement."),
          DT::dataTableOutput("rowaudit_table")
        )
      )
    )

    do.call(navset_card_tab,
            c(list(id = "file_tabset"), list(report_tab), file_tabs))
  })

  # ----- Per-file previews + per-file report ---------------------------------
  observe({
    fd <- files_data()
    for (nm in names(fd)) {
      local({
        nm_local  <- nm
        sid_local <- safe_id(nm_local)
        info      <- fd[[nm_local]]

        output[[paste0("prev_", sid_local)]] <- DT::renderDataTable({
          DT::datatable(
            utils::head(info$df, 15),
            options = list(scrollX = TRUE, dom = "t", pageLength = 15),
            rownames = FALSE, class = "stripe hover compact"
          )
        })

        output[[paste0("prevp_", sid_local)]] <- DT::renderDataTable({
          sel <- input[[paste0("jp_", sid_local)]] %||% character(0)
          placeholder_df <- replace_japanese(info$df, sel)
          DT::datatable(
            utils::head(placeholder_df, 15),
            options = list(scrollX = TRUE, dom = "t", pageLength = 15),
            rownames = FALSE, class = "stripe hover compact"
          )
        })

        output[[paste0("report_", sid_local)]] <- DT::renderDataTable({
          sel <- input[[paste0("jp_", sid_local)]] %||% info$jp_cols
          cls <- input[[paste0("class_", sid_local)]] %||% info$class
          placeholder_df <- replace_japanese(info$df, sel)
          rep <- build_report(info$df, placeholder_df, sel,
                              dataset = nm_local, class = cls,
                              domain = info$domain)
          if (is.null(rep) || nrow(rep) == 0) {
            return(DT::datatable(
              data.frame(Note = "No Japanese text detected in this dataset."),
              options = list(dom = "t"), rownames = FALSE
            ))
          }
          # Show a per-dataset subset (drop redundant columns).
          rep_view <- rep[, c("column", "rows_with_jp", "unique_jp_values",
                              "handling", "example")]
          names(rep_view) <- c("Column", "Rows with JP", "Unique JP values",
                               "Handling", "Example (original -> placeholder)")
          DT::datatable(
            rep_view,
            options = list(scrollX = TRUE, pageLength = 10, dom = "tip"),
            rownames = FALSE, class = "stripe hover compact"
          )
        })

        output[[paste0("rowaudit_", sid_local)]] <- DT::renderDataTable({
          sel <- input[[paste0("jp_", sid_local)]] %||% info$jp_cols
          cls <- input[[paste0("class_", sid_local)]] %||% info$class
          placeholder_df <- replace_japanese(info$df, sel)
          rows <- build_row_audit(info$df, placeholder_df, sel,
                                  dataset = nm_local, class = cls,
                                  domain = info$domain)
          if (is.null(rows) || nrow(rows) == 0) {
            return(DT::datatable(
              data.frame(Note = "No replacements performed for this dataset."),
              options = list(dom = "t"), rownames = FALSE
            ))
          }
          view <- rows[, c("row", "usubjid", "seq", "column",
                           "original_value", "replacement_value", "rule")]
          names(view) <- c("Row", "USUBJID", "SEQ", "Column",
                           "Original", "Replacement", "Rule")
          DT::datatable(
            view,
            options = list(scrollX = TRUE, pageLength = 15, dom = "ftip"),
            rownames = FALSE, filter = "top",
            class = "stripe hover compact"
          )
        })
      })
    }
  })

  # ----- Summary tab ---------------------------------------------------------
  kpi_tile <- function(value, label) {
    card(card_body(
      div(class = "kpi-num", value),
      div(class = "kpi-lbl", label)
    ))
  }

  output$kpi_files <- renderUI({
    kpi_tile(length(files_data()), "Files")
  })
  output$kpi_columns <- renderUI({
    rep <- unified_report()
    kpi_tile(if (is.null(rep)) 0 else nrow(rep), "JP columns")
  })
  output$kpi_rows <- renderUI({
    rep <- unified_report()
    kpi_tile(if (is.null(rep)) 0 else sum(rep$rows_with_jp), "JP rows total")
  })
  output$kpi_unique <- renderUI({
    rep <- unified_report()
    kpi_tile(if (is.null(rep)) 0 else sum(rep$unique_jp_values),
             "Unique JP values")
  })

  output$report_table <- DT::renderDataTable({
    rep <- unified_report()
    if (is.null(rep)) {
      return(DT::datatable(
        data.frame(Note = "No Japanese text detected."),
        options = list(dom = "t"), rownames = FALSE
      ))
    }
    names(rep) <- c("Dataset", "Class", "Domain", "Column",
                    "Rows with JP", "Unique JP values", "Handling",
                    "Example (original -> placeholder)")
    DT::datatable(
      rep,
      options = list(scrollX = TRUE, pageLength = 15, dom = "ftip"),
      rownames = FALSE, filter = "top",
      class = "stripe hover compact"
    )
  })

  output$download_report <- downloadHandler(
    filename = function() {
      paste0("pmda_ectd_summary_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      rep <- unified_report()
      if (is.null(rep)) {
        readr::write_csv(data.frame(note = "No Japanese text detected."), file)
      } else {
        readr::write_csv(rep, file)
      }
    }
  )

  output$rowaudit_table <- DT::renderDataTable({
    rows <- unified_row_audit()
    if (is.null(rows)) {
      return(DT::datatable(
        data.frame(Note = "No replacements performed."),
        options = list(dom = "t"), rownames = FALSE
      ))
    }
    names(rows) <- c("Timestamp", "User", "Dataset", "Class", "Domain",
                     "Row", "USUBJID", "SEQ", "Column",
                     "Original", "Replacement", "Rule")
    DT::datatable(
      rows,
      options = list(scrollX = TRUE, pageLength = 20, dom = "ftip"),
      rownames = FALSE, filter = "top",
      class = "stripe hover compact"
    )
  })

  output$download_rowaudit <- downloadHandler(
    filename = function() {
      paste0("pmda_ectd_rowaudit_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      rows <- unified_row_audit()
      if (is.null(rows)) {
        readr::write_csv(data.frame(note = "No replacements performed."), file)
      } else {
        readr::write_csv(rows, file)
      }
    }
  )

  # ----- Export --------------------------------------------------------------
  build_output <- reactive({
    fd <- files_data()
    if (length(fd) == 0) return(NULL)
    out <- list()
    for (nm in names(fd)) {
      info <- fd[[nm]]
      sid  <- safe_id(nm)
      sel  <- input[[paste0("jp_", sid)]] %||% character(0)
      cls  <- input[[paste0("class_", sid)]] %||% info$class
      out[[nm]] <- list(
        original    = info$df,
        placeholder = replace_japanese(info$df, sel),
        class       = cls,
        name_base   = tools::file_path_sans_ext(nm)
      )
    }
    out
  })

  write_outputs <- function(root, ext) {
    out <- build_output()
    if (is.null(out)) return(invisible(FALSE))
    for (nm in names(out)) {
      entry <- out[[nm]]
      write_pair(entry$original, entry$placeholder,
                 root = root, class = entry$class,
                 name_base = entry$name_base, ext = ext)
    }
    # Drop GxP audit artifacts alongside the folders.
    audit_dir <- file.path(root, "audit")
    dir.create(audit_dir, showWarnings = FALSE, recursive = TRUE)

    rep <- unified_report()
    if (!is.null(rep)) {
      readr::write_csv(rep, file.path(audit_dir, "column_summary.csv"))
    }
    rows <- unified_row_audit()
    if (!is.null(rows)) {
      readr::write_csv(rows, file.path(audit_dir, "row_audit_log.csv"))
    }
    writeLines(build_session_meta_text(),
               con = file.path(audit_dir, "session_metadata.txt"))

    invisible(TRUE)
  }

  output$download_zip <- downloadHandler(
    filename = function() {
      paste0("pmda_ectd_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip")
    },
    content = function(file) {
      req(length(files_data()) > 0)
      tmp <- tempfile("pmda_")
      dir.create(tmp)
      on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
      if (!isTRUE(write_outputs(tmp, input$output_format))) {
        stop("Nothing to export.")
      }
      old_wd <- setwd(tmp)
      on.exit(setwd(old_wd), add = TRUE)
      zip::zip(zipfile = file, files = list.files("."), recurse = TRUE)
    }
  )

  observeEvent(input$write_dir, {
    td <- input$target_dir
    if (is.null(td) || !nzchar(td)) {
      output$write_status <- renderUI(span(class = "status-err",
                                           "Enter a target directory path."))
      return()
    }
    if (!dir.exists(td)) {
      ok <- tryCatch({ dir.create(td, recursive = TRUE); TRUE },
                     error = function(e) FALSE, warning = function(w) FALSE)
      if (!ok) {
        output$write_status <- renderUI(span(class = "status-err",
                                             "Target directory does not exist and could not be created."))
        return()
      }
    }
    res <- tryCatch(write_outputs(td, input$output_format),
                    error = function(e) e)
    if (inherits(res, "error")) {
      output$write_status <- renderUI(span(class = "status-err",
                                           paste("Write failed:", conditionMessage(res))))
    } else {
      output$write_status <- renderUI(span(class = "status-ok",
                                           paste("Written to:", normalizePath(td, winslash = "/"))))
    }
  })
}

shinyApp(ui, server)
