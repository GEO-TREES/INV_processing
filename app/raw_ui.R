# Pages "Format raw data" of the GEO-TREES Shiny app
# A Shiny module, used by ./app.R: `rawUI()` and `rawServer()`

# The pages take raw tables, in any layout, to tables in the GEO-TREES
# format: upload the raw tables, say which column holds each variable and
# in which units, translate the codes, type the plot meta-data, and look at
# the records which the checks flag. The tables are then passed to the
# Data page, as if they had been uploaded there. The formatting is done by
# `rawFmt()` in ./raw.R and the checks by `rawCheck()` in ./check.R, which
# don't need shiny

#' Choices of how the flags of a code column are separated
raw_split_choices <- c(
  "Each value is one code" = "cell",
  "Each character is a code, e.g. AB is A and B" = "char",
  "Codes are separated by a comma" = ",",
  "Codes are separated by a semicolon" = ";",
  "Codes are separated by a space" = " ",
  "Codes are separated by a slash" = "/")

#' Most values of a code column which are listed to be translated
raw_code_max <- 80

#' Most code columns
raw_code_cols_max <- 8

#' Most plots whose dimensions can be typed one by one
raw_plot_max <- 40

#' Value of the choice "Not in the table" of a list of columns. An empty
#' value cannot be picked again in a list which can be searched
raw_none <- "__none__"

#' A table as HTML
#'
#' @param x data frame
#' @param max_rows number of rows shown
#'
#' @return tag, NULL if the table has no rows
#'
rawTable <- function(x, max_rows = 10) {
  if (is.null(x) || nrow(x) == 0) {
    return(NULL)
  }
  n <- nrow(x)
  x <- utils::head(x, max_rows)
  x[] <- lapply(x, function(i) {
    if (is.numeric(i)) i <- signif(i, 5)
    ifelse(is.na(i), "", htmltools::htmlEscape(as.character(i)))
  })
  tagList(
    div(style = "overflow-x: auto;", HTML(paste0(
      "<table class='table table-sm table-striped small'><thead><tr>",
      paste0("<th>", htmltools::htmlEscape(names(x)), "</th>", collapse = ""),
      "</tr></thead><tbody>",
      paste0("<tr>", apply(x, 1, function(r) paste0("<td>", r, "</td>", collapse = "")),
        "</tr>", collapse = ""),
      "</tbody></table>"))),
    if (n > max_rows) p(class = "text-muted small", "First ", max_rows, " of ",
      format(n, big.mark = ","), " rows."))
}

#' A note under an input, and what a choice does to the tables, as `hint()`
#' and `info()` in ./app.R, which functions of this file cannot see
rawHint <- function(...) p(class = "text-muted small", ...)
rawInfo <- function(...) div(class = "choice-info", ...)

#' Label of an input of the pages, with a red asterisk if it is needed
rawLabel <- function(label, need = FALSE) {
  if (need) tagList(label, span(class = "req", title = "Needed", "*")) else label
}

#' Pages "Format raw data"
#'
#' @param id ID of the module
#'
#' @return tags
#'
rawUI <- function(id) {
  ns <- NS(id)
  yes_no <- c("Choose" = "", "Yes" = "TRUE", "No" = "FALSE")
  ext <- c(".csv", ".txt", ".tsv")
  tagList(
    tags$head(tags$style(HTML("
      .raw-row { display: flex; gap: 12px; align-items: flex-start;
        border-top: 1px solid #e6e5e1; padding-top: 10px; }
      .raw-row > div { flex: 1 1 0; min-width: 0; }
      .raw-row > .raw-main { flex: 2 1 0; }
      .raw-row .shiny-input-container { margin-bottom: 4px; }
      .raw-ex { font-size: 0.8rem; margin-bottom: 8px; }
      .raw-code { display: flex; gap: 12px; align-items: center;
        border-top: 1px solid #e6e5e1; padding: 4px 0; }
      .raw-code > .raw-val { flex: 0 0 34%; overflow-wrap: anywhere; }
      .raw-code > .raw-n { flex: 0 0 12%; text-align: right; }
      .raw-code > .raw-sel { flex: 1 1 auto; }
      .raw-code .shiny-input-container { margin-bottom: 0; }
      .flag-error { color: #b02a2a; font-weight: 600; }
      .flag-warning { color: #8a6100; }"))),
    h3("Format raw data"),
    p("For tables which are not in the GEO-TREES format. Say which column of",
      "each raw table holds each variable, what the codes mean, and how the plots",
      "were measured. The app makes the tables in the GEO-TREES format, and lists",
      "records which are likely mistakes. No measurement is changed, except to",
      "convert its units."),
    p(class = "text-muted small", span(class = "req", "*"), " mandatory fields"),
    navset_card_tab(id = ns("step"),
      nav_panel("1. Raw tables", value = "files",
        rawHint("Tables are .csv or other delimited text files. A table which is already",
          "in the GEO-TREES format is uploaded on the Data page instead."),
        lapply(names(raw_tables), function(t) {
          tb <- raw_tables[[t]]
          tagList(
            if (t == "plot") h5(class = "mt-3", "Other tables, all optional"),
            fileInput(ns(paste0(t, "_files")), rawLabel(tb$label, t == "stem"),
              accept = ext, multiple = isTRUE(tb$multiple), width = "100%"),
            rawHint(tb$help),
            uiOutput(ns(paste0(t, "_status"))))
        }),
        accordion(open = FALSE,
          accordion_panel("Advanced: how the files are read, and a saved mapping",
            layout_columns(col_widths = c(4, 4, 4),
              selectInput(ns("sep"), "Separator of columns",
                c("Guess" = "guess", "Comma" = ",", "Semicolon" = ";", "Tab" = "\t",
                  "Vertical bar" = "|")),
              selectInput(ns("dec"), "Decimal mark",
                c("Guess" = "guess", "Point, 12.5" = ".", "Comma, 12,5" = ",")),
              numericInput(ns("skip"), "Lines before the column names", 0, min = 0, step = 1)),
            fileInput(ns("map_file"), "Mapping saved from an earlier session, fmt_map.yaml",
              accept = c(".yaml", ".yml"), width = "100%"),
            rawHint("Fills the choices of the next pages, for raw tables with the same columns."),
            uiOutput(ns("map_status")))),
        div(class = "page-foot",
          actionButton(ns("back"), "Back to Data", class = "btn-outline-secondary"),
          actionButton(ns("next_files"), "Continue", class = "btn-primary"))),
      nav_panel("2. Columns and units", value = "cols",
        uiOutput(ns("cols_stem")),
        uiOutput(ns("census_ui")),
        lapply(setdiff(names(raw_tables), "stem"), function(t) uiOutput(ns(paste0("cols_", t)))),
        uiOutput(ns("cols_msg")),
        div(class = "page-foot",
          actionButton(ns("back_cols"), "Back", class = "btn-outline-secondary"),
          actionButton(ns("next_cols"), "Continue", class = "btn-primary"))),
      nav_panel("3. Codes", value = "codes",
        p("GEO-TREES stem codes say whether a stem is alive or dead, standing or fallen,",
          "and its condition. A stem needs A (alive) and S (standing) to be included in AGB",
          "density estimates. For each value of the code columns, choose every GEO-TREES code",
          "it means, or none to ignore it."),
        uiOutput(ns("codes_ui")),
        lapply(seq_len(raw_code_cols_max), function(j) uiOutput(ns(paste0("codemap_", j)))),
        uiOutput(ns("standing_ui")),
        uiOutput(ns("codes_result")),
        div(class = "page-foot",
          actionButton(ns("back_codes"), "Back", class = "btn-outline-secondary"),
          actionButton(ns("next_codes"), "Continue", class = "btn-primary"))),
      nav_panel("4. Plots", value = "plots",
        p("How the plots of the stem table were set up and measured. These values",
          "are written to the plot meta-data table, one row per plot. Other columns of that",
          "table, e.g. vegetation type, can be added to the table afterwards."),
        uiOutput(ns("plots_dims")),
        card(card_header("Measurement methods, the same for all plots"),
          layout_columns(col_widths = c(6, 6),
            numericInput(ns("pl_meas_diam_min_cm"),
              rawLabel(raw_plot_vars$meas_diam_min_cm$label, TRUE), NA, min = 0),
            numericInput(ns("pl_meas_pom_default_m"),
              rawLabel(raw_plot_vars$meas_pom_default_m$label, TRUE), NA, min = 0,
              step = 0.1)),
          uiOutput(ns("plots_tab_note")),
          layout_columns(col_widths = c(6, 6),
            selectInput(ns("pl_plot_planar"), rawLabel(raw_plot_vars$plot_planar$label, TRUE),
              c("Choose" = "", "Planar" = "TRUE", "Along ground surface" = "FALSE")),
            !!!lapply(c("meas_tree_stem", "meas_tree_group", "meas_dead",
              "meas_fallen"), function(v) {
              selectInput(ns(paste0("pl_", v)), rawLabel(raw_plot_vars[[v]]$label, TRUE), yes_no)
            })),
          rawHint("Plot projection: planar if the plot length and width are horizontal",
            "distances, along ground surface if they were measured along the slope."),
          layout_columns(col_widths = c(4, 4, 4),
            !!!lapply(c("meas_liana", "meas_palm", "meas_bamboo"), function(v) {
              selectInput(ns(paste0("pl_", v)), rawLabel(raw_plot_vars[[v]]$label, TRUE),
                c(yes_no, "Not present in the plots" = "NA"))
            })),
          textAreaInput(ns("pl_meas_plot_loc"), rawLabel(raw_plot_vars$meas_plot_loc$label, TRUE),
            width = "100%", rows = 2, placeholder = "E.g. corners recorded with a handheld GNSS unit"),
          textAreaInput(ns("pl_meas_stem_loc"), rawLabel(raw_plot_vars$meas_stem_loc$label, TRUE),
            width = "100%", rows = 2,
            placeholder = "E.g. X and Y measured with tapes from the corner of each 20 m subplot")),
        uiOutput(ns("plots_msg")),
        div(class = "page-foot",
          actionButton(ns("back_plots"), "Back", class = "btn-outline-secondary"),
          actionButton(ns("next_plots"), "Continue", class = "btn-primary"))),
      nav_panel("5. Checks and save", value = "check",
        uiOutput(ns("check_head")),
        accordion(open = FALSE,
          accordion_panel("Advanced: thresholds of the checks",
            layout_columns(col_widths = c(6, 6),
              !!!lapply(names(raw_check_default), function(i) {
                numericInput(ns(paste0("th_", i)), raw_check_default[[i]]$label,
                  raw_check_default[[i]]$value, min = 0)
              })))),
        card(card_header("Records which are flagged"),
          uiOutput(ns("check_summary")),
          uiOutput(ns("check_pick")),
          uiOutput(ns("check_records"))),
        card(card_header("Figures"),
          rawHint("Records with a flag on the variable which is drawn are in red."),
          uiOutput(ns("fig_plot_ui")),
          layout_columns(col_widths = c(6, 6),
            plotOutput(ns("fig_diam"), height = "300px"),
            plotOutput(ns("fig_hd"), height = "300px")),
          plotOutput(ns("fig_map"), height = "420px")),
        card(card_header("Tables in the GEO-TREES format"),
          uiOutput(ns("save_summary")),
          div(class = "page-foot",
            actionButton(ns("back_check"), "Back", class = "btn-outline-secondary"),
            downloadButton(ns("download"), "Download the tables, flags and mapping",
              class = "btn-outline-primary"),
            actionButton(ns("use"), "Use these tables", class = "btn-primary"))))))
}

#' Server of the pages "Format raw data"
#'
#' @param id ID of the module
#' @param onDone function called when the tables are passed to the Data
#'     page, with a list of `tables`, the paths of the tables written as
#'     .csv files, named as `app_tables` in ./fmt.R, and `source`, a
#'     directory with the raw tables, the mapping, `fmt_map.yaml`, and
#'     the flags, `flags.csv`, to keep with the tables
#' @param onBack function called to go back to the Data page
#' @param cols named list of the column spec tables of the templates, see
#'     ../templates/, so that values outside the ranges which the pipeline
#'     accepts are errors, see `chkRange()` in ./check.R
#'
rawServer <- function(id, onDone, onBack, cols = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    steps <- c("files", "cols", "codes", "plots", "check")

    rv <- reactiveValues(
      # Uploaded files of each raw table: `name` and `path`
      files = list(),
      # Choices to start the inputs from: the mapping which was loaded,
      # then the choices as they are made, so that they are kept when a
      # raw table is uploaded again. NULL until then: columns are guessed
      init = list(),
      # Mapping which was loaded, and a count of the mappings loaded
      loaded = NULL, init_tick = 0,
      # Translation of the values of each code column, and how it is split
      code = list(), split = list(),
      map_msg = NULL)

    ## Navigation ----

    goStep <- function(s) {
      nav_select("step", s, session = session)
      session$sendCustomMessage("page_top", list())
    }
    observeEvent(input$back, onBack())
    lapply(seq_along(steps)[-1], function(i) {
      observeEvent(input[[paste0("back_", steps[i])]], goStep(steps[i - 1]))
    })
    # A page is left only when what it needs is filled in
    stepMsg <- function(s) {
      switch(s,
        files = {
          r <- stemRaw()
          if (is.null(r)) "Upload the raw stem table first." else r$error
        },
        cols = c(stepMsg("files"), colMsg()),
        codes = c(stepMsg("cols")),
        plots = c(stepMsg("codes"), plotMsg()))
    }
    lapply(seq_along(steps)[-length(steps)], function(i) {
      observeEvent(input[[paste0("next_", steps[i])]], {
        msg <- stepMsg(steps[i])
        if (length(msg) > 0) {
          showNotification(tagList(lapply(utils::head(msg, 6), div)), type = "error",
            duration = 10)
          return()
        }
        goStep(steps[i + 1])
      })
    })

    ## Raw tables ----

    lapply(names(raw_tables), function(t) {
      observeEvent(input[[paste0(t, "_files")]], {
        f <- input[[paste0(t, "_files")]]
        rv$files[[t]] <- list(name = f$name, path = f$datapath)
      })
      if (t != "stem") {
        observeEvent(input[[paste0(t, "_rm")]], {
          rv$files[[t]] <- NULL
          session$sendCustomMessage("file_reset", ns(paste0(t, "_files")))
        })
      }
    })

    readOpt <- reactive({
      skip <- suppressWarnings(as.integer(input$skip))
      list(sep = if (is.null(input$sep) || input$sep == "guess") NULL else input$sep,
        dec = if (is.null(input$dec) || input$dec == "guess") NULL else input$dec,
        skip = if (length(skip) == 0 || is.na(skip) || skip < 0) 0L else skip)
    })
    # A raw table: `x`, or `error`, why it could not be read. NULL if no
    # file was uploaded
    readRaw <- function(f) {
      if (is.null(f)) {
        return(NULL)
      }
      o <- readOpt()
      tryCatch({
        x <- lapply(setNames(f$path, f$name), function(i) {
          rawRead(i, sep = o$sep, dec = o$dec, skip = o$skip)
        })
        # The files are named as they were uploaded
        for (i in seq_along(x)) {
          if (nrow(x[[i]]) == 0) {
            stop(f$name[i], " has no rows.", call. = FALSE)
          }
        }
        list(x = rawStack(x), error = NULL)
      }, error = function(e) list(x = NULL, error = conditionMessage(e)))
    }
    raws <- lapply(setNames(nm = names(raw_tables)), function(t) {
      reactive(readRaw(rv$files[[t]]))
    })
    stemRaw <- raws$stem
    rawCols <- function(r) {
      if (is.null(r) || is.null(r$x)) NULL else setdiff(names(r$x), c(".file", ".row"))
    }

    statusUI <- function(r, f, rm_id = NULL) {
      if (is.null(r)) {
        return(NULL)
      }
      if (!is.null(r$error)) {
        return(div(class = "alert alert-danger py-2", r$error,
          " The separator can be set under Advanced below."))
      }
      rd <- attr(r$x, "read")
      sep_name <- c("," = "comma", ";" = "semicolon", "\t" = "tab", "|" = "vertical bar")[[rd$sep]]
      tagList(
        div(class = "tab-status mb-2", paste0(
          format(nrow(r$x), big.mark = ","), " rows and ", length(rawCols(r)), " columns",
          if (length(f$name) > 1) paste0(", from ", length(f$name), " files stacked"),
          ". Read with a ", sep_name, " between columns, and a decimal ",
          if (rd$dec == ",") "comma" else "point", "."),
          if (!is.null(rm_id)) actionLink(ns(rm_id), "Remove",
            class = "btn btn-sm btn-outline-secondary ms-2 py-0")),
        rawTable(r$x[, rawCols(r), drop = FALSE], 5))
    }
    lapply(names(raw_tables), function(t) {
      output[[paste0(t, "_status")]] <- renderUI({
        statusUI(raws[[t]](), rv$files[[t]], if (t != "stem") paste0(t, "_rm"))
      })
    })

    # A mapping saved before fills the choices of the next pages
    observeEvent(input$map_file, {
      m <- tryCatch(rawMapRead(input$map_file$datapath), error = function(e) conditionMessage(e))
      if (is.character(m)) {
        rv$map_msg <- div(class = "text-danger", m)
        return()
      }
      rv$loaded <- m
      for (col in names(m$tables$stem$codes)) {
        rv$code[[col]] <- unlist(m$tables$stem$codes[[col]]$map)
        rv$split[[col]] <- m$tables$stem$codes[[col]]$split
      }
      rv$init_tick <- rv$init_tick + 1
      # Read options, plots and thresholds are inputs which always exist
      rd <- m$tables$stem$read
      updateSelectInput(session, "sep", selected = if (is.null(rd$sep)) "guess" else rd$sep)
      updateSelectInput(session, "dec", selected = if (is.null(rd$dec)) "guess" else rd$dec)
      updateNumericInput(session, "skip", value = if (is.null(rd$skip)) 0 else rd$skip)
      for (v in names(raw_plot_vars)) {
        val <- m$plot$common[[v]]
        if (is.null(val)) {
          next
        }
        switch(raw_plot_vars[[v]]$type,
          num = updateNumericInput(session, paste0("pl_", v), value = as.numeric(val)),
          text = updateTextAreaInput(session, paste0("pl_", v), value = val),
          updateSelectInput(session, paste0("pl_", v), selected = as.character(val)))
      }
      updateCheckboxInput(session, "standing", value = isTRUE(m$tables$stem$standing))
      for (i in names(m$checks)) {
        updateNumericInput(session, paste0("th_", i), value = m$checks[[i]])
      }
      rv$map_msg <- div(class = "text-success", "Mapping loaded. Check each page: columns ",
        "of the mapping which the raw table doesn't have are left empty.")
    })
    output$map_status <- renderUI(rv$map_msg)

    ## Columns and units ----

    inId <- function(what, table, v) paste(what, table, v, sep = "_")

    # Inputs of the variables of a table. The choices they start from are
    # those made before, see `rv$init`, or guessed from the column names
    last_tick <- list()
    colsUI <- function(table, cols, x = NULL) {
      # A mapping which was loaded since the inputs were last made is used
      # once, then the choices which were made since
      fresh <- !is.null(rv$loaded) && !identical(last_tick[[table]], rv$init_tick)
      last_tick[[table]] <<- rv$init_tick
      init <- if (fresh) rv$loaded$tables[[table]]$columns else isolate(rv$init[[table]]$columns)
      guess <- if (is.null(init)) rawGuess(cols, table) else NULL
      vars <- raw_vars[[table]]
      lapply(names(vars), function(v) {
        var <- vars[[v]]
        m <- init[[v]]
        sel <- if (is.null(init)) guess[[v]] else intersect(m$column, cols)
        multi <- isTRUE(var$multi)
        # Year-first dates are recognised. Day and month are never guessed
        fmt <- if (var$type != "date") NULL else if (!is.null(m$format)) m$format else
          if (length(sel) == 1 && !is.null(x)) rawDateGuess(x[[sel]])
        div(class = "raw-row",
          div(class = "raw-main",
            selectizeInput(ns(inId("col", table, v)), rawLabel(var$label, var$need),
              choices = if (multi) cols else c("Not in the table" = raw_none, cols),
              selected = if (!multi && length(sel) == 0) raw_none else sel,
              multiple = multi, width = "100%",
              options = if (multi) list(placeholder = "Not in the table")),
            rawHint(var$help),
            uiOutput(ns(inId("ex", table, v)))),
          div(
            if (!is.null(var$units)) selectInput(ns(inId("unit", table, v)), "Units",
              names(raw_units[[var$units]]),
              selected = if (is.null(m$units)) names(raw_units[[var$units]])[1] else m$units),
            if (var$type == "date") selectInput(ns(inId("fmt", table, v)), "Date format",
              raw_date_formats, selected = if (is.null(fmt)) raw_date_formats[[1]] else fmt),
            if (isTRUE(var$const)) textInput(ns(inId("val", table, v)),
              "Or one value for all rows", if (is.null(m$value)) "" else m$value)))
      })
    }
    output$cols_stem <- renderUI({
      cols <- rawCols(stemRaw())
      if (is.null(cols)) {
        return(div(class = "alert alert-info", "Upload the raw stem table on the first page."))
      }
      card(card_header("Columns of the raw stem table"),
        rawHint("Columns are guessed from their names where there is one clear candidate.",
          "Check every guess."),
        colsUI("stem", cols, stemRaw()$x))
    })
    lapply(setdiff(names(raw_tables), "stem"), function(t) {
      output[[paste0("cols_", t)]] <- renderUI({
        r <- raws[[t]]()
        cols <- rawCols(r)
        if (is.null(cols)) {
          return(NULL)
        }
        card(card_header("Columns of the raw ", raw_tables[[t]]$name), colsUI(t, cols, r$x))
      })
    })

    # Mapping of a table, from its inputs. NULL until the inputs exist
    mapTable <- function(table) {
      vars <- raw_vars[[table]]
      if (is.null(input[[inId("col", table, names(vars)[1])]])) {
        return(NULL)
      }
      columns <- lapply(setNames(names(vars), names(vars)), function(v) {
        col <- input[[inId("col", table, v)]]
        m <- list(column = as.character(col[nzchar(col) & col != raw_none]))
        val <- input[[inId("val", table, v)]]
        if (length(m$column) == 0 && !is.null(val) && nzchar(trimws(val))) {
          m$value <- trimws(val)
        }
        if (!is.null(vars[[v]]$units)) {
          m$units <- input[[inId("unit", table, v)]]
        }
        if (vars[[v]]$type == "date") {
          m$format <- input[[inId("fmt", table, v)]]
        }
        m
      })
      # Variables which are not mapped are left out
      list(columns = columns[vapply(columns, function(m) {
        length(m$column) > 0 || !is.null(m$value)
      }, logical(1))])
    }
    codeCols <- reactive({
      utils::head(mapTable("stem")$columns$code$column, raw_code_cols_max)
    })
    stemMap <- reactive({
      m <- mapTable("stem")
      if (is.null(m)) {
        return(NULL)
      }
      cc <- codeCols()
      m$codes <- lapply(setNames(cc, cc), function(col) {
        list(split = if (is.null(rv$split[[col]])) "cell" else rv$split[[col]],
          map = as.list(rv$code[[col]]))
      })
      m$standing <- isTRUE(input$standing)
      if (length(m$columns$census$column) > 0) {
        m$census_keep <- if (is.null(input$census_keep)) "" else input$census_keep
      }
      m
    })
    # Mapping of each of the other tables, NULL if it was not uploaded
    maps <- lapply(setNames(nm = setdiff(names(raw_tables), "stem")), function(t) {
      reactive(if (is.null(rawCols(raws[[t]]()))) NULL else mapTable(t))
    })
    # Is a table uploaded, and can its mapping be applied?
    tabOk <- function(t) {
      r <- raws[[t]]()
      m <- maps[[t]]()
      !is.null(r$x) && !is.null(m) && length(rawMapCheck(m, rawCols(r), t)) == 0
    }

    # The choices are kept, to start from when a table is uploaded again
    observe({
      m <- stemMap()
      if (!is.null(m)) {
        rv$init$stem <- m
      }
    })
    lapply(names(maps), function(t) {
      observe({
        m <- maps[[t]]()
        if (!is.null(m)) {
          rv$init[[t]] <- m
        }
      })
    })

    # Example values of each column which is chosen, and values which
    # cannot be read
    exUI <- function(table, v, raw) {
      output[[inId("ex", table, v)]] <- renderUI({
        r <- raw()
        req(r$x)
        m <- if (table == "stem") stemMap() else maps[[table]]()
        m <- m$columns[[v]]
        var <- raw_vars[[table]][[v]]
        col <- intersect(m$column, names(r$x))
        if (length(col) == 0) {
          return(NULL)
        }
        vals <- unique(r$x[[col[1]]][!is.na(r$x[[col[1]]])])
        out <- list(div(class = "raw-ex text-muted", paste0("Values: ",
          paste(utils::head(vals, 4), collapse = ", "), if (length(vals) > 4) ", ...")))
        if (length(vals) == 0) {
          return(div(class = "raw-ex text-warning-emphasis", "This column is empty."))
        }
        if (var$type %in% c("num", "date", "lgl") && length(col) == 1) {
          rr <- rawVar(r$x, m, var, attr(r$x, "read")$dec)
          if (var$type == "num" && !is.null(var$units) && any(!is.na(rr$value))) {
            out <- c(out, list(div(class = "raw-ex text-muted", paste0(
              "After conversion: median ", signif(stats::median(rr$value, na.rm = TRUE), 3),
              " ", names(raw_units[[var$units]])[1], ", from ",
              signif(min(rr$value, na.rm = TRUE), 3), " to ",
              signif(max(rr$value, na.rm = TRUE), 3), "."))))
          }
          if (any(rr$bad)) {
            bad <- unique(r$x[[col]][rr$bad])
            one <- sum(rr$bad) == 1
            out <- c(out, list(div(class = "raw-ex text-danger", paste0(
              format(sum(rr$bad), big.mark = ","), if (one) " value is not " else " values are not ",
              c(num = if (one) "a number" else "numbers",
                date = if (one) "a date in this format" else "dates in this format",
                lgl = "TRUE or FALSE")[[var$type]], ": ",
              paste(utils::head(bad, 4), collapse = ", "), if (length(bad) > 4) ", ...",
              if (one) ". It will be empty." else ". They will be empty.",
              # Dates which are in another format which is recognised
              if (var$type == "date" && !is.null(rawDateGuess(r$x[[col]]))) paste0(
                " The values look like ", names(raw_date_formats)[match(
                  rawDateGuess(r$x[[col]]), raw_date_formats)], ".")))))
          }
        }
        out
      })
    }
    lapply(names(raw_tables), function(t) {
      lapply(names(raw_vars[[t]]), function(v) exUI(t, v, raws[[t]]))
    })

    # The census to keep, if the table has a census column
    output$census_ui <- renderUI({
      r <- stemRaw()
      req(r$x)
      cen <- mapTable("stem")$columns$census$column
      if (length(cen) == 0 || !cen %in% names(r$x)) {
        return(NULL)
      }
      n <- sort(table(r$x[[cen]]), decreasing = TRUE)
      keep <- isolate(input$census_keep)
      if (is.null(keep) || !nzchar(keep)) {
        keep <- isolate(rv$loaded$tables$stem$census_keep)
      }
      card(card_header("Census to keep"),
        selectInput(ns("census_keep"), rawLabel("Census", TRUE),
          c("Choose" = "", setNames(names(n), paste0(names(n), " (",
            format(as.integer(n), big.mark = ","), " rows)"))),
          selected = if (!is.null(keep) && keep %in% names(n)) keep else ""),
        rawHint("An acquisition is one census of each plot. Rows of other censuses are not",
          "written to the stem table. The same census is kept for every plot."))
    })

    colMsg <- function() {
      msg <- character(0)
      s <- stemRaw()
      m <- stemMap()
      if (is.null(s$x) || is.null(m)) {
        return("Choose the columns of the raw stem table first.")
      }
      msg <- rawMapCheck(m, rawCols(s), "stem")
      for (t in names(maps)) {
        r <- raws[[t]]()
        if (is.null(r)) {
          next
        }
        m <- if (!is.null(r$error)) r$error else if (!is.null(maps[[t]]())) {
          rawMapCheck(maps[[t]](), rawCols(r), t)
        }
        if (length(m) > 0) {
          msg <- c(msg, paste0(raw_tables[[t]]$label, ": ", m))
        }
      }
      msg
    }
    output$cols_msg <- renderUI({
      req(stemRaw()$x, stemMap())
      msg <- colMsg()
      if (length(msg) == 0) {
        return(NULL)
      }
      div(class = "alert alert-warning py-2", "Before continuing:", tags$ul(lapply(msg, tags$li)))
    })

    ## Codes ----

    output$codes_ui <- renderUI({
      cc <- codeCols()
      if (length(cc) == 0) {
        return(div(class = "alert alert-warning",
          "No column of status and condition codes was chosen on the page before, so ",
          "no stem has a code, and no stem is included in AGB estimates. If every stem of ",
          "the table is alive and standing, add a column which says so to the raw table."))
      }
      NULL
    })
    lapply(seq_len(raw_code_cols_max), function(j) {
      split_id <- paste0("split_", j)
      # Values of the column, with the split which is chosen
      counts <- reactive({
        cc <- codeCols()
        r <- stemRaw()
        req(r$x, length(cc) >= j, cc[j] %in% names(r$x))
        split <- if (is.null(rv$split[[cc[j]]])) "cell" else rv$split[[cc[j]]]
        x <- r$x
        # Only the census which is kept
        cen <- mapTable("stem")$columns$census$column
        if (length(cen) > 0 && !is.null(input$census_keep) && nzchar(input$census_keep)) {
          x <- x[!is.na(x[[cen]]) & x[[cen]] == input$census_keep, , drop = FALSE]
        }
        rawFlagCount(x[[cc[j]]], split)
      })
      observeEvent(input[[split_id]], {
        cc <- codeCols()
        if (length(cc) >= j) {
          rv$split[[cc[j]]] <- input[[split_id]]
        }
      })
      # Which column, split and values the inputs of the values are for
      mapKey <- function(col, values) {
        rlang::hash(list(col, rv$split[[col]], values, rv$init_tick))
      }
      output[[paste0("codemap_", j)]] <- renderUI({
        cc <- codeCols()
        if (length(cc) < j) {
          return(NULL)
        }
        col <- cc[j]
        n <- counts()
        shown <- utils::head(n, raw_code_max)
        done <- isolate(rv$code[[col]])
        guess <- rawCodeGuess(shown$value)
        choices <- setNames(names(raw_codes), paste0(names(raw_codes), " - ", raw_codes))
        card(card_header("Column ", code(col)),
          selectInput(ns(split_id), "How values are written", raw_split_choices,
            selected = isolate(if (is.null(rv$split[[col]])) "cell" else rv$split[[col]]),
            width = "100%"),
          div(style = "display: none;",
            textInput(ns(paste0("code_", j, "_key")), NULL, mapKey(col, shown$value))),
          if (nrow(n) == 0) div(class = "text-warning-emphasis", "This column is empty."),
          if (nrow(n) > raw_code_max) div(class = "alert alert-warning py-2",
            "This column has ", nrow(n), " different values. The ", raw_code_max,
            " most frequent are listed. The others give no code. Is this a column of codes?"),
          if (nrow(shown) > 0) div(class = "raw-code fw-bold", div(class = "raw-val", "Value"),
            div(class = "raw-n", "Rows"), div(class = "raw-sel", "GEO-TREES codes it means")),
          lapply(seq_len(nrow(shown)), function(k) {
            v <- shown$value[k]
            sel <- if (v %in% names(done)) done[[v]] else guess[k]
            div(class = "raw-code",
              div(class = "raw-val", code(v)),
              div(class = "raw-n", format(shown$n[k], big.mark = ",")),
              div(class = "raw-sel", selectizeInput(ns(paste0("code_", j, "_", k)), NULL,
                choices, selected = strsplit(sel, "")[[1]], multiple = TRUE, width = "100%",
                options = list(placeholder = "Ignored: no code"))))
          }))
      })
      # The translation of each value, as it is chosen. The inputs are
      # read only once they are those of this column and these values:
      # an input with nothing chosen and an input which is not made yet
      # both have no value
      observe({
        cc <- codeCols()
        req(length(cc) >= j)
        n <- utils::head(counts(), raw_code_max)
        req(nrow(n) > 0, identical(input[[paste0("code_", j, "_key")]], mapKey(cc[j], n$value)))
        vals <- lapply(seq_len(nrow(n)), function(k) input[[paste0("code_", j, "_", k)]])
        map <- vapply(vals, function(i) paste(i, collapse = ""), character(1))
        names(map) <- n$value
        isolate({
          old <- rv$code[[cc[j]]]
          new <- old
          new[names(map)] <- map
          if (!identical(old, new)) {
            rv$code[[cc[j]]] <- new
          }
        })
      })
    })

    # The stem table in the GEO-TREES format, from the choices as they
    # stand. NULL while the choices cannot be applied
    stemFmt <- reactive({
      s <- stemRaw()
      m <- stemMap()
      req(s$x, m)
      if (length(rawMapCheck(m, rawCols(s), "stem")) > 0) {
        return(NULL)
      }
      rawFmtStem(s$x, m)
    })

    output$standing_ui <- renderUI({
      if (length(codeCols()) == 0) {
        return(NULL)
      }
      card(card_header("Standing stems"),
        checkboxInput(ns("standing"),
          "Stems which are not coded as fallen (F) or missing (M) are standing (S)",
          isTRUE(isolate(if (is.null(input$standing)) rv$loaded$tables$stem$standing else
            input$standing)), width = "100%"),
        rawHint("For tables which record fallen stems, but have no value for standing stems."),
        uiOutput(ns("standing_info")))
    })
    output$standing_info <- renderUI({
      f <- stemFmt()
      req(f)
      code <- f$stem$code
      n <- sum(!is.na(code) & !grepl("[SFM]", code))
      if (isTRUE(input$standing)) {
        return(NULL)
      }
      rawInfo(if (n == 0) paste("Every stem with a code is standing, fallen or missing,",
        "so this choice has no effect.") else paste(format(n, big.mark = ","),
        "stems with a code are neither standing, fallen nor missing.",
        "They are not included in AGB density estimates unless this is ticked, or",
        "their values are given the code S above."))
    })
    output$codes_result <- renderUI({
      f <- stemFmt()
      req(f, length(codeCols()) > 0)
      code <- ifelse(is.na(f$stem$code), "(no code)", f$stem$code)
      n <- sort(table(code), decreasing = TRUE)
      tab <- data.frame(Code = names(n), Stems = format(as.integer(n), big.mark = ","),
        Meaning = vapply(names(n), function(i) {
          if (i == "(no code)") "Not included in AGB estimates" else
            paste(raw_codes[strsplit(i, "")[[1]]], collapse = ", ")
        }, character(1)), stringsAsFactors = FALSE)
      card(card_header("Codes of the stem table"),
        if (nrow(f$unmapped) > 0) div(class = "alert alert-warning py-2",
          format(sum(f$unmapped$n), big.mark = ","), " rows have a value which is not ",
          "listed above, and give no code: ",
          paste(utils::head(f$unmapped$value, 6), collapse = ", ")),
        rawTable(tab, 30))
    })

    ## Plots ----

    plotIds <- reactive({
      f <- stemFmt()
      req(f)
      sort(unique(f$stem$plot_id[!is.na(f$stem$plot_id)]))
    })
    # The raw plot table, formatted. NULL if it was not uploaded
    plotTab <- reactive(if (tabOk("plot")) rawFmtTable(raws$plot()$x, maps$plot(), "plot")$table)
    output$plots_dims <- renderUI({
      ids <- plotIds()
      tab <- plotTab()
      rv$init_tick
      init <- isolate(rv$loaded$plot$dims)
      first <- function(i) {
        v <- unique(vapply(init, function(d) as.numeric(d[[i]]), numeric(1)))
        if (length(v) == 1) v else NA
      }
      differ <- length(init) > 0 && (is.na(first("plot_length_m")) || is.na(first("plot_width_m")))
      head <- p(length(ids), if (length(ids) == 1) " plot" else " plots", " in the stem table: ",
        paste0(paste(utils::head(ids, 12), collapse = ", "), if (length(ids) > 12) ", ..."))
      if (all(c("plot_length_m", "plot_width_m") %in% names(tab))) {
        show <- tab[tab$plot_id %in% ids, , drop = FALSE]
        names(show) <- c(plot_id = "Plot", plot_length_m = "Length (m)", plot_width_m = "Width (m)",
          meas_diam_min_cm = "Minimum diameter (cm)",
          meas_pom_default_m = "Default point of measurement (m)")[names(show)]
        return(card(card_header("Plot dimensions"), head,
          rawInfo("Plot dimensions are read from the raw plot table."), rawTable(show, 40)))
      }
      card(card_header("Plot dimensions"),
        head,
        layout_columns(col_widths = c(6, 6),
          numericInput(ns("pl_len"), rawLabel("Plot length (m)", TRUE),
            if (length(init) > 0) first("plot_length_m") else NA, min = 0),
          numericInput(ns("pl_wid"), rawLabel("Plot width (m)", TRUE),
            if (length(init) > 0) first("plot_width_m") else NA, min = 0)),
        if (length(ids) > 1 && length(ids) <= raw_plot_max) tagList(
          checkboxInput(ns("pl_differ"), "Plots have different dimensions", differ),
          conditionalPanel("input.pl_differ", ns = ns,
            lapply(seq_along(ids), function(i) {
              d <- init[[ids[i]]]
              layout_columns(col_widths = c(4, 4, 4),
                div(class = "pt-4", strong(ids[i])),
                numericInput(ns(paste0("pl_len_", i)), "Length (m)",
                  if (is.null(d)) NA else as.numeric(d$plot_length_m), min = 0),
                numericInput(ns(paste0("pl_wid_", i)), "Width (m)",
                  if (is.null(d)) NA else as.numeric(d$plot_width_m), min = 0))
            }))),
        if (length(ids) > raw_plot_max) rawHint("With more than ", raw_plot_max,
          " plots, dimensions which differ between plots are given in a raw plot table, ",
          "uploaded on the first page."))
    })
    # Values typed on the page which the raw plot table replaces
    output$plots_tab_note <- renderUI({
      v <- intersect(c("meas_diam_min_cm", "meas_pom_default_m"), names(plotTab()))
      if (length(v) == 0) {
        return(NULL)
      }
      rawInfo(paste0(paste(vapply(v, function(i) raw_plot_vars[[i]]$label, character(1)),
        collapse = " and "), if (length(v) == 1) " is" else " are",
        " read from the raw plot table, so the ", if (length(v) == 1) "value" else "values",
        " typed here ", if (length(v) == 1) "has" else "have", " no effect."))
    })
    plotMap <- reactive({
      ids <- plotIds()
      common <- lapply(setNames(names(raw_plot_vars), names(raw_plot_vars)), function(v) {
        val <- input[[paste0("pl_", v)]]
        if (is.null(val) || length(val) == 0 || is.na(val)) "" else as.character(val)
      })
      differ <- isTRUE(input$pl_differ) && length(ids) > 1 && length(ids) <= raw_plot_max
      dims <- lapply(setNames(seq_along(ids), ids), function(i) {
        list(plot_length_m = if (differ) input[[paste0("pl_len_", i)]] else input$pl_len,
          plot_width_m = if (differ) input[[paste0("pl_wid_", i)]] else input$pl_wid)
      })
      list(common = common, dims = dims)
    })
    plotMsg <- function() {
      if (is.null(stemFmt())) character(0) else rawPlotCheck(plotIds(), plotMap(), plotTab())
    }
    output$plots_msg <- renderUI({
      req(stemRaw()$x, stemMap())
      msg <- plotMsg()
      if (length(msg) == 0) {
        return(NULL)
      }
      div(class = "alert alert-warning py-2", "Before continuing:",
        tags$ul(lapply(utils::head(msg, 20), tags$li)))
    })

    ## Checks ----

    thNow <- reactive({
      lapply(setNames(names(raw_check_default), names(raw_check_default)), function(i) {
        v <- input[[paste0("th_", i)]]
        if (is.null(v) || is.na(v) || v < 0) raw_check_default[[i]]$value else v
      })
    })
    # The raw tables which are used, and their mapping
    used <- reactive({
      tabs <- list(stem = stemRaw()$x)
      map <- list(tables = list(stem = stemMap()), plot = plotMap())
      for (t in names(maps)) {
        if (tabOk(t)) {
          tabs[[t]] <- raws[[t]]()$x
          map$tables[[t]] <- maps[[t]]()
        }
      }
      list(tabs = tabs, map = map)
    })
    # All tables in the GEO-TREES format
    fmtAll <- reactive({
      sf <- stemFmt()
      req(sf)
      u <- used()
      rawFmt(u$tabs, u$map, stem_fmt = sf)
    })
    flags <- reactive(rawCheck(fmtAll(), thNow(), cols = cols))

    output$check_head <- renderUI({
      f <- fmtAll()
      fl <- flags()
      n_err <- sum(fl$severity == "error")
      n_warn <- sum(fl$severity == "warning")
      tagList(
        p(paste0("The stem table has ", format(nrow(f$stem), big.mark = ","), " records",
          if (f$dropped > 0) paste0(", after ", format(f$dropped, big.mark = ","),
            " rows of other censuses were left out"), ".")),
        if (n_err > 0) div(class = "alert alert-danger py-2",
          strong(paste0(format(n_err, big.mark = ","), if (n_err == 1) " error. " else " errors. ")),
          "The pipeline does not accept these records. Correct them in the raw table and ",
          "upload it again on the first page, or change the choices of the pages before. ",
          "The choices are kept when a table is uploaded again."),
        if (n_err == 0 && n_warn > 0) div(class = "alert alert-warning py-2",
          strong(paste0("No errors, and ", format(n_warn, big.mark = ","),
            if (n_warn == 1) " warning. " else " warnings. ")),
          "Warnings are likely mistakes which the pipeline accepts. Look at each kind before ",
          "the tables are used."),
        if (n_err == 0 && n_warn == 0) div(class = "alert alert-success py-2",
          "No record is flagged."))
    })
    output$check_summary <- renderUI({
      s <- rawCheckSummary(flags())
      if (nrow(s) == 0) {
        return(NULL)
      }
      div(style = "overflow-x: auto;", tags$table(class = "table table-sm small",
        tags$thead(tags$tr(tags$th("Group"), tags$th("Check"), tags$th(""),
          tags$th(class = "text-end", "Flagged"))),
        tags$tbody(lapply(seq_len(nrow(s)), function(i) {
          tags$tr(tags$td(s$group[i]), tags$td(s$check[i]),
            tags$td(class = paste0("flag-", s$severity[i]),
              if (s$severity[i] == "error") "Error" else "Warning"),
            tags$td(class = "text-end", format(s$n[i], big.mark = ",")))
        }))))
    })
    output$check_pick <- renderUI({
      s <- rawCheckSummary(flags())
      if (nrow(s) == 0) {
        return(NULL)
      }
      cur <- isolate(input$check_show)
      selectInput(ns("check_show"), "Show the records of", s$check,
        selected = if (!is.null(cur) && cur %in% s$check) cur else s$check[1], width = "100%")
    })
    output$check_records <- renderUI({
      fl <- flags()
      req(input$check_show)
      x <- fl[fl$check == input$check_show, , drop = FALSE]
      if (nrow(x) == 0) {
        return(NULL)
      }
      many <- length(rv$files$stem$name) > 1
      tab <- data.frame(File = x$file, `Row of the raw table` = x$row, Plot = x$plot_id,
        `Stem ID` = x$stem_id, Value = x$value, check.names = FALSE, stringsAsFactors = FALSE)
      if (!many) {
        tab$File <- NULL
      }
      tab <- tab[, vapply(tab, function(i) !all(is.na(i)), logical(1)), drop = FALSE]
      # The message, once if it is the same for every record
      msg <- unique(x$message)
      if (length(msg) > 1) {
        tab$Why <- x$message
      }
      tagList(if (length(msg) == 1) p(class = "small", msg), rawTable(tab, 100))
    })

    # Figures
    output$fig_plot_ui <- renderUI({
      ids <- plotIds()
      if (length(ids) < 2) {
        return(NULL)
      }
      selectInput(ns("fig_plot"), "Plot", c("All plots" = "", ids))
    })
    figStem <- reactive({
      s <- fmtAll()$stem
      if (!is.null(input$fig_plot) && nzchar(input$fig_plot)) {
        s <- s[!is.na(s$plot_id) & s$plot_id == input$fig_plot, , drop = FALSE]
      }
      s
    })
    flagged <- function(s, column) {
      fl <- flags()
      s$record_id %in% fl$record_id[!is.na(fl$column) & fl$column %in% column]
    }
    output$fig_diam <- renderPlot({
      s <- figStem()
      d <- s$diam_cm[!is.na(s$diam_cm) & s$diam_cm > 0]
      validate(need(length(d) > 0, "No diameters to draw."))
      par(mar = c(4.2, 4.2, 2, 1))
      h <- graphics::hist(log10(d), breaks = 40, plot = FALSE)
      plot(h, col = "#1f6f50", border = "white", main = "Diameters", xaxt = "n",
        xlab = "Diameter (cm), log scale", ylab = "Stems")
      at <- pretty(log10(d))
      axis(1, at = at, labels = signif(10^at, 2))
      th <- thNow()$diam_max_cm
      abline(v = log10(th), lty = 2, col = "#b02a2a")
    })
    output$fig_hd <- renderPlot({
      s <- figStem()
      ok <- !is.null(s$height_m) && any(!is.na(s$height_m) & !is.na(s$diam_cm))
      validate(need(ok, "No heights to draw."))
      par(mar = c(4.2, 4.2, 2, 1))
      red <- flagged(s, "height_m")
      plot(s$diam_cm, s$height_m, pch = 16, cex = 0.6, log = "x",
        col = ifelse(red, "#b02a2a", "#1f6f5088"), main = "Height against diameter",
        xlab = "Diameter (cm), log scale", ylab = "Height (m)")
      points(s$diam_cm[red], s$height_m[red], pch = 16, cex = 0.9, col = "#b02a2a")
    })
    output$fig_map <- renderPlot({
      s <- figStem()
      ok <- !is.null(s$x_rel_m) && !is.null(s$y_rel_m) && any(!is.na(s$x_rel_m) & !is.na(s$y_rel_m))
      validate(need(ok, "No stem coordinates to draw."))
      validate(need(length(unique(s$plot_id)) == 1,
        "Choose a plot above to draw its stem map."))
      par(mar = c(4.2, 4.2, 2, 1))
      red <- flagged(s, c("x_rel_m", "y_rel_m", "tree_id"))
      cex <- 0.3 + 1.7 * sqrt(pmin(ifelse(is.na(s$diam_cm), 5, s$diam_cm), 150) / 150)
      plot(s$x_rel_m, s$y_rel_m, asp = 1, pch = 16, cex = cex,
        col = ifelse(red, "#b02a2a", "#1f6f5088"),
        main = paste("Stem map of", unique(s$plot_id)), xlab = "X (m)", ylab = "Y (m)")
      # GNSS points of the plot
      pt <- fmtAll()$pt
      if (!is.null(pt)) {
        pt <- pt[pt$plot_id %in% unique(s$plot_id), , drop = FALSE]
        points(pt$x_rel_m, pt$y_rel_m, pch = 4, cex = 1.5, lwd = 2)
      }
    })

    ## Save ----

    # Write the tables, the raw tables, the mapping and the flags to a
    # directory. Returns `tables` and `source`, see `rawServer()`
    writeAll <- function(dir) {
      f <- fmtAll()
      fl <- flags()
      src <- file.path(dir, "source")
      dir.create(src, recursive = TRUE, showWarnings = FALSE)
      tables <- character(0)
      for (i in intersect(names(app_tables), names(f))) {
        if (is.null(f[[i]])) {
          next
        }
        tables[[i]] <- file.path(dir, app_tables[[i]]$file)
        utils::write.csv(f[[i]], tables[[i]], row.names = FALSE, na = "")
      }
      map <- used()$map
      map$checks <- thNow()
      # Raw files are kept under their names. A name used for two tables
      # has the name of its table before it
      all_names <- unlist(lapply(names(map$tables), function(t) rv$files[[t]]$name))
      for (t in names(map$tables)) {
        o <- attr(raws[[t]]()$x, "read")
        nm <- rv$files[[t]]$name
        clash <- nm %in% all_names[duplicated(all_names)]
        nm[clash] <- paste0(t, "_", nm[clash])
        # Nor is a raw file saved under the name of a table in the GEO-TREES
        # format, which the format step would read in its place
        reserved <- nm %in% c(vapply(app_tables, `[[`, character(1), "file"),
          "fmt_map.yaml", "flags.csv")
        nm[reserved] <- paste0("raw_", nm[reserved])
        map$tables[[t]]$files <- as.list(nm)
        map$tables[[t]]$read <- list(sep = o$sep, dec = o$dec, skip = as.integer(o$skip))
        file.copy(rv$files[[t]]$path, file.path(src, nm), overwrite = TRUE)
      }
      rawMapWrite(map, file.path(src, "fmt_map.yaml"))
      utils::write.csv(fl, file.path(src, "flags.csv"), row.names = FALSE, na = "")
      list(tables = tables, source = src)
    }

    output$save_summary <- renderUI({
      f <- fmtAll()
      rows <- function(i) format(nrow(f[[i]]), big.mark = ",")
      tagList(
        tags$ul(lapply(intersect(names(app_tables), names(f)), function(i) {
          if (is.null(f[[i]])) NULL else if (i == "taxon") {
            tags$li(paste0("Taxonomy: ", rows("taxon"), " names, with their genus",
              if (!is.null(f$taxon$taxon_family)) " and family", "."))
          } else {
            tags$li(paste0(app_tables[[i]]$label, ": ", rows(i), " rows."))
          }
        })),
        if (is.null(f$pt)) rawHint("The GNSS points of the plots are needed too. Upload them on",
          "the Data page, in the GEO-TREES format, or as a raw table on the first page."),
        rawHint("\"Use these tables\" passes them to the Data page, as if they had been",
          "uploaded there. When the data are saved, the raw tables, the mapping and the",
          "flags are saved in the raw data directory, and the tables are formatted from",
          "them each time the data are processed, into the folder", code("fmt"),
          "of the outputs."))
    })
    output$download <- downloadHandler(
      filename = function() "geotrees_formatted_tables.zip",
      content = function(file) {
        dir <- tempfile("raw_fmt_")
        dir.create(dir)
        writeAll(dir)
        zip::zipr(file, list.files(dir, full.names = TRUE))
      })
    observeEvent(input$use, {
      msg <- c(stepMsg("plots"))
      n_err <- sum(flags()$severity == "error")
      if (n_err > 0) {
        msg <- c(msg, paste(format(n_err, big.mark = ","), if (n_err == 1) "error" else "errors",
          "must be resolved first, see Records which are flagged."))
      }
      if (length(msg) > 0) {
        showNotification(tagList(lapply(utils::head(msg, 6), div)), type = "error",
          duration = 10)
        return()
      }
      dir <- tempfile("raw_fmt_")
      dir.create(dir)
      onDone(writeAll(dir))
    })
  })
}
