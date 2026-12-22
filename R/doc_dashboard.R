#' Explore documents in an interactive dashboard
#'
#' Opens a 'shiny' application in which you can upload documents, change the
#' settings, look at all the plots and tables, search the text, ask questions
#' and download a report. It runs on your own computer and does not send the
#' documents anywhere.
#'
#' Requires the 'shiny' and 'bslib' packages. If 'plotly' is installed, charts
#' can be switched to interactive versions.
#'
#' @param x The result of [doc_analyse()], a file path, or `NULL` to start
#'   with an empty dashboard and upload documents there.
#' @param model An optional language model for the question panel. See
#'   [doc_ask()].
#' @param max_upload_mb Largest upload in megabytes.
#' @param ... Passed to `shiny::shinyApp()` as `options`, for example
#'   `port = 4000`.
#'
#' @return A 'shiny' application object. Printing it, which happens
#'   automatically at the console, starts the dashboard.
#' @export
#' @examples
#' if (requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("bslib", quietly = TRUE)) {
#'   app <- doc_dashboard()
#'   class(app)
#' }
#' if (interactive()) {
#'   doc_dashboard(doc_example("article.docx"))
#' }
doc_dashboard <- function(x = NULL, model = NULL, max_upload_mb = 50, ...) {
  need_pkg("shiny", "for the dashboard")
  need_pkg("bslib", "for the dashboard")
  max_upload_mb <- check_count(max_upload_mb, "max_upload_mb")
  as_model(model)
  start <- if (!is.null(x)) as_docuviz(x)
  shiny::shinyApp(
    ui = dashboard_ui(), server = dashboard_server(start, model),
    onStart = function() {
      old <- options(shiny.maxRequestSize = max_upload_mb * 1024^2)
      shiny::onStop(function() options(old))
    },
    options = list(...))
}

dash_plots <- list(
  Words = c("Word cloud" = "wordcloud", "Frequent words" = "frequency",
            "Frequent phrases" = "phrases", "Keywords by part" = "keywords",
            "Where words occur" = "dispersion",
            "Words across the text" = "heatmap",
            "Rank and frequency" = "zipf"),
  Topics = c("Topics" = "topics", "Topic mix" = "topic_mix",
             "Topic clouds" = "topic_cloud"),
  Sentiment = c("Through the text" = "sentiment",
                "By part" = "sentiment_parts",
                "Words behind the scores" = "sentiment_words",
                "Emotions" = "emotions"),
  Structure = c("Word network" = "network", "Length of parts" = "structure",
                "Sentence length" = "lengths", "Reading ease" = "readability",
                "Years mentioned" = "timeline"),
  Compare = c("Similarity" = "similarity", "Grouping" = "tree",
              "Distinctive words" = "distinctive",
              "Comparative clouds" = "comparison_cloud"),
  Data = c("Numeric columns" = "data_numeric",
           "Categories" = "data_categories",
           "Correlation" = "data_correlation", "Trend" = "data_trend",
           "Missing values" = "data_missing"))

dash_tables <- list(
  Words = c("Word frequencies" = "frequency", "Phrases" = "phrases",
            "Key phrases (RAKE)" = "rake", "TextRank" = "textrank"),
  Topics = c("Topic words" = "topic_terms", "Passages" = "topic_passages"),
  Sentiment = c("Sentences" = "sentences", "Opinion words" = "opinion"),
  Structure = c("Headings" = "headings", "Statistics by section" =
                  "section_stats", "Network words" = "nodes",
                "References" = "references", "Citations" = "citations"),
  Compare = c("Groups" = "groups", "Distinctive words" = "distinctive",
              "Shared words" = "common"),
  Data = c("Column summary" = "columns", "Data" = "rows"))

dash_table <- function(x, name, table = 1L) {
  switch(
    name,
    frequency = x$frequency[-1], phrases = x$phrases[-2],
    rake = x$keywords$rake[-1], textrank = x$keywords$textrank[-1],
    topic_terms = x$topics$terms, topic_passages = x$topics$passages,
    sentences = x$sentiment$sentences[c("doc_id", "section_title", "score",
                                        "label", "text")],
    opinion = x$sentiment$words,
    headings = doc_extract(x, "headings"),
    section_stats = if (!is.null(x$tokens)) doc_statistics(x$tokens,
                                                           "section"),
    nodes = x$network$nodes, references = x$references$references,
    citations = x$references$citations, groups = x$comparison$groups,
    distinctive = x$comparison$distinctive, common = x$comparison$common,
    columns = data_table(x, table)$columns, rows = data_table(x, table)$data)
}

dashboard_ui <- function() {
  s <- shiny::tagList
  panel <- function(id) {
    bslib::nav_panel(
      id,
      bslib::layout_columns(
        col_widths = c(5, 4, 3), fill = FALSE,
        shiny::selectInput(paste0(id, "_plot"), "Plot", dash_plots[[id]]),
        if (id == "Data") {
          shiny::selectInput("which_table", "Table", character())
        } else if (id == "Words") {
          shiny::sliderInput("top", "Words to show", 5, 50, 20, 5)
        },
        if (has_pkg("plotly")) {
          shiny::checkboxInput(paste0(id, "_live"), "Interactive", FALSE)
        }),
      bslib::card(full_screen = TRUE, min_height = 520,
                  shiny::uiOutput(paste0(id, "_view"))),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center",
          shiny::selectInput(paste0(id, "_tab"), NULL, dash_tables[[id]]),
          shiny::downloadButton(paste0(id, "_csv"), "Download CSV")),
        shiny::div(style = "max-height: 420px; overflow: auto;",
                   shiny::tableOutput(paste0(id, "_table")))))
  }
  bslib::page_navbar(
    title = "docuViz", id = "nav",
    theme = bslib::bs_theme(version = 5, primary = "#2370cd"),
    sidebar = bslib::sidebar(
      width = 310,
      shiny::fileInput("files", "Documents", multiple = TRUE, accept = paste0(
        ".", doc_formats()$extension[doc_formats()$available])),
      shiny::selectInput("language", "Language", c(
        "Detect" = "auto", setNames(names(lang_names), lang_names))),
      shiny::selectInput("k", "Number of topics", c("Choose for me" = "auto",
                                                    2:10)),
      shiny::textInput("stop", "Extra words to ignore",
                       placeholder = "figure, table"),
      shiny::checkboxInput("stem", "Group word forms", FALSE),
      shiny::actionButton("run", "Analyse", class = "btn-primary"),
      shiny::hr(),
      shiny::selectInput("format", "Report format", c(
        "HTML" = "html", "PDF" = "pdf",
        if (has_pkg("officer")) c("Word" = "docx", "PowerPoint" = "pptx"))),
      shiny::downloadButton("report", "Download report")),
    bslib::nav_panel(
      "Overview",
      shiny::uiOutput("facts"),
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(bslib::card_header("Word cloud"), full_screen = TRUE,
                    shiny::plotOutput("cloud", height = 430)),
        bslib::card(bslib::card_header("Key sentences"),
                    shiny::uiOutput("key"))),
      bslib::card(bslib::card_header("Documents"),
                  shiny::div(style = "overflow-x: auto;",
                             shiny::tableOutput("profile")))),
    !!!lapply(names(dash_plots), panel),
    bslib::nav_panel(
      "Search",
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header("Find a word in context"),
          shiny::textInput("find", "Word or phrase"),
          shiny::div(style = "max-height: 520px; overflow: auto;",
                     shiny::tableOutput("context"))),
        bslib::card(
          bslib::card_header("Ask the document"),
          shiny::textInput("ask", "Question"),
          shiny::actionButton("ask_go", "Ask"),
          shiny::uiOutput("answer")))))
}

dashboard_server <- function(start, model) {
  function(input, output, session) {
    result <- shiny::reactiveVal(start)
    fail <- function(e) {
      shiny::showNotification(conditionMessage(e), type = "error",
                              duration = 10)
      NULL
    }
    # Uploaded files lose their names, so they are copied back first.
    restore_names <- function(f) {
      dir <- tempfile("upload")
      dir.create(dir)
      to <- file.path(dir, make.unique(basename(f$name), sep = "_"))
      file.copy(f$datapath, to)
      list(dir = dir, files = to)
    }
    shiny::observeEvent(input$run, {
      f <- input$files
      if (is.null(f) && is.null(result())) {
        shiny::showNotification("Choose a document first.", type = "warning")
        return()
      }
      shiny::withProgress(message = "Analysing", value = 0.4, {
        out <- tryCatch({
          corpus <- if (is.null(f)) result()$corpus else {
            r <- restore_names(f)
            on.exit(unlink(r$dir, recursive = TRUE))
            doc_read(r$files)
          }
          extra <- squish(strsplit(input$stop, ",", fixed = TRUE)[[1]])
          doc_analyse(
            corpus, language = input$language,
            topics = if (input$k == "auto") "auto" else as.integer(input$k),
            extra_stopwords = extra[nzchar(extra)], stem = input$stem)
        }, error = fail)
      })
      if (!is.null(out)) result(out)
    })
    shiny::observe({
      r <- result()
      n <- names(r$data)
      shiny::updateSelectInput(session, "which_table",
                               choices = setNames(seq_along(n), n))
    })
    have <- shiny::reactive({
      shiny::validate(shiny::need(
        !is.null(result()), "Choose one or more documents and press Analyse."))
      result()
    })
    output$facts <- shiny::renderUI({
      r <- have()
      shiny::tagList(
        shiny::tags$ul(lapply(key_facts(r), shiny::tags$li)),
        if (length(r$notes)) {
          shiny::tags$details(shiny::tags$summary("Notes"), shiny::tags$ul(
            lapply(r$notes, shiny::tags$li)))
        })
    })
    output$cloud <- shiny::renderPlot({
      r <- have()
      shiny::validate(shiny::need(r$frequency, "There is no text to draw."))
      suppressWarnings(print(doc_wordcloud(r) +
                               ggplot2::labs(title = NULL)))
    })
    output$key <- shiny::renderUI({
      s <- have()$summary$text
      if (!length(s)) return("There are no key sentences.")
      shiny::tags$ul(lapply(s, shiny::tags$li))
    })
    output$profile <- shiny::renderTable(have()$profile, striped = TRUE,
                                         digits = 1, na = "")
    table_no <- function() {
      v <- suppressWarnings(as.integer(input$which_table))
      if (length(v) != 1L || is.na(v)) 1L else v
    }
    lapply(names(dash_plots), function(id) {
      current <- shiny::reactive({
        p <- tryCatch(build_plot(have(), input[[paste0(id, "_plot")]],
                                 input$top %||% 20L, table_no()),
                      error = function(e) NULL)
        shiny::validate(shiny::need(
          p, "This plot does not apply to the document."))
        p
      })
      live <- shiny::reactive({
        isTRUE(input[[paste0(id, "_live")]]) &&
          !grepl("cloud", input[[paste0(id, "_plot")]])
      })
      output[[paste0(id, "_view")]] <- shiny::renderUI({
        if (live()) {
          plotly::plotlyOutput(paste0(id, "_plotly"), height = "560px")
        } else {
          shiny::plotOutput(paste0(id, "_static"), height = "560px")
        }
      })
      output[[paste0(id, "_static")]] <- shiny::renderPlot({
        suppressWarnings(print(current()))
      }, res = 96)
      if (has_pkg("plotly")) {
        output[[paste0(id, "_plotly")]] <- plotly::renderPlotly({
          suppressWarnings(plotly::ggplotly(current()))
        })
      }
      tab <- shiny::reactive({
        d <- dash_table(have(), input[[paste0(id, "_tab")]], table_no())
        shiny::validate(shiny::need(
          !is.null(d) && nrow(d), "There is no table for this document."))
        d
      })
      output[[paste0(id, "_table")]] <- shiny::renderTable({
        display_table(head_n(tab(), 500L))
      }, striped = TRUE, na = "")
      output[[paste0(id, "_csv")]] <- shiny::downloadHandler(
        filename = function() paste0(input[[paste0(id, "_tab")]], ".csv"),
        content = function(file) {
          utils::write.csv(tab(), file, row.names = FALSE,
                           fileEncoding = "UTF-8")
        })
    })
    output$context <- shiny::renderTable({
      q <- squish(input$find %||% "")
      shiny::req(nzchar(q))
      d <- doc_context(have(), q)
      shiny::validate(shiny::need(nrow(d), "Not found."))
      head_n(d, 200L)
    })
    answer <- shiny::eventReactive(input$ask_go, {
      shiny::req(nzchar(squish(input$ask)))
      tryCatch(doc_ask(have(), input$ask, model = model), error = fail)
    })
    output$answer <- shiny::renderUI({
      a <- answer()
      shiny::req(a)
      shiny::tagList(
        if (!is.null(a$answer)) shiny::p(a$answer),
        if (!nrow(a$passages)) shiny::p("No matching passages."),
        lapply(seq_len(nrow(a$passages)), function(i) {
          shiny::tagList(shiny::tags$h6(a$passages$section_title[i]),
                         shiny::p(a$passages$text[i]))
        }))
    })
    output$report <- shiny::downloadHandler(
      filename = function() paste0("document_report.", input$format),
      content = function(file) {
        shiny::withProgress(message = "Writing the report", value = 0.5, {
          tmp <- doc_report(have(), format = input$format, open = FALSE)
          on.exit(unlink(tmp))
          file.copy(tmp, file, overwrite = TRUE)
        })
      })
  }
}
