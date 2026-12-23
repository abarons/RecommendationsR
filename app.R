# Interfaccia Shiny per addestrare Apriori e consultare le raccomandazioni.

if (!requireNamespace("shiny", quietly = TRUE) ||
    !requireNamespace("bslib", quietly = TRUE)) {
  stop("Installare i pacchetti 'shiny' e 'bslib' per avviare questa app.", call. = FALSE)
}

app_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(app_dir, "R", "market_basket.R"), local = TRUE)
sample_path <- file.path(app_dir, "samples", "customer_items_sample.csv")
options(shiny.maxRequestSize = 25 * 1024^2)

theme <- bslib::bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#256D64"
)

ui <- bslib::page_sidebar(
  title = "Recommendations - Market Basket",
  theme = theme,
  fillable = FALSE,
  sidebar = bslib::sidebar(
    width = 340,
    shiny::h5("Dati cliente-articolo"),
    shiny::fileInput(
      "mba_file",
      "Carica un CSV",
      accept = ".csv"
    ),
    shiny::actionButton(
      "load_sample",
      "Usa il dataset di esempio",
      class = "btn btn-outline-primary w-100"
    ),
    shiny::uiOutput("input_status"),
    shiny::hr(),
    shiny::numericInput(
      "min_support",
      "Supporto minimo",
      value = 0.01,
      min = 0.001,
      max = 1,
      step = 0.005
    ),
    shiny::numericInput(
      "min_confidence",
      "Confidence minima",
      value = 0.2,
      min = 0,
      max = 1,
      step = 0.05
    ),
    shiny::numericInput("maxlen", "Lunghezza massima regola", value = 4, min = 2, max = 8, step = 1),
    shiny::numericInput(
      "top_n",
      "Suggerimenti per cliente",
      value = 5,
      min = 1,
      max = 100,
      step = 1
    ),
    shiny::actionButton(
      "run_recommendations",
      "Addestra e genera suggerimenti",
      class = "btn btn-primary w-100"
    ),
    shiny::p(
      class = "small text-muted mt-3",
      "Ogni riga rappresenta un articolo acquistato. Il basket e' raggruppato per cliente."
    )
  ),
  shiny::tags$head(shiny::tags$style(htmltools::HTML("
    body { background: #f5f8fa; }
    .bslib-sidebar-layout > .sidebar { border-right: 1px solid #e4ebef; }
    .metric-card { min-width: 0; }
    .metric-card .card-body {
      display: flex;
      flex-direction: row;
      align-items: center;
      justify-content: space-between;
      gap: .4rem;
      min-height: 0;
      padding: .35rem .65rem;
    }
    .metric-label { color: #5b6b73; font-size: .9rem; }
    .metric-value { font-size: 1.5rem; line-height: 1.2; font-weight: 700; color: #256d64; }
    .card-body { min-width: 0; }
    .table { font-size: .85rem; }
    .table > :not(caption) > * > * { padding: .35rem .45rem; }
    .app-note { color: #5b6b73; }
    @media (max-width: 767px) {
      .metric-card .card-body { padding: .35rem .55rem; }
      .metric-value { font-size: 1.25rem; }
    }
    @media (max-height: 600px) {
      .shiny-plot-output { height: 135px !important; }
    }
  "))),
  bslib::layout_columns(
    col_widths = c(4, 4, 4),
    row_heights = "auto",
    gap = "0.75rem",
    fill = FALSE,
    fillable = FALSE,
    bslib::card(
      fill = FALSE,
      class = "metric-card",
      shiny::div(class = "metric-label", "Clienti"),
      shiny::div(class = "metric-value", shiny::textOutput("customer_count"))
    ),
    bslib::card(
      fill = FALSE,
      class = "metric-card",
      shiny::div(class = "metric-label", "Regole valide"),
      shiny::div(class = "metric-value", shiny::textOutput("rule_count"))
    ),
    bslib::card(
      fill = FALSE,
      class = "metric-card",
      shiny::div(class = "metric-label", "Raccomandazioni"),
      shiny::div(class = "metric-value", shiny::textOutput("recommendation_count"))
    )
  ),
  bslib::navset_card_tab(
    id = "results_tab",
    bslib::nav_panel(
      "Panoramica",
      bslib::layout_columns(
        col_widths = c(6, 6),
        row_heights = "auto",
        gap = "0.75rem",
        fill = FALSE,
        fillable = FALSE,
        bslib::card(
          fill = FALSE,
          bslib::card_header("Articoli consigliati piu' spesso"),
          shiny::plotOutput("popular_items_plot", height = "210px")
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("Regole principali"),
          shiny::tableOutput("rules_table")
        )
      )
    ),
    bslib::nav_panel(
      "Raccomandazioni",
      bslib::card(
        fill = FALSE,
        bslib::card_header("Suggerimenti per cliente"),
        shiny::p(
          class = "app-note",
          "Anteprima dei primi 15 suggerimenti; il download contiene tutti i risultati. Gli articoli gia' acquistati sono esclusi."
        ),
        shiny::tableOutput("recommendations_table"),
        shiny::downloadButton(
          "download_recommendations",
          "Scarica raccomandazioni CSV",
          class = "btn btn-success"
        )
      )
    ),
    bslib::nav_panel(
      "Esporta",
      bslib::card(
        fill = FALSE,
        bslib::card_header("Scarica i risultati completi"),
        shiny::p(
          class = "app-note",
          "Il CSV completo si trova nella scheda Raccomandazioni. Qui puoi scaricare le regole e il modello addestrato."
        ),
        shiny::downloadButton(
          "download_rules",
          "Scarica regole CSV",
          class = "btn btn-outline-secondary ms-2"
        ),
        shiny::downloadButton(
          "download_model",
          "Scarica modello RDS",
          class = "btn btn-outline-secondary ms-2"
        )
      )
    )
  )
)

server <- function(input, output, session) {
  loaded_data <- shiny::reactiveVal(NULL)
  source_label <- shiny::reactiveVal("Carica un file o scegli il dataset di esempio.")
  analysis <- shiny::reactiveVal(NULL)

  # Valida i file in un solo punto e mostra all'utente gli errori di formato.
  load_data <- function(path, label) {
    analysis(NULL)
    tryCatch({
      data <- read_mba_input(path)
      loaded_data(data)
      customer_count <- length(unique(data$CustomerIdCode))
      source_label(sprintf("%s - %d righe, %d clienti", label, nrow(data), customer_count))
      shiny::showNotification("Dataset caricato e validato.", type = "message")
    }, error = function(error) {
      loaded_data(NULL)
      source_label("Caricamento non riuscito.")
      shiny::showNotification(
        conditionMessage(error),
        type = "error",
        duration = NULL
      )
    })
  }

  shiny::observeEvent(input$mba_file, {
    shiny::req(input$mba_file$datapath)
    load_data(input$mba_file$datapath, input$mba_file$name)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$load_sample, {
    load_data(sample_path, "Dataset sintetico")
  })

  output$input_status <- shiny::renderUI({
    shiny::tags$p(class = "small text-muted mt-2", source_label())
  })

  # I risultati non restano visibili dopo aver cambiato dati o parametri.
  shiny::observeEvent(list(
    input$min_support,
    input$min_confidence,
    input$maxlen,
    input$top_n
  ), {
    analysis(NULL)
  }, ignoreInit = TRUE)

  # Addestra Apriori e genera le raccomandazioni solo su richiesta.
  shiny::observeEvent(input$run_recommendations, {
    data <- loaded_data()
    if (is.null(data)) {
      shiny::showNotification("Carica prima un dataset cliente-articolo.", type = "warning")
      analysis(NULL)
      return()
    }

    result <- tryCatch(
      shiny::withProgress(message = "Analisi delle associazioni...", value = 0, {
        shiny::incProgress(0.1, detail = "Costruzione dei basket")
        trained <- train_apriori_model(
          data,
          min_support = input$min_support,
          min_confidence = input$min_confidence,
          maxlen = input$maxlen
        )
        shiny::incProgress(0.7, detail = "Generazione delle raccomandazioni")
        recommendations <- recommend_for_input(
          data,
          trained$model,
          top_n = input$top_n
        )
        shiny::incProgress(0.2, detail = "Completato")
        list(
          model = trained$model,
          recommendations = recommendations,
          customer_count = trained$model$training_customer_count
        )
      }),
      error = function(error) {
        shiny::showNotification(
          conditionMessage(error),
          type = "error",
          duration = NULL
        )
        NULL
      }
    )
    analysis(result)
  }, ignoreInit = TRUE)

  output$customer_count <- shiny::renderText({
    result <- analysis()
    shiny::req(result)
    format(result$customer_count, big.mark = ",")
  })
  output$rule_count <- shiny::renderText({
    result <- analysis()
    shiny::req(result)
    length(result$model$rules)
  })
  output$recommendation_count <- shiny::renderText({
    result <- analysis()
    shiny::req(result)
    format(nrow(result$recommendations), big.mark = ",")
  })
  output$rules_table <- shiny::renderTable({
    result <- analysis()
    shiny::req(result)
    rules <- rules_to_data_frame(result$model$rules)
    if (nrow(rules) == 0L) {
      return(data.frame(Informazione = "Nessuna regola supera i parametri selezionati."))
    }
    rules <- rules[order(-rules$confidence, -rules$lift), , drop = FALSE]
    visible_columns <- intersect(
      c("RuleID", "rules", "support", "confidence", "lift"),
      names(rules)
    )
    head(rules[, visible_columns, drop = FALSE], 2L)
  }, rownames = FALSE, digits = 3, striped = TRUE)
  output$recommendations_table <- shiny::renderTable({
    result <- analysis()
    shiny::req(result)
    if (nrow(result$recommendations) == 0L) {
      return(data.frame(Informazione = "Non sono disponibili suggerimenti per questi basket."))
    }
    head(result$recommendations, 5L)
  }, rownames = FALSE, digits = 3, striped = TRUE)
  output$popular_items_plot <- shiny::renderPlot({
    result <- analysis()
    shiny::req(result)
    shiny::req(
      is.numeric(session$clientData$output_popular_items_plot_width),
      session$clientData$output_popular_items_plot_width > 100
    )
    recommendations <- result$recommendations
    if (nrow(recommendations) == 0L) {
      graphics::plot.new()
      graphics::text(0.5, 0.5, "Nessun suggerimento da visualizzare")
      return(invisible(NULL))
    }
    counts <- sort(table(recommendations$RHS), decreasing = TRUE)
    counts <- head(counts, 8L)
    colors <- grDevices::hcl.colors(length(counts), "Teal")
    graphics::par(mar = c(3, 6, 2, 1))
    graphics::barplot(
      counts,
      horiz = TRUE,
      las = 1,
      cex.names = 0.75,
      col = colors,
      xlab = "Numero di suggerimenti",
      main = "Articoli suggeriti piu' spesso"
    )
  }, res = 96, execOnResize = TRUE)
  output$download_recommendations <- shiny::downloadHandler(
    filename = function() "customer_recommendations.csv",
    content = function(file) {
      result <- analysis()
      shiny::req(result)
      utils::write.csv(result$recommendations, file, row.names = FALSE)
    }
  )
  output$download_rules <- shiny::downloadHandler(
    filename = function() "association_rules.csv",
    content = function(file) {
      result <- analysis()
      shiny::req(result)
      utils::write.csv(
        rules_to_data_frame(result$model$rules),
        file,
        row.names = FALSE
      )
    }
  )
  output$download_model <- shiny::downloadHandler(
    filename = function() "apriori_model.rds",
    content = function(file) {
      result <- analysis()
      shiny::req(result)
      saveRDS(result$model, file)
    }
  )
}

shiny::shinyApp(ui = ui, server = server)
