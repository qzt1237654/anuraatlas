library(shiny)

# The same files are used from the package checkout and the standalone app.
data_root <- if (file.exists("extdata/Frogs_MFCCs.csv")) "." else ".."
data_root <- normalizePath(data_root, mustWork = TRUE)
Sys.setenv(ANURAATLAS_DATA_DIR = data_root)
code_dir <- if (dir.exists("R")) "R" else "../../R"
if (dir.exists(code_dir)) {
  for (script in list.files(code_dir, "\\.R$", full.names = TRUE)) source(script, local = TRUE)
} else {
  library(anuraatlas)
}
csv_file <- file.path(data_root, "extdata", "Frogs_MFCCs.csv")
calls <- read.csv(csv_file, check.names = FALSE, stringsAsFactors = FALSE)
features <- names(calls)[grepl("^MFCC", names(calls))]
stopifnot(length(features) == 22L)
species <- sort(unique(calls$Species))
families <- sort(unique(calls$Family))
preferred <- if ("HypsiboasCinerascens" %in% species) "HypsiboasCinerascens" else species[1]
latin <- function(x) {
  x[x == "Ameeregatrivittata"] <- "AmeeregaTrivittata"
  x[x == "Rhinellagranulosa"] <- "RhinellaGranulosa"
  x <- gsub("([a-z])([A-Z])", "\\1 \\2", x)
  vapply(x, function(s) paste0(substr(s, 1, 1), tolower(substring(s, 2))), character(1), USE.NAMES = FALSE)
}
display_species <- setNames(species, latin(species))
count_text <- function(x) format(x, big.mark = ",", trim = TRUE)
external <- function(url, label) tags$a(href = url, target = "_blank", rel = "noopener noreferrer", label)
nav_link <- function(page, glyph, title) tags$a(href = paste0("#", page), class = "nav-link",
  `data-nav` = page, icon(glyph), span(title))
go <- function(page, label, style = "secondary") tags$a(href = paste0("#", page),
  class = paste("control", style), label, span(class = "arrow", HTML("&#8594;")))
page_panel <- function(id, ...) tags$section(id = paste0("page-", id),
  `data-page` = id, class = paste("page", if (id == "overview") "is-visible"), ...)
page_heading <- function(title, description) div(class = "page-heading", h1(title), p(description))
metric <- function(value, label) div(class = "metric", strong(count_text(value)), span(label))
csv_button <- function(id, label) downloadButton(id, label, class = "download-btn", icon = icon("download"))
data_link <- "https://www.kaggle.com/datasets/yasserhessein/anuran-calls-mfccs"
uci_link <- "https://doi.org/10.24432/C5CC9H"
photo_link <- "https://www.inaturalist.org/observations/93595259"
source_section <- function() div(class = "provenance",
  h2("Sources & credits"),
  p(strong("Dataset. "), "Juan Colonna, Eduardo Nakamura, Marco Cristo and Marcelo Gordo. Anuran Calls (MFCCs), 2015. Original column names and taxonomic labels are preserved in the downloads. ",
    external(data_link, "Kaggle dataset"), " \u00b7 ", external(uci_link, "UCI record"), " \u00b7 ",
    external("https://creativecommons.org/licenses/by/4.0/", "Data license (CC BY 4.0)")),
  p(strong("Photograph. "), em("Boana cinerascens"), " by Vincent A. Vos. The image identifies a represented species and is displayed cropped. ",
    external(photo_link, "Original observation"), " \u00b7 ", external("https://creativecommons.org/licenses/by/4.0/", "CC BY")))

# A median profile and interquartile band computed across syllables of one species.
summaries <- lapply(split(calls[, features, drop = FALSE], calls$Species),
  function(rows) vapply(rows, quantile, numeric(3), probs = c(.25, .5, .75), names = FALSE))
profile_graph <- function(label) {
  q <- summaries[[label]]
  xs <- seq(44, 657, length.out = length(features))
  ys <- function(y) 117 - y * 90
  points <- function(x, y) paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
  band <- points(c(xs, rev(xs)), c(ys(q[1, ]), rev(ys(q[3, ]))))
  ticks <- c(-1, -.5, 0, .5, 1)
  grid <- paste(sprintf('<line x1="44" x2="657" y1="%1$.1f" y2="%1$.1f" stroke="#e5e3da"/><text x="33" y="%2$.1f" text-anchor="end">%3$s</text>',
    ys(ticks), ys(ticks) + 4, format(ticks, trim = TRUE)), collapse = "")
  tick_ids <- c(1, 4, 7, 10, 13, 16, 19, 22)
  xticks <- paste(sprintf('<text x="%.1f" y="229" text-anchor="middle">%d</text>', xs[tick_ids], tick_ids), collapse = "")
  line <- points(xs, ys(q[2, ]))
  dots <- paste(sprintf('<circle cx="%.1f" cy="%.1f" r="2.8" fill="#995036"/>', xs, ys(q[2, ])), collapse = "")
  HTML(sprintf('<svg class="profile-graph" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 680 254" role="img" aria-label="Median and middle 50 percent of normalized coefficients for %s"><g font-family="Arial,sans-serif" font-size="12" fill="#65675f">%s%s<text x="350" y="250" text-anchor="middle">MFCC index</text></g><polygon fill="#e9c6b2" opacity=".8" points="%s"/><polyline fill="none" stroke="#995036" stroke-width="2.7" stroke-linejoin="round" points="%s"/>%s</svg>',
    latin(label), grid, xticks, band, line, dots))
}

ui <- fluidPage(
  title = "Anura Atlas | Frog call database",
  tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "icon", href = "mark.svg", type = "image/svg+xml"),
    tags$link(rel = "stylesheet", href = "atlas.css"),
    tags$script(src = "navigation.js", defer = NA)),
  tags$a(href = "#maincontent", class = "skip-link", "Skip to content"),
  div(class = "workspace",
    tags$aside(class = "sidebar",
      tags$a(href = "#overview", class = "brand", tags$img(src = "mark.svg", alt = ""), "Anura Atlas"),
      tags$nav(`aria-label` = "Main navigation",
        nav_link("overview", "compass", "Overview"), nav_link("database", "database", "Call database"),
        nav_link("predict", "sliders", "Species classifier"), nav_link("reference", "book-open", "Field notes")),
      div(class = "side-foot", icon("leaf"), div(strong("BIO215"), span("Bioinformatics capstone")))),
    tags$main(id = "maincontent", tabindex = "-1",
      div(class = "topline", span(class = "crumb", "Workspace", span(class = "slash", "/"), strong(id = "currentPage", "Overview")),
        tags$a(class = "source-link", href = uci_link, target = "_blank", rel = "noopener", "Dataset source ", HTML("&#8599;"))),
      page_panel("overview",
        div(class = "hero",
          tags$img(class = "hero-image", src = "boana.jpg", alt = "Green Boana cinerascens tree frog perched on a twig"),
          div(class = "hero-shade"),
          div(class = "hero-copy", span(class = "hero-kicker", "NEOTROPICAL BIOACOUSTICS"),
            h1("The frog call", tags$br(), em("atlas.")),
            p("Explore the acoustic signatures of ten frog species recorded in Brazil and Argentina."),
            go("database", "Explore the calls", "light")),
          tags$a(class = "photo-caption", href = "#reference", em("Boana cinerascens"), span("Photo by Vincent A. Vos"))),
        div(class = "metrics", metric(nrow(calls), "Call syllables"), metric(length(unique(calls$RecordID)), "Recording IDs"),
          metric(length(species), "Species labels"), metric(length(features), "MFCCs per syllable")),
        div(class = "overview-lower",
          div(class = "panel profile-panel", div(class = "section-title", h2("Acoustic fingerprint"),
            selectInput("profile_species", "Profile species", choices = display_species, selected = preferred, selectize = FALSE)),
            p("How the normalized coefficients vary across a species' syllables."),
            uiOutput("fingerprint"), div(class = "plot-legend", span(class = "legend-line"), "Median", span(class = "legend-band"), "Middle 50%")),
          div(class = "panel counts-panel", h2("Species composition"),
            p("Share of syllables in the archive."), uiOutput("composition"),
            tags$a(href = "#database", class = "text-link", "Browse every species ", HTML("&#8594;"))))),
      page_panel("database",
        page_heading("Call database", "Search the original syllables by taxon or recording ID. Each row contains one segmented call syllable."),
        div(class = "filter-grid panel",
          textInput("query", "Search labels or record ID", placeholder = "e.g. cinerascens or 36"),
          selectInput("family", "Family", choices = c("All families" = "", families), selectize = FALSE),
          selectInput("species_filter", "Species", choices = c("All species" = "", display_species), selectize = FALSE),
          actionButton("clear", "Reset filters", class = "clear-btn")),
        div(class = "panel table-panel", div(class = "section-title", h2("Call records"),
          div(class = "button-row", csv_button("filtered_csv", "Filtered CSV"), csv_button("original_csv", "Full dataset"))),
          textOutput("result_count", container = function(...) tags$p(class = "status", ...)),
          DT::DTOutput("records")),
        div(class = "panel", h2("Filtered collection"), p("Syllable counts for each species in the current selection."), uiOutput("filtered_composition"))),
      page_panel("predict",
        page_heading("Species classifier", "Identify the closest of the ten reference species from a syllable's 22 normalized acoustic coefficients."),
        tabsetPanel(id = "mode", type = "pills",
          tabPanel("Single syllable", value = "single",
            div(class = "predict-grid", div(class = "panel input-panel", h2("Input profile"),
               p("Choose an example or edit the coefficients below. The largest absolute value must be 1."),
              selectInput("exemplar", "Load an example", choices = display_species, selected = preferred, selectize = FALSE),
              tags$details(open = NA, tags$summary("Edit 22 MFCC values"),
                div(class = "number-grid", lapply(seq_along(features), function(i) {
                  numericInput(paste0("m", i), sprintf("MFCC %02d", i),
                    value = calls[[features[i]]][match(preferred, calls$Species)], step = "any")
                }))),
              actionButton("run_single", "Classify syllable", icon = icon("arrow-right"), class = "primary-btn")),
              div(class = "panel result-panel", h2("Classification"), uiOutput("single_result")))),
          tabPanel("Batch CSV", value = "batch",
            div(class = "panel", h2("Classify a batch"),
               p("Use one row per syllable and include all 22 MFCC columns. Normalize each row by dividing by its largest absolute coefficient."),
              div(class = "button-row", csv_button("template", "Example CSV"),
                actionButton("demo_batch", "Run example batch", class = "secondary-btn")),
              fileInput("uploaded", "Upload feature CSV (up to 5 MB)", accept = c(".csv", "text/csv")),
              actionButton("run_batch", "Classify uploaded CSV", icon = icon("arrow-right"), class = "primary-btn")),
            div(class = "panel", h2("Batch results"), uiOutput("batch_status"), DT::DTOutput("batch_table")))),
        p(class = "scope-note", strong("Model scope. "), "Use coefficients extracted and normalized as in the source dataset. Raw audio and species outside the reference collection require separate evaluation.")),
      page_panel("reference",
        page_heading("Field notes", "A reading guide to the collection, its acoustic measurements and the labels used by the classifier."),
        div(class = "panel", h2("About the collection"),
          p("Colonna and colleagues segmented field recordings into frog-call syllables. Each row describes the spectral shape of a single syllable using mel-frequency cepstral coefficients (MFCCs). The archive includes recordings from the Brazilian Amazon, the Atlantic Forest and C\u00f3rdoba, Argentina."),
          p("The authors divided each row by its largest absolute coefficient. Values describe relative spectral shape within a syllable. A coefficient index is a cepstral dimension, and has no single frequency or time coordinate."),
          p("Syllables with the same RecordID come from the same recording. To assess transfer to new individuals, all rows from a recording must stay together during model evaluation.")),
        div(class = "panel", h2("Reading a prediction"),
          p("The classifier uses gradient-boosted trees to compare a syllable with ten known taxa. The model combines the 22 supplied coefficients with three within-syllable summaries of coefficient magnitude."),
          p("On 2,004 syllables from 15 held-out recordings, it assigned the source species to 1,499 syllables (74.8%). Macro F1 was 0.521. Several species were difficult to distinguish, and the small number of recordings limits the precision of these estimates. A prediction can guide expert review of a call.")),
        div(class = "panel", h2("Data dictionary"),
          tags$dl(class = "dictionary", tags$dt("Family"), tags$dd("Source-assigned taxonomic family. Used for browsing."),
            tags$dt("Genus"), tags$dd("Source-assigned genus. Used for browsing."),
            tags$dt("Species"), tags$dd("Source-assigned species label and classification target. Exports retain source spelling."),
            tags$dt("RecordID"), tags$dd("Identifier linking syllables to the same recording and individual."),
            tags$dt("MFCCs_1 to MFCCs_22"), tags$dd("The 22 dimensionless numeric predictors. The table below gives their observed ranges and medians. Raw source headers may contain spaces.")),
          DT::DTOutput("dictionary_table")),
        div(class = "panel", source_section())),
      tags$footer(class = "main-footer", span("Anura Atlas"), span("Anuran Calls (MFCCs) \u00b7 BIO215")))))

server <- function(input, output, session) {
  output$fingerprint <- renderUI({ req(input$profile_species); profile_graph(input$profile_species) })
  species_bars <- function(rows, max_items = Inf, share = FALSE) {
    if (!nrow(rows)) return(p("No syllables match the selected filters."))
    counts <- sort(table(rows$Species), decreasing = TRUE)
    visible <- head(counts, min(max_items, length(counts)))
    div(class = "bar-list", lapply(seq_along(visible), function(i) {
      value <- as.numeric(visible[i])
      div(class = "chart-row",
        div(class = "chart-name", em(latin(names(visible)[i])), span(if (share) sprintf("%.1f%%", 100 * value / nrow(rows)) else count_text(value))),
        div(class = "bar-track", div(class = "bar-fill", style = sprintf("width:%.4f%%", 100 * value / max(counts)))))
    }))
  }
  output$composition <- renderUI(species_bars(calls, 4, TRUE))
  observeEvent(input$family, {
    eligible <- if (nzchar(input$family)) sort(unique(calls$Species[calls$Family == input$family])) else species
    current <- isolate(input$species_filter)
    selected <- if (length(current) && current %in% eligible) current else ""
    updateSelectInput(session, "species_filter", choices = c("All species" = "", setNames(eligible, latin(eligible))), selected = selected)
  })
  observeEvent(input$clear, {
    updateTextInput(session, "query", value = "")
    updateSelectInput(session, "species_filter", selected = "")
    updateSelectInput(session, "family", selected = "")
  })
  filtered <- reactive({
    rows <- calls
    if (isTruthy(input$family)) rows <- rows[rows$Family == input$family, , drop = FALSE]
    if (isTruthy(input$species_filter)) rows <- rows[rows$Species == input$species_filter, , drop = FALSE]
    query <- if (is.null(input$query)) "" else trimws(tolower(input$query))
    if (nzchar(query)) {
      matched <- if (grepl("^[0-9]+$", query)) as.character(rows$RecordID) == query else
        grepl(query, tolower(paste(rows$Family, rows$Genus, rows$Species, latin(rows$Species))), fixed = TRUE)
      rows <- rows[matched, , drop = FALSE]
    }
    rows
  })
  output$result_count <- renderText({
    rows <- filtered()
    sprintf("%s of %s syllables \u00b7 %d recording IDs \u00b7 %d species", count_text(nrow(rows)), count_text(nrow(calls)), length(unique(rows$RecordID)), length(unique(rows$Species)))
  })
  table_view <- function(df, page_size = 8, scroll = TRUE) DT::datatable(df, rownames = FALSE,
    class = "compact stripe hover", selection = "none", escape = TRUE,
    options = list(pageLength = page_size, lengthChange = FALSE, searching = FALSE, scrollX = scroll,
      autoWidth = FALSE, order = list(), dom = "tip", language = list(emptyTable = "No rows match the current selection.")))
  output$records <- DT::renderDT({
    ordered <- filtered()[, c("RecordID", "Species", "Genus", "Family", features), drop = FALSE]
    view <- table_view(ordered)
    DT::formatRound(view, columns = features, digits = 4, mark = "")
  }, server = TRUE)
  output$original_csv <- downloadHandler(filename = "Frogs_MFCCs.csv", content = function(path) file.copy(csv_file, path, overwrite = TRUE))
  output$filtered_csv <- downloadHandler(filename = "anura-filtered.csv", content = function(path) write.csv(filtered(), path, row.names = FALSE))
  output$filtered_composition <- renderUI(species_bars(filtered()))
  output$dictionary_table <- DT::renderDT({
    df <- data.frame(Column = trimws(features), Index = seq_along(features),
      Minimum = sapply(calls[features], min), Median = sapply(calls[features], median), Maximum = sapply(calls[features], max), check.names = FALSE)
    DT::formatRound(table_view(df, 8), c("Minimum", "Median", "Maximum"), digits = 4)
  })

  observeEvent(input$exemplar, {
    row <- match(input$exemplar, calls$Species)
    req(!is.na(row))
    for (i in seq_along(features)) updateNumericInput(session, paste0("m", i), value = calls[[features[i]]][row])
  }, ignoreInit = TRUE)
  read_fields <- reactive({
    vals <- vapply(seq_along(features), function(i) {
      val <- input[[paste0("m", i)]]
      if (length(val) != 1L) NA_real_ else as.numeric(val)
    }, numeric(1))
    setNames(as.data.frame(as.list(vals)), features)
  })
  do_predict <- function(df) {
    if (!nrow(df)) stop("Add at least one row of numeric coefficients.")
    classes <- as.character(predict_species(df))
    data.frame(input_row = seq_len(nrow(df)), predicted_species = classes, check.names = FALSE)
  }
  single <- reactiveVal(NULL)
  observeEvent(input$run_single, {
    df <- read_fields()
    answer <- tryCatch(do_predict(df), error = function(e) conditionMessage(e))
    single(list(inputs = df, value = answer))
  })
  current_single <- reactive({
    info <- single()
    if (is.null(info) || !identical(info$inputs, read_fields())) return(NULL)
    info$value
  })
  output$single_result <- renderUI({
    value <- current_single()
    if (is.null(value)) return(div(class = "result-empty", icon("wave-square"), p("Run the classifier to identify this syllable.")))
    if (is.character(value)) return(div(class = "error-message", role = "alert", value))
    label <- value$predicted_species[1]
    scores <- head(sort(unlist(predict_scores(read_fields())), decreasing = TRUE), 3)
    div(class = "prediction", `aria-live` = "polite", span(class = "result-label", "PREDICTED SPECIES"),
      h3(em(latin(label))), p("Family ", strong(calls$Family[match(label, calls$Species)])),
      div(class = "score-list", strong("Leading class scores"), lapply(seq_along(scores), function(i) {
      div(class = "chart-row", div(class = "chart-name", em(latin(names(scores)[i])), span(sprintf("%.3f", scores[i]))),
        div(class = "bar-track", div(class = "bar-fill", style = sprintf("width:%.3f%%", 100 * scores[i]))))
      }), p(class = "score-note", "Scores summarize model preference among the ten reference labels.")),
      csv_button("single_csv", "Export result"))
  })
  output$single_csv <- downloadHandler(filename = "anura-single-prediction.csv", content = function(path) {
    out <- current_single(); req(is.data.frame(out)); write.csv(out, path, row.names = FALSE)
  })
  toy <- calls[match(species, calls$Species), features, drop = FALSE]
  names(toy) <- paste0("MFCCs_", seq_along(features))
  output$template <- downloadHandler(filename = "anura-example-features.csv", content = function(path) write.csv(toy, path, row.names = FALSE))
  batch <- reactiveVal(NULL)
  observeEvent(input$uploaded, batch(NULL))
  observeEvent(input$demo_batch, batch(list(value = tryCatch(do_predict(toy), error = function(e) conditionMessage(e)), from = "Example batch")))
  observeEvent(input$run_batch, {
    result <- tryCatch({
      if (is.null(input$uploaded)) stop("Choose a CSV file first, or select Run example batch.")
      if (tolower(tools::file_ext(input$uploaded$name)) != "csv") stop("Choose a comma-separated .csv file.")
      df <- read.csv(input$uploaded$datapath, check.names = FALSE, stringsAsFactors = FALSE)
      do_predict(df)
    }, error = function(e) conditionMessage(e))
    batch(list(value = result, from = if (is.null(input$uploaded)) "Upload" else input$uploaded$name))
  })
  output$batch_status <- renderUI({
    info <- batch()
    if (is.null(info)) return(p("Results will appear here after classification."))
    if (is.character(info$value)) return(div(class = "error-message", role = "alert", info$value))
    div(class = "button-row", p(class = "status", sprintf("%s \u00b7 %s classified rows, in input order.", info$from, count_text(nrow(info$value)))),
      csv_button("batch_csv", "Export predictions"))
  })
  output$batch_table <- DT::renderDT({
    info <- batch(); req(!is.null(info), is.data.frame(info$value))
    table_view(info$value)
  })
  output$batch_csv <- downloadHandler(filename = "anura-batch-predictions.csv", content = function(path) {
    out <- batch()$value; req(is.data.frame(out)); write.csv(out, path, row.names = FALSE)
  })
}
shinyApp(ui, server)
