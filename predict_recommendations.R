# Genera raccomandazioni per i basket in input usando un modello Apriori salvato.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_arg) != 1L) {
  stop("Impossibile determinare il percorso dello script.", call. = FALSE)
}
script_path <- normalizePath(sub("^--file=", "", script_arg), winslash = "/", mustWork = TRUE)
project_dir <- dirname(script_path)
source(file.path(project_dir, "R", "market_basket.R"))

default_options <- list(
  input = file.path(project_dir, "input", "customer_items.csv"),
  model = file.path(project_dir, "output", "apriori_model.rds"),
  output = file.path(project_dir, "output", "customer_recommendations.csv"),
  `top-n` = "0"
)
args <- commandArgs(trailingOnly = TRUE)
if (identical(args, "--help")) {
  cat(
    "Uso: Rscript Recommendations/predict_recommendations.R [--input FILE]",
    "[--model FILE] [--output FILE] [--top-n N]\n",
    "Usare --top-n 0 per restituire tutte le raccomandazioni.\n"
  )
  quit(status = 0L)
}
options <- parse_mba_options(args, default_options)

if (!file.exists(options$model)) {
  stop(sprintf("Modello Apriori non trovato: %s", options$model), call. = FALSE)
}
top_n_value <- suppressWarnings(as.numeric(options$`top-n`))
if (is.na(top_n_value) || !is.finite(top_n_value) ||
    top_n_value < 0 || top_n_value != floor(top_n_value) ||
    top_n_value > .Machine$integer.max) {
  stop("--top-n deve essere zero o un intero positivo.", call. = FALSE)
}
top_n <- as.integer(top_n_value)
model <- readRDS(options$model)
input_data <- read_mba_input(options$input)
recommendations <- recommend_for_input(
  input_data,
  model,
  top_n = if (top_n == 0L) Inf else top_n
)

output_dir <- dirname(options$output)
if (!dir.exists(output_dir) &&
    !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
  stop(sprintf("Impossibile creare la cartella di output: %s", output_dir), call. = FALSE)
}
utils::write.csv(recommendations, options$output, row.names = FALSE)
cat(sprintf(
  "Generate %d raccomandazioni per %d clienti in %s\n",
  nrow(recommendations),
  length(unique(recommendations$customerIdCode)),
  options$output
))
