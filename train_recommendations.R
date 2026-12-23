# Addestra Apriori, esporta le regole e salva il modello RDS per la fase di predict.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_arg) != 1L) {
  stop("Impossibile determinare il percorso dello script.", call. = FALSE)
}
script_path <- normalizePath(sub("^--file=", "", script_arg), winslash = "/", mustWork = TRUE)
project_dir <- dirname(script_path)
source(file.path(project_dir, "R", "market_basket.R"))

default_options <- list(
  input = file.path(project_dir, "input", "customer_items.csv"),
  `output-dir` = file.path(project_dir, "output"),
  `min-support` = "0.001",
  `min-confidence` = "0.2",
  maxlen = "4",
  `exclude-items` = ""
)
args <- commandArgs(trailingOnly = TRUE)
if (identical(args, "--help")) {
  cat(
    "Uso: Rscript Recommendations/train_recommendations.R [--input FILE]",
    "[--output-dir DIR] [--min-support N] [--min-confidence N]",
    "[--maxlen N] [--exclude-items FILE]\n"
  )
  quit(status = 0L)
}
options <- parse_mba_options(args, default_options)

min_support <- suppressWarnings(as.numeric(options$`min-support`))
min_confidence <- suppressWarnings(as.numeric(options$`min-confidence`))
maxlen_value <- suppressWarnings(as.numeric(options$maxlen))
if (is.na(min_support) || is.na(min_confidence) || is.na(maxlen_value) ||
    !is.finite(maxlen_value) || maxlen_value != floor(maxlen_value) ||
    maxlen_value > .Machine$integer.max) {
  stop("min-support, min-confidence e maxlen devono essere numerici.", call. = FALSE)
}
maxlen <- as.integer(maxlen_value)

input_data <- read_mba_input(options$input)
excluded_items <- read_excluded_items(options$`exclude-items`)
training <- train_apriori_model(
  input_data,
  min_support = min_support,
  min_confidence = min_confidence,
  maxlen = maxlen,
  excluded_items = excluded_items
)

output_dir <- options[["output-dir"]]
if (!dir.exists(output_dir) &&
    !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
  stop(sprintf("Impossibile creare la cartella di output: %s", output_dir), call. = FALSE)
}
model_path <- file.path(output_dir, "apriori_model.rds")
rules_path <- file.path(output_dir, "association_rules.csv")
saveRDS(training$model, model_path)
utils::write.csv(
  rules_to_data_frame(training$model$rules),
  rules_path,
  row.names = FALSE
)
cat(sprintf(
  "Modello Apriori addestrato su %d clienti; %d regole salvate in %s\n",
  training$model$training_customer_count,
  length(training$model$rules),
  output_dir
))
