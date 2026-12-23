# Test dei basket, della generazione delle regole e della rimozione dei prodotti gia' acquistati.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
test_path <- normalizePath(sub("^--file=", "", script_arg), winslash = "/", mustWork = TRUE)
project_dir <- dirname(dirname(test_path))
source(file.path(project_dir, "R", "market_basket.R"))
require_arules()

expect_error <- function(expression) {
  failed <- tryCatch({
    force(expression)
    FALSE
  }, error = function(error) TRUE)
  stopifnot(failed)
}

customers <- sprintf("C%03d", seq_len(100L))
test_data <- data.frame(
  CustomerIdCode = c(
    rep(customers[1:40], each = 2L),
    customers[41:50],
    rep(customers[51:100], each = 1L)
  ),
  Transaction = c(
    rep(c("item_a", "item_b"), times = 40L),
    rep(c("item_a", "item_c"), times = 5L),
    rep("item_c", times = 50L)
  ),
  stringsAsFactors = FALSE
)

built <- build_customer_baskets(test_data)
stopifnot(
  length(built$customer_ids) == 100L,
  length(built$baskets[[1L]]) == 2L
)

training <- train_apriori_model(
  test_data,
  min_support = 0.05,
  min_confidence = 0.5,
  maxlen = 2L
)
stopifnot(methods::is(training$model$rules, "rules"))
expect_error(mine_apriori_rules(built$transactions, maxlen = 2.5))
expect_error(parse_mba_options(
  c("--top-n", "1", "--top-n", "2"),
  list(`top-n` = "0")
))

predict_data <- data.frame(
  CustomerIdCode = c("new_customer", "existing_customer", "existing_customer"),
  Transaction = c("item_a", "item_a", "item_b"),
  stringsAsFactors = FALSE
)
predictions <- recommend_for_input(predict_data, training$model)
stopifnot(
  any(predictions$customerIdCode == "new_customer" & predictions$RHS == "item_b"),
  !any(predictions$customerIdCode == "existing_customer" & predictions$RHS == "item_b"),
  all(predictions$ConfidenceLevel %in% c("VeryLow", "Low", "Medium", "High", "Very High"))
)
expect_error(recommend_for_input(predict_data, training$model, top_n = 1.5))

cat("Test Market Basket Analysis completati.\n")
