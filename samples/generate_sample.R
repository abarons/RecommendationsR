# Genera basket sintetici con associazioni riproducibili tra articoli generici.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_arg) != 1L) {
  stop("Impossibile determinare il percorso dello script.", call. = FALSE)
}
samples_dir <- dirname(normalizePath(
  sub("^--file=", "", script_arg),
  winslash = "/",
  mustWork = TRUE
))

set.seed(20261223)
customer_count <- 240L
baskets <- lapply(seq_len(customer_count), function(index) {
  if (index <= 80L) {
    items <- c("item_alpha", "item_beta")
  } else if (index <= 120L) {
    items <- c("item_alpha", "item_gamma")
  } else if (index <= 180L) {
    items <- c("item_delta", "item_epsilon")
  } else if (index <= 205L) {
    items <- c("item_delta", "item_zeta")
  } else {
    items <- sample(
      c("item_alpha", "item_beta", "item_delta", "item_eta", "item_theta"),
      size = 2L,
      replace = FALSE
    )
  }
  if (index %% 7L == 0L) {
    items <- c(items, "item_addon")
  }
  unique(items)
})

data <- do.call(rbind, lapply(seq_along(baskets), function(index) {
  data.frame(
    CustomerIdCode = sprintf("SAMPLE_%04d", index),
    Transaction = baskets[[index]],
    stringsAsFactors = FALSE
  )
}))

utils::write.csv(
  data,
  file.path(samples_dir, "customer_items_sample.csv"),
  row.names = FALSE
)
cat(sprintf(
  "Creato il CSV sintetico con %d righe e %d clienti.\n",
  nrow(data),
  length(unique(data$CustomerIdCode))
))
