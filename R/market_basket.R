# Funzioni per costruire i basket cliente, addestrare Apriori e generare consigli.

require_arules <- function() {
  if (!requireNamespace("arules", quietly = TRUE)) {
    stop(
      "Manca il pacchetto 'arules'. Installarlo con install.packages('arules').",
      call. = FALSE
    )
  }
}

validate_mba_data <- function(data) {
  if (!is.data.frame(data)) {
    stop("L'input MBA deve essere un data frame.", call. = FALSE)
  }
  required <- c("CustomerIdCode", "Transaction")
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      sprintf("Colonne MBA mancanti: %s.", paste(missing_columns, collapse = ", ")),
      call. = FALSE
    )
  }
  if (nrow(data) == 0L) {
    stop("Il file MBA non contiene righe di dati.", call. = FALSE)
  }

  result <- data.frame(
    CustomerIdCode = trimws(as.character(data$CustomerIdCode)),
    Transaction = trimws(as.character(data$Transaction)),
    stringsAsFactors = FALSE
  )
  invalid <- is.na(result$CustomerIdCode) | !nzchar(result$CustomerIdCode) |
    is.na(result$Transaction) | !nzchar(result$Transaction)
  if (any(invalid)) {
    stop("CustomerIdCode e Transaction non possono essere vuoti.", call. = FALSE)
  }
  unique(result)
}

read_mba_input <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("File di input MBA non trovato: %s", path), call. = FALSE)
  }
  data <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = c("", "NA")
  )
  validate_mba_data(data)
}

read_excluded_items <- function(path = "") {
  if (!nzchar(path)) {
    return(character())
  }
  if (!file.exists(path)) {
    stop(sprintf("File degli articoli da escludere non trovato: %s", path), call. = FALSE)
  }
  excluded <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = c("", "NA")
  )
  if (ncol(excluded) < 1L) {
    stop("Il file di esclusione deve contenere almeno una colonna.", call. = FALSE)
  }
  values <- trimws(as.character(excluded[[1L]]))
  unique(values[!is.na(values) & nzchar(values)])
}

build_customer_baskets <- function(data) {
  require_arules()
  data <- validate_mba_data(data)
  customer_ids <- unique(data$CustomerIdCode)
  baskets <- split(
    data$Transaction,
    factor(data$CustomerIdCode, levels = customer_ids),
    drop = TRUE
  )
  names(baskets) <- customer_ids
  baskets <- lapply(baskets, unique)
  transactions <- methods::as(baskets, "transactions")

  list(
    baskets = baskets,
    customer_ids = customer_ids,
    transactions = transactions
  )
}

mine_apriori_rules <- function(
  transactions,
  min_support = 0.001,
  min_confidence = 0.2,
  maxlen = 4L,
  excluded_items = character()
) {
  require_arules()
  if (!is.numeric(min_support) || length(min_support) != 1L || is.na(min_support) ||
      !is.finite(min_support) ||
      min_support <= 0 || min_support > 1) {
    stop("min_support deve essere compreso tra 0 escluso e 1.", call. = FALSE)
  }
  if (!is.numeric(min_confidence) || length(min_confidence) != 1L ||
      is.na(min_confidence) || !is.finite(min_confidence) ||
      min_confidence < 0 || min_confidence > 1) {
    stop("min_confidence deve essere compreso tra 0 e 1.", call. = FALSE)
  }
  if (!is.numeric(maxlen) || length(maxlen) != 1L || !is.finite(maxlen) ||
      maxlen < 2L || maxlen != floor(maxlen) || maxlen > .Machine$integer.max) {
    stop("maxlen deve essere un intero pari o superiore a 2.", call. = FALSE)
  }

  rules <- arules::apriori(
    transactions,
    parameter = list(
      target = "rules",
      support = min_support,
      confidence = min_confidence,
      minlen = 2L,
      maxlen = as.integer(maxlen),
      smax = 1
    ),
    control = list(verbose = FALSE)
  )
  if (length(rules) == 0L) {
    return(rules)
  }

  # Rimuove regole ridondanti e quelle non significative come nella pipeline storica.
  rules <- rules[!arules::is.redundant(rules)]
  if (length(rules) > 0L) {
    significant <- arules::is.significant(rules, transactions)
    rules <- rules[!is.na(significant) & significant]
  }
  if (length(rules) > 0L && length(excluded_items) > 0L) {
    rhs_items <- methods::as(arules::rhs(rules), "list")
    keep <- vapply(
      rhs_items,
      function(items) !any(items %in% excluded_items),
      logical(1)
    )
    rules <- rules[keep]
  }
  rules
}

train_apriori_model <- function(
  data,
  min_support = 0.001,
  min_confidence = 0.2,
  maxlen = 4L,
  excluded_items = character()
) {
  built <- build_customer_baskets(data)
  rules <- mine_apriori_rules(
    built$transactions,
    min_support = min_support,
    min_confidence = min_confidence,
    maxlen = maxlen,
    excluded_items = excluded_items
  )
  model <- list(
    model_version = 1L,
    algorithm = "Apriori",
    rules = rules,
    excluded_rhs = unique(excluded_items),
    parameters = list(
      min_support = min_support,
      min_confidence = min_confidence,
      maxlen = as.integer(maxlen),
      minlen = 2L
    ),
    training_customer_count = length(built$customer_ids),
    created_at = Sys.time()
  )

  list(
    model = model,
    transactions = built$transactions,
    baskets = built$baskets,
    customer_ids = built$customer_ids
  )
}

confidence_level <- function(confidence) {
  as.character(cut(
    confidence,
    breaks = c(-Inf, 0.35, 0.5, 0.7, 0.9, Inf),
    labels = c("VeryLow", "Low", "Medium", "High", "Very High"),
    right = TRUE
  ))
}

empty_recommendations <- function() {
  data.frame(
    customerIdCode = character(),
    RHS = character(),
    Confidence = numeric(),
    ConfidenceLevel = character(),
    stringsAsFactors = FALSE
  )
}

recommend_for_baskets <- function(
  transactions,
  baskets,
  customer_ids,
  model,
  top_n = Inf
) {
  require_arules()
  if (!is.list(model) || !identical(model$algorithm, "Apriori") ||
      is.null(model$rules) || !methods::is(model$rules, "rules")) {
    stop("Il file non contiene un modello Apriori valido.", call. = FALSE)
  }
  if (!is.numeric(top_n) || length(top_n) != 1L || is.na(top_n) ||
      top_n <= 0 || (is.finite(top_n) &&
      (top_n != floor(top_n) || top_n > .Machine$integer.max))) {
    stop("top_n deve essere un numero positivo.", call. = FALSE)
  }
  if (length(transactions) != length(customer_ids) ||
      length(baskets) != length(customer_ids)) {
    stop("Il numero di basket, transazioni e clienti deve coincidere.", call. = FALSE)
  }
  rules <- model$rules
  if (length(rules) == 0L) {
    return(empty_recommendations())
  }

  left_items <- arules::lhs(rules)
  right_items <- methods::as(arules::rhs(rules), "list")
  rule_quality <- arules::quality(rules)
  support <- if ("support" %in% names(rule_quality)) {
    rule_quality$support
  } else {
    rep(NA_real_, length(rules))
  }
  lift <- if ("lift" %in% names(rule_quality)) {
    rule_quality$lift
  } else {
    rep(NA_real_, length(rules))
  }

  recommendations <- vector("list", length(customer_ids))
  for (customer_index in seq_along(customer_ids)) {
    matched <- as.logical(arules::is.subset(
      left_items,
      transactions[customer_index],
      sparse = FALSE
    ))
    matching_rules <- which(matched)
    if (length(matching_rules) == 0L) {
      next
    }

    owned_items <- baskets[[customer_index]]
    candidates <- lapply(matching_rules, function(rule_index) {
      new_items <- setdiff(right_items[[rule_index]], owned_items)
      if (length(new_items) == 0L) {
        return(NULL)
      }
      data.frame(
        RHS = new_items,
        Confidence = rep(rule_quality$confidence[[rule_index]], length(new_items)),
        Support = rep(support[[rule_index]], length(new_items)),
        Lift = rep(lift[[rule_index]], length(new_items)),
        stringsAsFactors = FALSE
      )
    })
    candidates <- Filter(Negate(is.null), candidates)
    if (length(candidates) == 0L) {
      next
    }

    candidates <- do.call(rbind, candidates)
    candidates <- candidates[
      order(
        candidates$RHS,
        -candidates$Confidence,
        -candidates$Lift,
        -candidates$Support,
        na.last = TRUE
      ),
      ,
      drop = FALSE
    ]
    candidates <- candidates[!duplicated(candidates$RHS), , drop = FALSE]
    candidates <- candidates[
      order(
        -candidates$Confidence,
        -candidates$Lift,
        -candidates$Support,
        candidates$RHS,
        na.last = TRUE
      ),
      ,
      drop = FALSE
    ]
    if (is.finite(top_n)) {
      candidates <- head(candidates, as.integer(top_n))
    }
    recommendations[[customer_index]] <- data.frame(
      customerIdCode = rep(customer_ids[[customer_index]], nrow(candidates)),
      RHS = candidates$RHS,
      Confidence = candidates$Confidence,
      ConfidenceLevel = confidence_level(candidates$Confidence),
      stringsAsFactors = FALSE
    )
  }

  recommendations <- Filter(Negate(is.null), recommendations)
  if (length(recommendations) == 0L) {
    return(empty_recommendations())
  }
  result <- do.call(rbind, recommendations)
  rownames(result) <- NULL
  result
}

recommend_for_input <- function(data, model, top_n = Inf) {
  built <- build_customer_baskets(data)
  recommend_for_baskets(
    built$transactions,
    built$baskets,
    built$customer_ids,
    model,
    top_n = top_n
  )
}

rules_to_data_frame <- function(rules) {
  if (length(rules) == 0L) {
    return(data.frame(
      RuleID = integer(),
      rules = character(),
      support = numeric(),
      confidence = numeric(),
      coverage = numeric(),
      lift = numeric()
    ))
  }
  result <- methods::as(rules, "data.frame")
  result$RuleID <- seq_len(nrow(result))
  result[, c("RuleID", setdiff(names(result), "RuleID")), drop = FALSE]
}

parse_mba_options <- function(args, defaults) {
  if (length(args) %% 2L != 0L) {
    stop("Ogni opzione deve avere un valore; usare --help per la sintassi.", call. = FALSE)
  }
  options <- defaults
  seen_options <- character()
  if (length(args) == 0L) {
    return(options)
  }
  for (index in seq(1L, length(args), by = 2L)) {
    argument <- args[[index]]
    key <- sub("^--", "", argument)
    if (!startsWith(argument, "--") || !key %in% names(defaults)) {
      stop(sprintf("Opzione non riconosciuta: %s", argument), call. = FALSE)
    }
    if (key %in% seen_options) {
      stop(sprintf("Opzione specificata piu' volte: --%s", key), call. = FALSE)
    }
    seen_options <- c(seen_options, key)
    options[[key]] <- args[[index + 1L]]
  }
  options
}
