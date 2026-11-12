# Table 4 is generated from fitted models, not manually typed significance flags.
# Defaults use each model's covariance: normal inference for ordered logit,
# residual t inference for lm, and the stored inference convention for fixest.

table_4_markers <- function(p, convention = c("stars", "tilde"), alpha = 0.05) {
  convention <- match.arg(convention)
  if (any(!is.na(p) & (!is.finite(p) | p < 0 | p > 1))) {
    stop("p-values must be between zero and one.")
  }
  if (convention == "tilde") {
    return(ifelse(is.na(p), "?", ifelse(p >= alpha, "~", "")))
  }
  dplyr::case_when(
    is.na(p) ~ "?",
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ ""
  )
}

table_4_inference <- function(model, covariance = NULL, df = NULL) {
  if (!is.null(covariance) && is.null(df)) {
    stop("Supply df with a custom covariance matrix (Inf for normal inference).")
  }
  if (is.null(df)) {
    df <- if (inherits(model, "fixest")) {
      fixest::degrees_freedom(model, type = "t")
    } else if (inherits(model, "lm") && !inherits(model, "glm")) {
      stats::df.residual(model)
    } else {
      Inf
    }
  }
  if (length(df) != 1 || is.na(df) || df <= 0) {
    stop("df must be a positive scalar or Inf.")
  }
  list(
    covariance = if (is.null(covariance)) stats::vcov(model) else covariance,
    df = df
  )
}

extract_table_4_coefficients <- function(model, covariance = NULL, df = NULL) {
  inference <- table_4_inference(model, covariance, df)
  estimates <- if (inherits(model, "clmm")) model$beta else stats::coef(model)
  estimates <- estimates[names(estimates) != "(Intercept)"]
  v <- inference$covariance
  if (is.null(rownames(v)) || is.null(colnames(v)) ||
      any(!names(estimates)[!is.na(estimates)] %in% rownames(v)) ||
      any(!names(estimates)[!is.na(estimates)] %in% colnames(v))) {
    stop("Covariance matrix must have names for every estimable coefficient.")
  }
  se <- rep(NA_real_, length(estimates))
  estimable <- !is.na(estimates)
  se[estimable] <- sqrt(diag(v[names(estimates)[estimable], names(estimates)[estimable], drop = FALSE]))
  # Near-zero SEs on extreme ordered-logit coefficients are numerical failures.
  unstable <- !is.finite(estimates) | !is.finite(se) | se <= 0
  if (inherits(model, c("polr", "clm", "clmm"))) {
    unstable <- unstable | (abs(estimates) > 8 & se < 1e-6)
  }
  statistic <- estimates/se
  p <- if (is.finite(inference$df)) {
    2 * stats::pt(-abs(statistic), df = inference$df)
  } else {
    2 * stats::pnorm(-abs(statistic))
  }
  critical <- if (is.finite(inference$df)) {
    stats::qt(0.975, df = inference$df)
  } else {
    stats::qnorm(0.975)
  }
  tibble::tibble(
    term = names(estimates), estimate = unname(estimates), std_error = unname(se),
    statistic = unname(statistic), df = inference$df,
    p_value = unname(ifelse(unstable, NA_real_, p)),
    conf_low = unname(ifelse(unstable, NA_real_, estimates - critical * se)),
    conf_high = unname(ifelse(unstable, NA_real_, estimates + critical * se)),
    status = unname(ifelse(unstable, "Not estimable / unstable", "OK"))
  )
}

table_4_term_variables <- function(model, main_only = TRUE) {
  labels <- attr(stats::terms(model), "term.labels")
  if (main_only) labels <- labels[!grepl(":|\\|", labels)]
  lapply(labels, function(x) all.vars(stats::as.formula(paste("~", x))))
}

table_4_control_terms <- function(model, variable, coefficients) {
  labels <- attr(stats::terms(model), "term.labels")
  blocks <- which(!grepl(":|\\|", labels) & vapply(
    labels, function(x) variable %in% all.vars(stats::as.formula(paste("~", x))), logical(1)
  ))
  design <- tryCatch(stats::model.matrix(model), error = function(e) NULL)
  if (inherits(model, "fixest") && is.null(attr(design, "assign"))) {
    design <- tryCatch(stats::model.matrix(
      stats::delete.response(stats::terms(model)),
      data = fixest::fixest_data(model, sample = "estimation")
    ), error = function(e) NULL)
  }
  if (!is.null(attr(design, "assign"))) {
    return(colnames(design)[attr(design, "assign") %in% blocks])
  }
  # If a persisted fit has no accessible design data, use the longest matching
  # formula label. Do not accidentally include sex_extra in the sex block.
  main_labels <- labels[!grepl(":|\\|", labels)]
  owners <- vapply(coefficients$term, function(term) {
    if (grepl(":", term)) return("")
    matches <- main_labels[startsWith(term, main_labels)]
    if (!length(matches)) return("")
    matches[which.max(nchar(matches))]
  }, character(1))
  coefficients$term[owners %in% labels[blocks]]
}

table_4_control <- function(model, variable, coefficients, covariance = NULL, df = NULL) {
  included <- any(vapply(table_4_term_variables(model), function(x) variable %in% x, logical(1)))
  if (!included) {
    return(tibble::tibble(variable = variable, included = FALSE, n_terms = 0L,
                          p_value = NA_real_, status = "Not included"))
  }
  selected <- match(table_4_control_terms(model, variable, coefficients), coefficients$term)
  # Design columns dropped as collinear (e.g. an empty level in a subsample) have no coefficient
  selected <- selected[!is.na(selected)]
  if (!length(selected) || any(coefficients$status[selected] != "OK")) {
    return(tibble::tibble(variable = variable, included = TRUE, n_terms = length(selected),
                          p_value = NA_real_, status = "Not estimable / unstable"))
  }
  inference <- table_4_inference(model, covariance, df)
  b <- coefficients$estimate[selected]
  names <- coefficients$term[selected]
  v <- inference$covariance[names, names, drop = FALSE]
  solved <- tryCatch({
    chol(v) # A non-positive-definite block cannot support this Wald test.
    solve(v, b)
  }, error = function(e) NULL)
  if (is.null(solved)) {
    return(tibble::tibble(variable = variable, included = TRUE, n_terms = length(selected),
                          p_value = NA_real_, status = "Singular covariance"))
  }
  wald <- as.numeric(crossprod(b, solved))
  k <- length(b)
  p <- if (is.finite(inference$df)) {
    stats::pf(wald/k, df1 = k, df2 = inference$df, lower.tail = FALSE)
  } else {
    stats::pchisq(wald, df = k, lower.tail = FALSE)
  }
  tibble::tibble(variable = variable, included = TRUE, n_terms = k,
                 p_value = p, status = "OK")
}

table_4_region_effects <- function(model) {
  labels <- attr(stats::terms(model), "term.labels")
  fixed <- "region" %in% model$fixef_vars || any(vapply(
    labels[!grepl(":|\\|", labels)],
    function(x) "region" %in% all.vars(stats::as.formula(paste("~", x))), logical(1)
  ))
  random <- inherits(model, "clmm") && "region" %in% names(model$gfList)
  c(fixed = fixed, random = random)
}

# Rows for the revised models: Bessudnov et al. score and groups, with Buryat,
# Tuvan and Yakut names merged. Regional variables are absorbed by region fixed effects.
table_4_coefficient_map <- function() {
  list(
    "NESE score" = "nese_bessudnov",
    "NESE score x Age, 30-39" = "age_group230-39:nese_bessudnov",
    "NESE score x Age, 40+" = "age_group240+:nese_bessudnov",
    "NESE score x Age missing" = "age_group2Missing:nese_bessudnov",
    "Large city" = "millionaires",
    "Tatar or Bashkir" = "ethnic_groupBashTat",
    "Chechen, Ingush, Dagestani" = "ethnic_groupCheDagIng",
    "Kabardin, Adyghe, Karachay, Balkar, Ossetian" = "ethnic_groupKabAdKarBalOs",
    "Armenian" = "ethnic_groupArmenian",
    "Georgian" = "ethnic_groupGeorgian",
    "Azerbaijani" = "ethnic_groupAzerbaijani",
    "Kazakh, Kyrgyz" = "ethnic_groupKazKyr",
    "Tajik, Uzbek" = "ethnic_groupTajUzb",
    "Indigenous Siberian (Buryat, Tuvan, Yakut)" = "ethnic_groupSiberian",
    "Kalmyk" = "ethnic_groupKalmyk",
    "Moldovan" = "ethnic_groupMoldovan"
    # Jewish-classified names stay in the models but are not reported: the classifier
    # does not separate them reliably from German surnames (reviewer comment 8)
  )
}

# Rows for the same models with regional variables instead of region fixed effects
table_4_regional_coefficient_map <- function() {
  c(
    table_4_coefficient_map(),
    list(
      "Region's socio-economic status (income quintile)" = "quintile",
      "Region's ethnonational status (national republic)" = "national_republics"
    )
  )
}

# Rows of the submitted Table 4, for the saved ordered logit Models 1-9
legacy_table_4_coefficient_map <- function() {
  list(
    "NESE (Memorial)" = "ethn_non_e_slavs",
    "NESE (B et al)" = "nese_bessudnov",
    "Region's socio-economic status" = "quintile",
    "Large city" = "millionaires",
    "National republic" = "national_republics",
    "NESE x Age, 30-39" = c("age_group230-39:ethn_non_e_slavs", "age_group230-39:nese_bessudnov"),
    "NESE x Age, 40+" = c("age_group240+:ethn_non_e_slavs", "age_group240+:nese_bessudnov"),
    "Tatar or Bashkir" = "agr_ethnosBashTat",
    "Jewish names (legacy audit)" = "agr_ethnosJewish",
    "Chechen, Ingush, Dagestani" = "agr_ethnosCheDagIng",
    "Tajik, Uzbek" = "agr_ethnosTajUzb",
    "Buryat" = "agr_ethnosBuryat",
    "Tuvan" = "agr_ethnosTuvan",
    "Yakut names (legacy audit)" = "agr_ethnosYakut",
    "Kabardin, Adyghe, Karachay, Balkar, Ossetian" = "agr_ethnosKabAdKarBalOs",
    "Armenian" = "agr_ethnosArmenian",
    "Georgian" = "agr_ethnosGeorgian",
    "Azerbaijani" = "agr_ethnosAzerbaijani",
    "Kazakh, Kyrgyz" = "agr_ethnosKazKyr",
    "Kalmyk" = "agr_ethnosKalmyk",
    "Moldovan" = "agr_ethnosMoldovan"
  )
}

table_4_canonical_term <- function(x) {
  vapply(strsplit(x, ":", fixed = TRUE), function(parts) paste(sort(parts), collapse = ":"), character(1))
}

# fit: "AIC" for ordered logits, "R2" for linear probability models (fixest).
# scale: multiplies estimates and SEs, e.g. 100 for percentage points.
generate_table_4 <- function(models, coefficient_map = table_4_coefficient_map(),
                             control_map = c("Force type controls" = "force_type",
                                             "Age controls" = "age_group2"),
                             convention = c("stars", "tilde"), digits = 3,
                             covariances = NULL, dfs = NULL,
                             fit = c("AIC", "R2"), scale = 1) {
  convention <- match.arg(convention)
  fit <- match.arg(fit)
  if (is.null(names(models)) || any(names(models) == "") || anyDuplicated(names(models))) {
    stop("Supply a uniquely named model list.")
  }
  for (x in list(covariances, dfs)) {
    if (!is.null(x) && (is.null(names(x)) || !setequal(names(x), names(models)))) {
      stop("Covariances and dfs, when supplied, must be named for every model.")
    }
  }
  row_labels <- c(names(coefficient_map), names(control_map), "Region fixed effects",
                  "Region random intercept", if (fit == "R2") "R²" else "AIC", "N")
  if (anyDuplicated(row_labels)) stop("Table row labels must be unique.")
  table <- tibble::tibble(Variable = row_labels)
  coefficient_results <- list()
  control_results <- list()
  for (name in names(models)) {
    model <- models[[name]]
    covariance <- if (is.null(covariances)) NULL else covariances[[name]]
    df <- if (is.null(dfs)) NULL else dfs[[name]]
    coefficients <- extract_table_4_coefficients(model, covariance, df)
    coefficient_results[[name]] <- dplyr::mutate(coefficients, model = name, .before = 1)
    cells <- vapply(coefficient_map, function(candidates) {
      index <- which(table_4_canonical_term(coefficients$term) %in% table_4_canonical_term(candidates))
      if (!length(index)) return("")
      if (length(index) > 1) stop("More than one coefficient matches a row; split its coefficient map.")
      coefficient <- coefficients[index, ]
      if (coefficient$status != "OK") return("Not estimable / unstable")
      paste0(formatC(scale * coefficient$estimate, format = "f", digits = digits),
             table_4_markers(coefficient$p_value, convention), " (",
             formatC(scale * coefficient$std_error, format = "f", digits = digits), ")")
    }, character(1))
    controls <- lapply(unname(control_map), function(variable) {
      table_4_control(model, variable, coefficients, covariance, df)
    }) |> dplyr::bind_rows()
    control_results[[name]] <- dplyr::mutate(controls, model = name, .before = 1)
    control_cells <- vapply(seq_len(nrow(controls)), function(i) {
      if (!controls$included[i]) return("N")
      if (controls$status[i] != "OK") return("Y (not estimable)")
      paste0("Y", table_4_markers(controls$p_value[i], convention))
    }, character(1))
    effects <- table_4_region_effects(model)
    table[[name]] <- c(cells, control_cells,
                       ifelse(effects[c("fixed", "random")], "Y", "N"),
                       if (fit == "R2") formatC(fixest::r2(model, "r2"), format = "f", digits = 3)
                       else formatC(stats::AIC(model), format = "f", digits = 1),
                       as.character(stats::nobs(model)))
  }
  list(
    table = table,
    coefficients = dplyr::bind_rows(coefficient_results),
    controls = dplyr::bind_rows(control_results),
    note = paste(
      "Coefficients with standard errors in parentheses. Control markers use a joint",
      "Wald test of the main-effect block; interactions are reported separately.",
      if (convention == "stars") "* p < .05; ** p < .01; *** p < .001." else "~ p >= .05.",
      "Empty coefficient cells mean the term is not estimated in that model.",
      "Not estimable / unstable suppresses invalid significance claims.",
      "Covariance and df come from the fitted model unless explicitly supplied.",
      "Pseudo-R-squared is omitted: no common null or cross-sample fit comparison is assumed."
    )
  )
}
