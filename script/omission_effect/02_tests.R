## Purpose: the tests of Hypotheses 1 to 4 of the omission-effect paper (logit weights, ratios of
##   weights, delta-method standard errors clustered by respondent) for six variants.
## Input:   output/omission_effect/prepared.rds  (from 01_prepare_data.R)
## Output:  output/omission_effect/tests.csv
##          columns: variant, test, quantity, estimate, se, lo, hi, p, n_tasks, n_persons, predicted
## Run:     Rscript --vanilla script/omission_effect/02_tests.R   (from the project root)
## Packages: base R only.
##
## Variants (each changes one thing relative to "main"):
##   main        gap from first-wave correlations (SNP and Plaid from second-wave leave-one-out),
##               contests with different positions, pooled gap quartiles, no controls
##   loo         gap from leave-one-out correlations within the second wave
##   wave1_zero  first-wave correlations with SNP and Plaid set to 0
##   controls    adds screen side, a Germany dummy and climate-item dummies to every logit
##   all         adds the contests with identical positions to the models not restricted to a
##               gap group or a clue direction
##   within      gap quartiles computed within each kind of contest
## Standard errors are respondent-clustered; every p-value is two-sided from the normal
## distribution; no correction for multiple tests.

input_file <- "output/omission_effect/prepared.rds"
output_file <- "output/omission_effect/tests.csv"
prepared <- readRDS(input_file)
kinds <- c("no labels", "same party")
policy <- "policy_difference"; valence <- "valence_difference"; gap_term <- "gap"
basic_terms <- c(policy, valence, gap_term)
ratio_scale <- 10   # policy per ten rating points: 10 * policy weight / valence weight

variants <- list(
  list(name = "main", gap = "gap", group = "gap_group", controls = FALSE, all = FALSE),
  list(name = "loo", gap = "gap_loo", group = "gap_group_loo", controls = FALSE, all = FALSE),
  list(name = "wave1_zero", gap = "gap_wave1_zero", group = "gap_group_wave1_zero",
       controls = FALSE, all = FALSE),
  list(name = "controls", gap = "gap", group = "gap_group", controls = TRUE, all = FALSE),
  list(name = "all", gap = "gap", group = "gap_group", controls = FALSE, all = TRUE),
  list(name = "within", gap = "gap", group = "gap_group_within", controls = FALSE, all = FALSE))

## ---- Model and standard errors (Modeling) ------------------------------------------------
warnings_seen <- character(0)

## Fit a logit of the choice on `terms`; return the coefficients and the respondent-level
## influence functions (scaled by sqrt(G / (G - 1)) for G clusters), so that
## crossprod(influence) is the clustered covariance matrix and covariances across models
## that share respondents are available.
fit_logit <- function(data, rows, terms) {
  used <- data[rows, , drop = FALSE]
  design <- cbind("(Intercept)" = 1, as.matrix(used[, terms, drop = FALSE]))
  fit <- withCallingHandlers(
    glm.fit(design, used$chose_candidate_1, family = binomial()),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, paste("glm:", conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
  estimable <- !is.na(fit$coefficients)
  mu <- fit$fitted.values
  information <- crossprod(design[, estimable, drop = FALSE] * sqrt(mu * (1 - mu)))
  scores <- rowsum((used$chose_candidate_1 - mu) * design[, estimable, drop = FALSE],
                   used$person_index)
  clusters <- nrow(scores)
  influence <- scores %*% solve(information) * sqrt(clusters / (clusters - 1))
  colnames(influence) <- colnames(design)[estimable]
  list(coefficients = fit$coefficients, influence = influence, n_tasks = nrow(used),
       persons = as.integer(rownames(scores)), converged = fit$converged)
}

## Delta method: central-difference gradient of a function of the stacked coefficients.
numeric_gradient <- function(f, theta) {
  gradient <- setNames(numeric(length(theta)), names(theta))
  for (name in names(theta)[!is.na(theta)]) {
    step <- 1e-6 * max(1, abs(theta[name]))
    up <- theta; down <- theta
    up[name] <- up[name] + step; down[name] <- down[name] - step
    f_up <- f(up); f_down <- f(down)
    gradient[name] <- if (is.na(f_up) || is.na(f_down)) 0 else (f_up - f_down) / (2 * step)
  }
  gradient
}

## Two-sided p-value from the normal distribution.
two_sided_p <- function(estimate, se) 2 * pnorm(-abs(estimate / se))

## ---- Variant run -------------------------------------------------------------------------
## Build the contest data of one variant, fit every model, and return the rows of the tests.
run_variant <- function(variant) {
  cat(sprintf("variant %s\n", variant$name))
  warnings_seen <<- character(0)
  data <- prepared$contests
  data$person_index <- match(data$person_id, prepared$persons$person_id)
  n_persons <- nrow(prepared$persons)
  data$gap <- data[[variant$gap]]
  data$group <- data[[variant$group]]
  data$lean <- prepared$persons$lean[data$person_index]
  data$germany <- as.numeric(data$country == "DE")
  data$candidate_1_left <- as.numeric(data$candidate_1_left)
  climate_items <- setdiff(levels(data$climate_item), "control")
  for (item in climate_items) {
    data[[paste0("climate_", item)]] <- as.numeric(data$climate_item == item)
  }
  control_terms <- if (variant$controls) {
    c("candidate_1_left", "germany", paste0("climate_", climate_items))
  } else character(0)

  ## Contests of one kind used by the main models (identical positions added in "all").
  kind_rows <- function(kind) data$kind == kind & (variant$all | !data$identical)
  ## Contests of one kind in a gap group (identical positions never belong to a group).
  in_group <- function(kind, group) data$kind == kind & data$group %in% group
  id <- function(...) paste(c(...), collapse = ", ")

  models <- list()
  fit <- function(model_id, rows, terms) {
    models[[model_id]] <<- tryCatch(
      fit_logit(data, rows, c(terms, control_terms)),
      error = function(e) {
        warnings_seen <<- c(warnings_seen, paste(model_id, "failed:", conditionMessage(e)))
        NULL
      })
  }

  ## Main models (T1, R4.2, cells): policy, valence, gap, separately by kind of contest.
  for (kind in kinds) fit(id("main", kind), kind_rows(kind), basic_terms)

  ## R1.1: policy and valence by the direction of the clue (policy difference times gap).
  data$clue <- data$policy_difference * data$gap
  for (kind in kinds) {
    fit(id("clue for", kind), data$kind == kind & data$clue > 0, c(policy, valence))
    fit(id("clue against", kind), data$kind == kind & data$clue < 0, c(policy, valence))
  }

  ## T2.2: no labels, split by whether either candidate has negative valence.
  fit(id("valence absent", "no labels"),
      kind_rows("no labels") & data$valence_difference == 0, c(policy, gap_term))
  fit(id("valence present", "no labels"),
      kind_rows("no labels") & data$valence_difference != 0, basic_terms)

  ## T2.3: five groups of the predicted proximity advantage |policy weight * policy difference
  ## + gap weight * gap| from the main no-label model; standard errors condition on the groups.
  if (!is.null(models[[id("main", "no labels")]])) {
    weights <- models[[id("main", "no labels")]]$coefficients
    advantage <- abs(weights[policy] * data$policy_difference + weights[gap_term] * data$gap)
    rows <- which(kind_rows("no labels"))
    breaks <- quantile(advantage[rows], 0:5 / 5, names = FALSE)
    data$advantage_group <- NA_integer_
    data$advantage_group[rows] <- 1 + findInterval(advantage[rows], breaks[2:5], left.open = TRUE)
    for (group in 1:5) {
      fit(id("advantage group", group),
          kind_rows("no labels") & data$advantage_group %in% group, basic_terms)
    }
  }

  ## R2: weight of valence varies with lean, pooled and by valence characteristic.
  data$valence_x_lean <- data$valence_difference * data$lean
  has_lean <- !is.na(data$lean)
  for (kind in kinds) {
    fit(id("lean pooled", kind), kind_rows(kind) & has_lean,
        c(policy, gap_term, valence, "valence_x_lean"))
  }
  characteristics <- list(
    corruption = grepl("^corruption", data$valence_item),
    crime = data$valence_item == "crime",
    unemployment = data$valence_item == "unemployment")
  for (name in names(characteristics)) {
    other <- !characteristics[[name]] & data$valence_item != "control"
    data$characteristic_valence <- data$valence_difference * characteristics[[name]]
    data$other_valence <- data$valence_difference * other
    data$characteristic_valence_x_lean <- data$characteristic_valence * data$lean
    data$other_valence_x_lean <- data$other_valence * data$lean
    for (kind in kinds) {
      fit(id("lean", name, kind), kind_rows(kind) & has_lean,
          c(policy, gap_term, "characteristic_valence", "other_valence",
            "characteristic_valence_x_lean", "other_valence_x_lean"))
    }
  }

  ## T3, R3.1: low-gap and large-gap groups (contests with different positions).
  for (group in c("low", "large")) {
    for (kind in kinds) fit(id(group, "gap", kind), in_group(kind, group), basic_terms)
  }

  ## Unnumbered repeat of T3: valence weight allowed to vary with the distance between the
  ## policy ratings of the two candidates, centred at the mean distance of the two groups.
  both_groups <- in_group("no labels", c("low", "large"))
  mean_distance <- mean(abs(data$policy_difference[both_groups]))
  data$valence_x_policy_distance <- data$valence_difference *
    (abs(data$policy_difference) - mean_distance)
  for (group in c("low", "large")) {
    fit(id("policy distance", group, "gap", "no labels"), in_group("no labels", group),
        c(policy, valence, gap_term, "valence_x_policy_distance"))
  }

  ## R3.2: large gap, valence weight when the gap favors the candidate with negative valence
  ## (valence * gap < 0) and when it favors the opponent (valence * gap > 0).
  data$valence_gap_favors_candidate <- data$valence_difference *
    (data$valence_difference * data$gap < 0)
  data$valence_gap_favors_opponent <- data$valence_difference *
    (data$valence_difference * data$gap > 0)
  fit("favors", in_group("no labels", "large"),
      c(policy, gap_term, "valence_gap_favors_candidate", "valence_gap_favors_opponent"))

  ## ---- Stack coefficients and influence functions ----------------------------------------
  models <- models[!sapply(models, is.null)]
  theta_of <- function(model, term) paste0(model, " | ", term)
  theta <- unlist(lapply(names(models), function(m) {
    coefficients <- models[[m]]$coefficients
    names(coefficients) <- theta_of(m, names(coefficients))
    coefficients
  }))
  influence <- do.call(cbind, lapply(names(models), function(m) {
    model <- models[[m]]
    full <- matrix(0, n_persons, length(model$coefficients),
                   dimnames = list(NULL, theta_of(m, names(model$coefficients))))
    full[as.integer(rownames(model$influence)), theta_of(m, colnames(model$influence))] <-
      model$influence
    full
  }))
  covariance <- crossprod(influence)
  stopifnot(identical(colnames(covariance), names(theta)))
  for (m in names(models)) {
    missing_terms <- names(models[[m]]$coefficients)[is.na(models[[m]]$coefficients)]
    if (length(missing_terms) > 0) {
      warnings_seen <<- c(warnings_seen, sprintf("%s: model '%s' dropped %s", variant$name, m,
                                                 paste(missing_terms, collapse = ", ")))
    }
    if (!isTRUE(models[[m]]$converged)) {
      warnings_seen <<- c(warnings_seen, sprintf("%s: model '%s' did not converge", variant$name, m))
    }
  }

  ## ---- Collect test quantities -------------------------------------------------------------
  rows_out <- list()
  tasks_of <- function(ids) sum(sapply(ids, function(m) models[[m]]$n_tasks))
  persons_of <- function(ids) length(unique(unlist(lapply(ids, function(m) models[[m]]$persons))))
  add_row <- function(test, quantity, estimate, se, p, ids, predicted = "") {
    rows_out[[length(rows_out) + 1]] <<- data.frame(
      variant = variant$name, test = test, quantity = quantity, estimate = unname(estimate),
      se = se, lo = estimate - 1.96 * se, hi = estimate + 1.96 * se, p = p,
      n_tasks = tasks_of(ids), n_persons = persons_of(ids), predicted = predicted,
      stringsAsFactors = FALSE)
  }
  ## Estimate a function of the coefficients with its delta-method standard error.
  emit <- function(test, quantity, f, ids, predicted = "") {
    ids <- intersect(ids, names(models))
    estimate <- tryCatch(suppressWarnings(f(theta)), error = function(e) NA_real_)
    se <- NA_real_
    if (length(estimate) == 1 && !is.na(estimate)) {
      gradient <- numeric_gradient(f, theta)
      se <- sqrt(max(0, drop(t(gradient) %*% covariance %*% gradient)))
    }
    add_row(test, quantity, estimate, se, two_sided_p(estimate, se), ids, predicted)
  }
  ## Report coefficients of one model.
  emit_coefficients <- function(test, model, terms, model_label) {
    for (term in terms) {
      emit(test, sprintf("coef %s [%s]", term, model_label),
           local({ name <- theta_of(model, term); function(t) t[[name]] }), model)
    }
  }
  ## Two ratios of weights (each given as numerator and denominator names), their difference,
  ## and the difference of their logs.
  emit_ratio_test <- function(test, first, second, label_first, label_second, predicted, ids,
                              scale = 1) {
    ratio_first <- function(t) scale * t[[first[1]]] / t[[first[2]]]
    ratio_second <- function(t) scale * t[[second[1]]] / t[[second[2]]]
    emit(test, paste("ratio", label_first), ratio_first, ids)
    emit(test, paste("ratio", label_second), ratio_second, ids)
    emit(test, "difference of ratios", function(t) ratio_first(t) - ratio_second(t), ids, predicted)
    positive <- !anyNA(theta[c(first, second)]) && ratio_first(theta) > 0 && ratio_second(theta) > 0
    if (positive) {
      emit(test, "difference of log ratios",
           function(t) log(ratio_first(t)) - log(ratio_second(t)), ids, predicted)
    } else {
      emit(test, "difference of log ratios (a ratio is not positive)",
           function(t) NA_real_, ids, predicted)
    }
  }
  ## Difference between a term of one model and a term of another (or the same) model.
  emit_difference <- function(test, quantity, model_a, term_a, model_b, term_b, predicted,
                              ids = unique(c(model_a, model_b))) {
    emit(test, quantity,
         function(t) t[[theta_of(model_a, term_a)]] - t[[theta_of(model_b, term_b)]],
         ids, predicted)
  }
  main_no <- id("main", "no labels"); main_same <- id("main", "same party")

  ## T1 (indirect effect): gap weight relative to policy weight, no labels versus same party.
  emit_coefficients("T1", main_no, basic_terms, "no labels")
  emit_coefficients("T1", main_same, basic_terms, "same party")
  emit_ratio_test("T1", c(theta_of(main_no, gap_term), theta_of(main_no, policy)),
                  c(theta_of(main_same, gap_term), theta_of(main_same, policy)),
                  "gap/policy no labels", "gap/policy same party", ">0", c(main_no, main_same))

  ## R1.1 (robustness of T1): policy weight when the clue is for versus against.
  clue_models <- c(id("clue for", "no labels"), id("clue against", "no labels"),
                   id("clue for", "same party"), id("clue against", "same party"))
  for (m in clue_models) emit_coefficients("R1.1", m, c(policy, valence), m)
  emit_ratio_test("R1.1", c(theta_of(clue_models[1], policy), theta_of(clue_models[2], policy)),
                  c(theta_of(clue_models[3], policy), theta_of(clue_models[4], policy)),
                  "policy for/against no labels", "policy for/against same party", ">0", clue_models)

  ## T2.2 (imagined compensation, second step): gap/policy ratio with and without valence.
  absent <- id("valence absent", "no labels"); present <- id("valence present", "no labels")
  emit_coefficients("T2.2", absent, c(policy, gap_term), "no labels, no negative valence")
  emit_coefficients("T2.2", present, basic_terms, "no labels, negative valence")
  emit_ratio_test("T2.2", c(theta_of(absent, gap_term), theta_of(absent, policy)),
                  c(theta_of(present, gap_term), theta_of(present, policy)),
                  "gap/policy no negative valence", "gap/policy negative valence", "=0",
                  c(absent, present))

  ## T2.3 (imagined compensation, third step): valence weight equal across the five groups.
  group_models <- sapply(1:5, function(group) id("advantage group", group))
  if (all(group_models %in% names(models))) {
    for (group in 1:5) {
      emit_coefficients("T2.3", group_models[group], valence, paste("group", group))
    }
    emit_difference("T2.3", "valence weight most one-sided minus most even",
                    group_models[5], valence, group_models[1], valence, "=0", group_models)
    group_terms <- theta_of(group_models, valence)
    if (!anyNA(theta[group_terms])) {
      contrasts <- cbind(-1, diag(4))
      differences <- drop(contrasts %*% theta[group_terms])
      wald <- drop(t(differences) %*%
                     solve(contrasts %*% covariance[group_terms, group_terms] %*% t(contrasts)) %*%
                     differences)
      add_row("T2.3", "Wald chi2 (4 df) equality of the five valence weights", wald, NA,
              pchisq(wald, 4, lower.tail = FALSE), group_models, "=0")
    }
  }

  ## R2 (Assumption 3): valence weight times lean relative to the valence weight.
  for (run in c("pooled", names(characteristics))) {
    if (run == "pooled") {
      no_labels <- id("lean pooled", "no labels"); same_party <- id("lean pooled", "same party")
      terms <- c(valence, "valence_x_lean")
    } else {
      no_labels <- id("lean", run, "no labels"); same_party <- id("lean", run, "same party")
      terms <- c("characteristic_valence", "characteristic_valence_x_lean")
    }
    test <- paste0("R2_", run)
    for (m in c(no_labels, same_party)) emit_coefficients(test, m, terms, m)
    emit_ratio_test(test, c(theta_of(no_labels, terms[2]), theta_of(no_labels, terms[1])),
                    c(theta_of(same_party, terms[2]), theta_of(same_party, terms[1])),
                    "valence x lean / valence no labels", "valence x lean / valence same party",
                    "=0", c(no_labels, same_party))
  }

  ## T3 (imagined dominance): valence weight, large gap versus low gap, no labels.
  low_no <- id("low", "gap", "no labels"); large_no <- id("large", "gap", "no labels")
  low_same <- id("low", "gap", "same party"); large_same <- id("large", "gap", "same party")
  emit_coefficients("T3", large_no, basic_terms, "no labels, large gap")
  emit_coefficients("T3", low_no, basic_terms, "no labels, low gap")
  emit_difference("T3", "valence weight large gap minus low gap",
                  large_no, valence, low_no, valence, "<0")

  ## R3.1 (Assumption 5, second half): the same comparison among same-party contests.
  emit_coefficients("R3.1", large_same, basic_terms, "same party, large gap")
  emit_coefficients("R3.1", low_same, basic_terms, "same party, low gap")
  emit_difference("R3.1", "valence weight large gap minus low gap",
                  large_same, valence, low_same, valence, "=0")

  ## Unnumbered repeat of T3: valence weight at the mean policy distance, large minus low gap.
  repeat_large <- id("policy distance", "large", "gap", "no labels")
  repeat_low <- id("policy distance", "low", "gap", "no labels")
  repeat_terms <- c(valence, "valence_x_policy_distance")
  emit_coefficients("T3_policy_distance", repeat_large, repeat_terms, "no labels, large gap")
  emit_coefficients("T3_policy_distance", repeat_low, repeat_terms, "no labels, low gap")
  emit_difference("T3_policy_distance",
                  "valence weight (at mean policy distance) large gap minus low gap",
                  repeat_large, valence, repeat_low, valence, "<0")

  ## R3.2 (Assumption 5, first half): valence weight when the gap favors the candidate versus
  ## the opponent, no labels, large gap.
  favors_terms <- c("valence_gap_favors_candidate", "valence_gap_favors_opponent")
  emit_coefficients("R3.2", "favors", favors_terms, "no labels, large gap")
  emit_difference("R3.2", "valence weight gap favors candidate minus gap favors opponent",
                  "favors", favors_terms[1], "favors", favors_terms[2], "=0")

  ## T4, R4.1, R4.2 (relative reweighting): 10 * policy weight / valence weight.
  comparisons <- list(
    list("T4", low_no, low_same, "no labels, low gap", "same party, low gap"),
    list("R4.1", low_no, main_same, "no labels, low gap", "same party"),
    list("R4.2", main_no, main_same, "no labels", "same party"))
  for (comparison in comparisons) {
    first <- comparison[[2]]; second <- comparison[[3]]
    emit_coefficients(comparison[[1]], first, basic_terms, comparison[[4]])
    emit_coefficients(comparison[[1]], second, basic_terms, comparison[[5]])
    emit_ratio_test(comparison[[1]], c(theta_of(first, policy), theta_of(first, valence)),
                    c(theta_of(second, policy), theta_of(second, valence)),
                    paste("10*policy/valence", comparison[[4]]),
                    paste("10*policy/valence", comparison[[5]]),
                    "!=0 (lower predicted as reweighting)", c(first, second), scale = ratio_scale)
  }

  ## Weights and ratios in each kind x gap-group cell and in all contests of each kind.
  for (m in c(low_no, large_no, low_same, large_same, main_no, main_same)) {
    emit_coefficients("cells", m, c(policy, valence), m)
    emit("cells", sprintf("10*policy/valence ratio [%s]", m),
         local({
           numerator <- theta_of(m, policy); denominator <- theta_of(m, valence)
           function(t) ratio_scale * t[[numerator]] / t[[denominator]]
         }), m)
  }

  if (length(warnings_seen) > 0) print(table(warnings_seen))
  do.call(rbind, rows_out)
}

results <- do.call(rbind, lapply(variants, run_variant))
rownames(results) <- NULL
write.csv(results, output_file, row.names = FALSE)
cat(sprintf("wrote %s (%d rows)\n", output_file, nrow(results)))

## ---- Summary of the main variant ---------------------------------------------------------
main_quantities <- list(
  c("T1", "difference of ratios"), c("T1", "difference of log ratios"),
  c("R1.1", "difference of ratios"), c("T2.2", "difference of ratios"),
  c("T2.3", "valence weight most one-sided minus most even"),
  c("T2.3", "Wald chi2 (4 df) equality of the five valence weights"),
  c("R2_pooled", "difference of ratios"), c("R2_corruption", "difference of ratios"),
  c("R2_crime", "difference of ratios"), c("R2_unemployment", "difference of ratios"),
  c("T3", "valence weight large gap minus low gap"),
  c("R3.1", "valence weight large gap minus low gap"),
  c("T3_policy_distance", "valence weight (at mean policy distance) large gap minus low gap"),
  c("R3.2", "valence weight gap favors candidate minus gap favors opponent"),
  c("T4", "difference of ratios"), c("T4", "difference of log ratios"),
  c("R4.1", "difference of ratios"), c("R4.1", "difference of log ratios"),
  c("R4.2", "difference of ratios"), c("R4.2", "difference of log ratios"))
summary_rows <- do.call(rbind, lapply(main_quantities, function(q) {
  row <- results[results$variant == "main" & results$test == q[1] & results$quantity == q[2], ]
  data.frame(test = q[1], quantity = substr(q[2], 1, 44), estimate = round(row$estimate, 3),
             se = round(row$se, 3), p = round(row$p, 3))
}))
cat("\nMain variant\n")
print(summary_rows, row.names = FALSE)
