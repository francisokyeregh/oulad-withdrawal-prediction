# OULAD feasibility audit: predict withdrawal after day 28
root <- "C:/Users/kokye/OneDrive/Desktop/FSU_Dept Statistics/Spring 2027/Paper1"
cutoff <- 28L

# Set quick_run to TRUE to check the full pipeline on a small scenario grid.
quick_run <- FALSE
simulation_reps <- if (quick_run) 2L else 50L
stability_reps <- if (quick_run) 2L else 30L

packages <- c("data.table", "glmnet", "sparsegl")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
library(data.table)

if (!dir.exists(root)) stop("Folder not found: ", root)

files <- c("studentInfo.csv", "studentRegistration.csv", "studentVle.csv", "vle.csv")
folders <- unique(c(root, list.dirs(root, recursive = TRUE)))
found <- folders[vapply(folders, function(folder) {
  all(file.exists(file.path(folder, files)))
}, logical(1))]

if (length(found) != 1L) {
  stop("Expected one folder containing the four OULAD CSVs. Check the extracted ZIP.")
}

out <- tempfile("OULAD_audit_", tmpdir = root)
if (!dir.create(out)) stop("Could not create the output folder.")
message("Saving audit to: ", out)

read_csv <- function(name, ...) {
  fread(file.path(found[1], name), na.strings = c("", "NA"), ...)
}
save_csv <- function(x, name) fwrite(x, file.path(out, paste0(name, ".csv")))

offer <- c("code_module", "code_presentation")
keys <- c(offer, "id_student")
site_keys <- c(offer, "id_site")

info <- read_csv("studentInfo.csv", select = c(keys, "final_result"))
reg <- read_csv("studentRegistration.csv",
                select = c(keys, "date_registration", "date_unregistration"))
sites <- read_csv("vle.csv", select = c(site_keys, "activity_type"))

check_keys <- function(x, columns, name) {
  if (anyNA(x[, ..columns]) || anyDuplicated(x, by = columns)) {
    stop("Missing or duplicate join keys in ", name)
  }
}
check_keys(info, keys, "studentInfo.csv")
check_keys(reg, keys, "studentRegistration.csv")
check_keys(sites, site_keys, "vle.csv")

# Convert blank strings to NA and flag any unexpected nonnumeric date values.
parse_day <- function(x, column) {
  value <- trimws(as.character(x))
  
  # Treat missing-value markers as NA. Keep negative day offsets.
  value[toupper(value) %in% c("", "NA", "N/A", "?")] <- NA_character_
  
  day <- suppressWarnings(as.numeric(value))
  invalid <- !is.na(value) & !is.finite(day)
  
  if (any(invalid)) {
    examples <- head(unique(value[invalid]), 10L)
    stop(
      "Unexpected value(s) in ", column, ": ",
      paste(encodeString(examples, quote = '"'), collapse = ", "),
      call. = FALSE
    )
  }
  
  day
}

reg[, date_registration := parse_day(date_registration, "date_registration")]
reg[, date_unregistration := parse_day(date_unregistration, "date_unregistration")]
cohort <- merge(info, reg, by = keys, all = TRUE)
cohort[, final_result := trimws(final_result)]

cohort[, reason := fcase(
  is.na(final_result) | final_result == "", "Missing final result",
  is.na(date_registration), "Missing registration date",
  !is.na(date_unregistration) & date_unregistration < date_registration,
  "Withdrawal precedes registration",
  date_registration > cutoff, "Registered after cutoff",
  !is.na(date_unregistration) & date_unregistration <= cutoff, "Withdrew by cutoff",
  final_result == "Withdrawn" & !is.na(date_unregistration), "Eligible withdrawal",
  final_result %in% c("Pass", "Fail", "Distinction") & is.na(date_unregistration),
  "Eligible non-withdrawal",
  default = "Conflicting or unknown outcome"
)]

flow <- cohort[, .(n = .N), by = c(offer, "final_result", "reason")]
save_csv(flow, "02_cohort_flow")
eligible <- cohort[reason %in% c("Eligible withdrawal", "Eligible non-withdrawal")]
eligible[, withdrawn := as.integer(reason == "Eligible withdrawal")]
print(eligible[, .N, by = .(final_result, withdrawn)])

if (uniqueN(eligible$withdrawn) != 2L) {
  stop("The eligible cohort needs both outcome classes. Check 02_cohort_flow.csv.")
}

# Use clicks from day 0 through day 28. Keep day 0 separate from weeks 1–4.
clicks <- read_csv("studentVle.csv", select = c(keys, "id_site", "date", "sum_click"))
early <- clicks[between(date, 0L, cutoff) & !is.na(sum_click) & sum_click > 0]
rm(clicks)
early <- early[eligible[, ..keys], on = keys, nomatch = 0L]
early <- merge(early, sites, by = site_keys, all.x = TRUE)
early[, week := as.integer(ceiling(date / 7))]

activity <- early[, .(total_clicks = sum(as.numeric(sum_click)),
                      active_days = uniqueN(date)), by = keys]
eligible <- merge(eligible, activity, by = keys, all.x = TRUE)
setnafill(eligible, fill = 0, cols = c("total_clicks", "active_days"))

offering_summary <- eligible[, .(
  n = .N,
  withdrawals = sum(withdrawn),
  nonwithdrawals = sum(withdrawn == 0L),
  withdrawal_rate = mean(withdrawn),
  no_recorded_click_rate = mean(total_clicks == 0),
  median_clicks = median(as.numeric(total_clicks))
), by = offer]
save_csv(offering_summary, "04_offering_summary")

resources <- sites[!is.na(activity_type), .(listed_sites = .N),
                   by = c(offer, "activity_type")]
usage <- early[!is.na(activity_type), .(clicked_sites = uniqueN(id_site)),
               by = c(offer, "activity_type")]
coverage <- merge(resources, usage, by = c(offer, "activity_type"), all.x = TRUE)
coverage[is.na(clicked_sites), clicked_sites := 0L]
save_csv(coverage, "05_resource_coverage")

weekly <- early[!is.na(activity_type), .(
  clicks = sum(as.numeric(sum_click)),
  days = uniqueN(date)
), by = c(keys, "activity_type", "week")]

features <- character()
if (nrow(weekly)) {
  wide <- dcast(weekly, code_module + code_presentation + id_student ~
                  activity_type + week, value.var = c("clicks", "days"), fill = 0)
  features <- setdiff(names(wide), keys)
  eligible <- merge(eligible, wide, by = keys, all.x = TRUE)
  setnafill(eligible, fill = 0, cols = features)
  eligible[, (features) := lapply(.SD, log1p), .SDcols = features]
}
eligible[, log_total_clicks := log1p(total_clicks)]
if (any(!grepl("^[0-9]{4}[BJ]$", eligible$code_presentation))) {
  stop("Unexpected course presentation code. Expected YYYYB or YYYYJ.")
}

# Average precision handles tied predictions by grouping equal scores.
score <- function(y, p, split, model) {
  ranked <- data.table(y, p)[, .(events = sum(y), count = .N), by = p]
  setorder(ranked, -p)
  ap <- if (uniqueN(y) == 2L) {
    sum(ranked$events * cumsum(ranked$events) / cumsum(ranked$count)) / sum(y)
  } else NA_real_
  
  data.table(split, model, average_precision = ap,
             brier = mean((y - p)^2), observed_rate = mean(y),
             mean_prediction = mean(p), calibration_gap = mean(p) - mean(y))
}

basic <- c("log_total_clicks", "active_days")
feature_type <- sub("^(clicks|days)_(.*)_[0-4]$", "\\2", features)
rules <- c("lambda.min", "lambda.1se")
set.seed(2027)

# Balance folds by student-level event status while keeping repeat enrollments together.
make_folds <- function(ids, y) {
  students <- data.table(id = ids, y = y)[, .(event = max(y)), by = id]
  students[, fold := sample(rep(1:5, length.out = .N)), by = event]
  students$fold[match(ids, students$id)]
}

fit_models <- function(x, y, groups, fold, models) {
  fits <- lapply(models, function(model) {
    cols <- if (model == "Basic elastic net") seq_len(2L) else seq_len(ncol(x))
    design <- x[, cols, drop = FALSE]
    cv <- if (model == "Expanded sparse-group lasso") {
      sparsegl::cv.sparsegl(design, y, group = match(groups, unique(groups)),
                            family = "binomial", foldid = fold,
                            asparse = 0.5, pred.loss = "deviance", nlambda = 50)
    } else {
      glmnet::cv.glmnet(design, y, family = "binomial", alpha = 0.5,
                        foldid = fold, type.measure = "deviance", nlambda = 50)
    }
    list(cv = cv, cols = cols)
  })
  setNames(fits, models)
}

extract_terms <- function(fit, groups, rule) {
  beta <- as.numeric(coef(fit$cv, s = rule))[-1L]
  stopifnot(length(beta) == length(fit$cols), all(is.finite(beta)))
  data.table(group = groups[fit$cols], selected = abs(beta) > 1e-8)
}

evaluate_models <- function(fits, x, y, groups, label, truth = NULL) {
  rbindlist(lapply(names(fits), function(model) {
    fit <- fits[[model]]
    rbindlist(lapply(rules, function(rule) {
      eta <- predict(fit$cv, newx = x[, fit$cols, drop = FALSE],
                     s = rule, type = "link")
      terms <- extract_terms(fit, groups, rule)
      picked <- unique(terms[selected == TRUE & group != "Basic", group])
      result <- score(y, plogis(as.numeric(eta)), label, model)
      result[, `:=`(rule = rule, nonzero = sum(terms$selected),
                    detailed_groups = length(picked))]
      if (!is.null(truth)) {
        result[, `:=`(true_groups = length(truth),
                      true_groups_selected = sum(picked %in% truth),
                      false_groups_selected = sum(!picked %in% truth))]
      }
      result
    }))
  }))
}

models <- c("Basic elastic net", "Expanded elastic net", "Expanded sparse-group lasso")
grouped_models <- models[-1L]
splits <- metrics <- stability <- list()
for (module in sort(unique(eligible$code_module))) {
  students <- eligible[code_module == module]
  offerings <- sort(unique(students$code_presentation))
  for (target in offerings[-1L]) {
    test <- students[code_presentation == target]
    earlier <- students[code_presentation < target]
    train <- earlier[!id_student %in% test$id_student]
    label <- paste(module, target, sep = "_")
    comparisons <- unique(c(train$code_presentation, target))
    shared <- resources[
      code_module == module & code_presentation %in% comparisons,
      .(offerings = uniqueN(code_presentation)), by = activity_type
    ][offerings == length(comparisons), activity_type]
    detailed <- features[feature_type %in% shared]
    detailed <- detailed[vapply(detailed, function(nm) uniqueN(train[[nm]]) > 1L,
                                 logical(1))]
    detailed <- detailed[order(feature_type[match(detailed, features)])]
    cols <- c(basic, detailed)
    groups <- c(rep("Basic", 2L), feature_type[match(detailed, features)])
    splits[[label]] <- data.table(
      split = label, n_train = nrow(train), n_test = nrow(test),
      removed_students = uniqueN(earlier[id_student %in% test$id_student, id_student]),
      train_withdrawals = sum(train$withdrawn), test_withdrawals = sum(test$withdrawn),
      usable_p = length(cols), p_over_n = length(cols) / nrow(train),
      status = "Evaluated"
    )
    if (min(tabulate(train$withdrawn + 1L, nbins = 2L)) < 10L ||
        uniqueN(test$withdrawn) < 2L || !length(detailed)) {
      splits[[label]][, status := "Insufficient outcome classes or detailed features"]
      next
    }
    message("OULAD split: ", label)
    x <- as.matrix(train[, ..cols])
    z <- as.matrix(test[, ..cols])
    y <- train$withdrawn
    fold <- make_folds(train$id_student, y)
    fits <- fit_models(x, y, groups, fold, models)
    logistic <- glm(withdrawn ~ log_total_clicks + active_days, data = train,
                    family = binomial())
    baseline <- rbindlist(list(
      score(test$withdrawn, rep(mean(y), nrow(test)), label, "Training prevalence"),
      score(test$withdrawn, predict(logistic, test, type = "response"),
            label, "Basic logistic")
    ))
    metrics[[label]] <- rbindlist(list(baseline,
      evaluate_models(fits, z, test$withdrawn, groups, label)), fill = TRUE)

    # Subsample whole students, retune and count resource-group selection.
    ids <- unique(train$id_student)
    trials <- lapply(seq_len(stability_reps), function(rep_id) {
      keep <- train$id_student %in% sample(ids, floor(0.8 * length(ids)))
      if (min(tabulate(y[keep] + 1L, nbins = 2L)) < 5L) return(NULL)
      fitted <- fit_models(x[keep, , drop = FALSE], y[keep], groups,
                           make_folds(train$id_student[keep], y[keep]), grouped_models)
      rbindlist(lapply(names(fitted), function(model) {
        rbindlist(lapply(rules, function(rule) {
          terms <- extract_terms(fitted[[model]], groups, rule)
          terms[group != "Basic", .(selected = any(selected)), by = group][
            , `:=`(model = model, rule = rule, replicate = rep_id)]
        }))
      }))
    })
    trials <- rbindlist(trials)
    if (nrow(trials)) stability[[label]] <- trials[
      , .(selection_frequency = mean(selected), resamples = .N),
      by = .(model, rule, group)][, split := label]
  }
}
if (!length(metrics)) stop("No temporal split could be modeled.")
save_csv(rbindlist(splits), "07_temporal_splits")
real <- rbindlist(metrics)
save_csv(real, "10_model_performance")
if (length(stability)) save_csv(rbindlist(stability), "11_group_stability")

paired <- function(results, ids) {
  a <- results[model == "Basic elastic net"]
  b <- results[model == "Expanded elastic net"]
  c <- results[model == "Expanded sparse-group lasso"]
  difference <- function(left, right, description) {
    join <- c(ids, "rule")
    pair <- merge(left[, c(join, "average_precision", "brier"), with = FALSE],
                  right[, c(join, "average_precision", "brier"), with = FALSE],
                  by = join, suffixes = c("_left", "_right"))
    pair[, .(comparison = description,
             delta_ap = average_precision_right - average_precision_left,
             delta_brier = brier_right - brier_left), by = join]
  }
  rbindlist(list(difference(a, b, "Expanded versus basic elastic net"),
                 difference(b, c, "Sparse-group lasso versus expanded elastic net")))
}
real_pairs <- paired(real, "split")
save_csv(real_pairs, "12_OULAD_paired_differences")
plot_data <- real_pairs[comparison == "Expanded versus basic elastic net" &
                          rule == "lambda.min"]
if (nrow(plot_data) > 0L) {
  delta <- plot_data$delta_ap
  
  point_color <- ifelse(delta > 0, "#0072B2",
                        ifelse(delta < 0, "#D55E00", "gray45"))
  point_shape <- ifelse(delta > 0, 19,
                        ifelse(delta < 0, 17, 18))
  
  png(file.path(out, "OULAD_paired_average_precision.png"),
      width = 1400, height = 900, res = 140)
  
  par(mar = c(4.5, 8, 2, 1))
  
  dotchart(delta, labels = plot_data$split,
           color = point_color, pch = point_shape,
           xlim = range(c(0, delta), finite = TRUE),
           xlab = "Average precision difference (expanded minus basic)")
  
  abline(v = 0, lty = 2, col = "gray50")
  invisible(dev.off())
}
save_csv(real_pairs[, .(offerings = .N, mean_delta_ap = mean(delta_ap),
                       mean_delta_brier = mean(delta_brier)),
                   by = .(comparison, rule)], "13_OULAD_paired_summary")

# Simulation: two broad measures and blocks of ten detailed predictors.
# Four groups carry signal in training when strength > 0.
# "Changed groups" replaces two of the four active groups in the later offering.
core_grid <- CJ(
  p = c(250L, 500L, 1000L, 2000L),
  rho = c(0.30, 0.80),
  strength = c(0, 0.25, 0.60),
  shift = c("Stable", "Weaker", "Changed groups"),
  later_rate = 0.18
)
core_grid <- core_grid[strength > 0 | shift == "Stable"]
prevalence_grid <- CJ(
  p = c(1000L, 2000L),
  rho = c(0.30, 0.80),
  strength = 0.60,
  shift = "Stable",
  later_rate = 0.30
)
grid <- rbindlist(list(core_grid, prevalence_grid))
stopifnot(nrow(core_grid) == 56L, nrow(prevalence_grid) == 4L,
          nrow(grid) == 60L, nrow(grid[p > 500L]) == 32L,
          anyDuplicated(grid) == 0L)

if (quick_run) {
  grid <- grid[p == 1000L & rho == 0.80 & strength == 0.60 &
                 shift == "Stable" & later_rate == 0.18]
}
grid[, `:=`(scenario = .I, n_train = 500L, n_test = 2000L,
            training_rate = 0.18, replicates = simulation_reps)]
grid[, p_over_n := p / n_train]
save_csv(grid, "20_simulation_scenarios")

simulate_design <- function(n, rho, blocks) {
  basic_x <- matrix(rnorm(2L * n), ncol = 2L)
  latent <- matrix(rnorm(n * max(blocks)), nrow = n)
  noise <- matrix(rnorm(n * length(blocks)), nrow = n)
  cbind(basic_x, sqrt(rho) * latent[, blocks, drop = FALSE] + sqrt(1 - rho) * noise)
}
simulate_outcome <- function(x, beta, rate) {
  lp <- drop(x %*% beta)
  intercept <- uniroot(function(a) mean(plogis(a + lp)) - rate,
                       interval = c(-50, 50))$root
  rbinom(nrow(x), 1L, plogis(intercept + lp))
}

sim_res <- vector("list", nrow(grid))
for (i in seq_len(nrow(grid))) {
  setting <- grid[i]
  message("Simulation scenario ", i, "/", nrow(grid))
  p <- setting$p
  blocks <- ceiling(seq_len(p - 2L) / 10)
  groups <- c(rep("Basic", 2L), paste0("Resource_", blocks))
  train_groups <- 1:4
  test_groups <- if (setting$shift == "Changed groups") c(1L, 2L, 5L, 6L) else train_groups
  informative <- (seq_along(blocks) %% 10L) %in% c(1L, 2L)
  make_beta <- function(active, strength) {
    c(-0.55, -0.40, -strength * as.numeric(blocks %in% active & informative))
  }
  train_beta <- make_beta(train_groups, setting$strength)
  test_strength <- setting$strength * if (setting$shift == "Weaker") 0.5 else 1
  test_beta <- make_beta(test_groups, test_strength)
  # Recovery metrics use the true groups in the training offering.
  truth <- if (setting$strength > 0) paste0("Resource_", train_groups) else character()
  sim_res[[i]] <- rbindlist(lapply(seq_len(setting$replicates), function(rep_id) {
    x <- simulate_design(setting$n_train, setting$rho, blocks)
    z <- simulate_design(setting$n_test, setting$rho, blocks)
    y <- simulate_outcome(x, train_beta, setting$training_rate)
    later_y <- simulate_outcome(z, test_beta, setting$later_rate)
    fits <- fit_models(x, y, groups, make_folds(seq_along(y), y), models)
    evaluate_models(fits, z, later_y, groups, as.character(i), truth)[
      , `:=`(scenario = i, replicate = rep_id, p_over_n = setting$p_over_n)]
  }))
  save_csv(rbindlist(sim_res[seq_len(i)]), "21_simulation_replicates")
}
simulation <- rbindlist(sim_res)
sim_pairs <- paired(simulation, c("scenario", "replicate"))
save_csv(sim_pairs, "22_simulation_paired_differences")
save_csv(sim_pairs[, .(replicates = .N, delta_ap = mean(delta_ap),
                      mcse_delta_ap = sd(delta_ap) / sqrt(.N),
                      delta_brier = mean(delta_brier),
                      mcse_delta_brier = sd(delta_brier) / sqrt(.N)),
                   by = .(scenario, comparison, rule)], "23_simulation_paired_summary")
save_csv(simulation[, .(average_precision = mean(average_precision),
                       brier = mean(brier), calibration_gap = mean(calibration_gap),
                       mean_true_groups_selected = mean(true_groups_selected),
                       mean_false_groups_selected = mean(false_groups_selected),
                       probability_any_detail_selected = mean(detailed_groups > 0)),
                   by = .(scenario, p_over_n, model, rule)], "24_simulation_selection")
writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
message("Finished. Output folder: ", out)
