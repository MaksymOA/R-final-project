# Read-only input. All derived files can be regenerated from this script.
if (.Platform$OS.type == "windows")
  invisible(Sys.setlocale("LC_CTYPE", "Ukrainian_Ukraine.utf8"))
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
for (dir in c("data/processed", "outputs/tables", "outputs/figures"))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

save_table <- function(x, name) fwrite(x, paste0("outputs/tables/", name, ".csv"))
fields <- c("mpg", "cylinders", "displacement", "horsepower", "weight",
            "acceleration", "model_year", "origin", "car_name")
raw <- as.data.table(read.table("data/raw/auto-mpg.data", quote = '"',
                              col.names = fields, na.strings = "?"))
stopifnot(nrow(raw) == 398L, sum(is.na(raw$horsepower)) == 6L,
          sum(is.na(raw)) == 6L, !anyDuplicated(raw), all(raw$mpg > 0))
prepare <- function(x) {
  x <- copy(x)
  x[, `:=`(hp10 = (horsepower - 100) / 10, weight1000 = weight / 1000,
           year = 1900 + model_year, year_c = model_year - 76,
           region = factor(origin, 1:3, c("США", "Європа", "Японія")),
           group = tolower(trimws(car_name)),
           era = factor(ifelse(model_year <= 75, "1970–1975", "1976–1982")))]
  x
}
raw[, row_id := .I]
d <- prepare(raw[!is.na(horsepower)])
fwrite(d, "data/processed/auto_complete.csv")
quality <- data.table(field = fields, missing = colSums(is.na(raw[, ..fields])))
save_table(quality, "missing")
key_fields <- c("mpg", "horsepower", "weight", "year")
descriptive <- rbindlist(lapply(key_fields, function(key) {
  v <- d[[key]]
  data.table(field = key, n = length(v), mean = mean(v), sd = sd(v),
             min = min(v), median = median(v), max = max(v))
}))
save_table(descriptive, "descriptive")
save_table(as.data.table(cor(d[, .(mpg, horsepower, weight, year, displacement)]),
                         keep.rownames = "field"), "correlations")
sample_info <- data.table(n_raw = nrow(raw), n = nrow(d), missing_hp = sum(is.na(raw$horsepower)),
                          groups = uniqueN(d$group), min_year = min(d$year), max_year = max(d$year))
save_table(sample_info, "sample")

specs <- list(M1 = mpg ~ hp10, M2 = mpg ~ hp10 + I(hp10^2),
              M3 = mpg ~ hp10 + I(hp10^2) + weight1000 + year_c + region)
fits <- lapply(specs, lm, data = d)
original_linear <- lm(mpg ~ horsepower, data = d)
original_quad <- lm(mpg ~ horsepower + I(horsepower^2), data = d)
comparison <- data.table(
  statistic = c("R² · лінійна", "R² · квадратична", "Коефіцієнт hp², mpg/к.с.²"),
  published = c(.606, .688, .0012),
  reproduced = c(summary(original_linear)$r.squared, summary(original_quad)$r.squared,
                 unname(coef(original_quad)[3])),
  tolerance = c(.001, .001, .00005))
comparison[, match := abs(reproduced - published) <= tolerance]
save_table(comparison, "replication")
book <- summary(original_quad)$coefficients
save_table(data.table(term = rownames(book), coefficient = book[,1], se = book[,2],
                      t = book[,3], p = book[,4], n = nobs(original_quad)), "original_spec")

# OLS sandwich covariances. For HC3 use e_i/(1-h_i); for CR1 sum scores by group.
covariance <- function(fit, groups = NULL) {
  x <- model.matrix(fit)
  e <- residuals(fit)
  bread <- solve(crossprod(x))
  if (is.null(groups)) {
    scores <- x * as.numeric(e / (1 - hatvalues(fit)))
    correction <- 1
  } else {
    scores <- rowsum(x * as.numeric(e), groups, reorder = FALSE)
    g <- nrow(scores)
    correction <- g / (g - 1) * (nrow(x) - 1) / (nrow(x) - ncol(x))
  }
  correction * bread %*% crossprod(scores) %*% bread
}
interval <- function(fit, weights, groups = NULL) {
  co <- coef(fit)
  w <- setNames(rep(0, length(co)), names(co))
  stopifnot(all(names(weights) %in% names(w)))
  w[names(weights)] <- weights
  est <- sum(w * co)
  se <- sqrt(drop(t(w) %*% covariance(fit, groups) %*% w))
  df <- if (is.null(groups)) df.residual(fit) else uniqueN(groups) - 1
  q <- qt(.975, df)
  data.table(estimate = est, lower = est - q * se, upper = est + q * se,
             se = se, t = est / se, n = nobs(fit), R2 = summary(fit)$r.squared)
}
main <- rbindlist(lapply(names(fits), function(model) {
  f <- fits[[model]]
  rbindlist(lapply(names(coef(f)), function(term)
    cbind(data.table(model = model, term = term), interval(f, setNames(1, term), d$group))))
}))
save_table(main, "coefficients")
contrast <- rbindlist(lapply(names(fits), function(model) {
  w <- if (model == "M1") c(hp10 = 1) else c(hp10 = 1, "I(hp10^2)" = 1)
  cbind(data.table(model = model), interval(fits[[model]], w, d$group))
}))
save_table(contrast, "hp_contrast")

iq <- c("I(hp10^2)" = 1)
imputed <- copy(raw)
imputed[is.na(horsepower), horsepower := median(raw$horsepower, na.rm = TRUE)]
reduced <- d[cooks.distance(fits$M3) <= 4/nrow(d)]
version <- function(label, formula, data, clustered = TRUE) {
  f <- lm(formula, data = data)
  cbind(data.table(check = label), interval(f, iq, if (clustered) data$group else NULL))
}
robust <- rbindlist(list(
  version("Основна, CR1", specs$M3, d),
  version("Похибки HC3", specs$M3, d, FALSE),
  version("Імпутація потужності", specs$M3, prepare(imputed)),
  version("Без Cook > 4/N", specs$M3, reduced),
  version("Плюс об’єм двигуна", update(specs$M3, . ~ . + displacement), d),
  version("Рік як категорія", update(specs$M3, . ~ . - year_c + factor(year)), d)))
save_table(robust, "robustness")

era_fit <- lm(mpg ~ (hp10 + I(hp10^2))*era + weight1000 + year_c + region, data = d)
era_term <- grep("^I\\(hp10\\^2\\):era", names(coef(era_fit)), value = TRUE)
stopifnot(length(era_term) == 1)
heterogeneity <- rbindlist(list(
  cbind(data.table(period = "1970–1975"), interval(era_fit, iq, d$group)),
  cbind(data.table(period = "1976–1982"),
        interval(era_fit, c(iq, setNames(1, era_term)), d$group)),
  cbind(data.table(period = "Різниця: пізні − ранні"),
        interval(era_fit, setNames(1, era_term), d$group))))
heterogeneity[, subset_n := c(sum(d$era == levels(d$era)[1]), sum(d$era == levels(d$era)[2]), nrow(d))]
save_table(heterogeneity, "heterogeneity")
ranges <- d[, .(n = .N, hp_min = min(horsepower), hp_max = max(horsepower),
                hp_median = median(horsepower)), by = era]
save_table(ranges, "era_support")

set.seed(8312)
noise_stats <- rbindlist(lapply(seq_len(1000), function(i) {
  shuffled <- copy(d)
  shuffled[, noise := rnorm(.N)]
  out <- interval(lm(update(specs$M3, . ~ . + noise), data = shuffled), c(noise = 1), d$group)
  data.table(run = i, t = out$t, excludes_zero = out$lower > 0 | out$upper < 0)
}))
placebo <- data.table(repeats = nrow(noise_stats), false_signal_rate = mean(noise_stats$excludes_zero),
                      noise_abs_t95 = unname(quantile(abs(noise_stats$t), .95)),
                      curvature_abs_t = abs(main[model == "M3" & term == names(iq), t]))
save_table(noise_stats, "placebo_runs")
save_table(placebo, "placebo")

set.seed(1208)
groups <- sample(sort(unique(d$group)))
folds <- data.table(group = groups, fold = rep(1:5, length.out = length(groups)))
oof <- rbindlist(lapply(1:5, function(k) {
  assessment <- d[group %in% folds[fold == k, group]]
  training <- d[!group %in% assessment$group]
  stopifnot(!length(intersect(training$group, assessment$group)))
  rbindlist(lapply(names(specs), function(model) {
    prediction <- predict(lm(specs[[model]], data = training), assessment)
    data.table(model = model, fold = k, row_id = assessment$row_id, mpg = assessment$mpg,
               predicted = prediction, error = assessment$mpg - prediction)
  }))
}))
stopifnot(oof[, all(.N == nrow(d) & uniqueN(row_id) == .N), by = model]$V1)
save_table(folds, "cv_groups")
save_table(oof, "cv_predictions")
cv <- oof[, .(n = .N, RMSE = sqrt(mean(error^2)), MAE = mean(abs(error))), by = model]
save_table(cv, "cv_summary")

diagnostics <- rbindlist(lapply(c("M2", "M3"), function(model) {
  f <- fits[[model]]
  data.table(model = model, row_id = d$row_id, fitted = fitted(f), residual = residuals(f),
             standardized = rstandard(f), cook = cooks.distance(f))
}))
save_table(diagnostics, "diagnostics")
x <- model.matrix(fits$M3)[, -1, drop = FALSE]
vif <- data.table(term = colnames(x), VIF = vapply(seq_len(ncol(x)), function(j)
  1 / (1 - summary(lm(x[, j] ~ x[, -j, drop = FALSE]))$r.squared), numeric(1)))
save_table(vif, "vif")
save_table(d[, .(mpg, horsepower)], "eda_points")
curve <- data.table(horsepower = seq(min(d$horsepower), max(d$horsepower), length.out = 150))
for (id in c("M1", "M2")) curve[, (id) := predict(fits[[id]], data.table(hp10 = (horsepower - 100)/10))]
save_table(curve, "replication_curves")

theme_set(theme_minimal(base_size = 14))
plot_file <- function(name, plot) ggsave(paste0("outputs/figures/", name, ".png"), plot,
                                          width = 9, height = 5, dpi = 160)
plot_file("mpg", ggplot(d, aes(mpg)) + geom_histogram(binwidth = 2, fill = "#6b6784", color = "white") +
  labs(x = "Міська економічність, mpg", y = "Записів"))
plot_file("curve", ggplot(d, aes(horsepower, mpg)) + geom_point(alpha = .35, color = "#575469") +
  geom_line(data = melt(curve, id.vars = "horsepower"), aes(y = value, color = variable), linewidth = 1.1) +
  scale_color_manual(values = c("#777382", "#ae422e")) + labs(x = "Потужність, к.с.", y = "mpg", color = "Модель"))
plot_file("residuals", ggplot(diagnostics, aes(fitted, residual)) + geom_point(alpha = .45) +
  geom_hline(yintercept = 0, linetype = 2) + geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#ae422e") +
  facet_wrap(~model) + labs(x = "Підігнаний mpg", y = "Залишок, mpg"))
plot_file("qq", ggplot(diagnostics, aes(sample = standardized)) + stat_qq(alpha = .45) +
  stat_qq_line(color = "#ae422e") + facet_wrap(~model) +
  labs(x = "Теоретичний квантиль", y = "Стандартизований залишок"))
plot_file("robustness", ggplot(robust, aes(estimate, reorder(check, -seq_along(check)))) +
  geom_vline(xintercept = 0, linetype = 2) + geom_errorbar(aes(xmin = lower, xmax = upper), width = .16) +
  geom_point(size = 3, color = "#ae422e") + labs(x = "Коефіцієнт квадрата потужності (95% ДІ)", y = NULL))
plot_file("placebo", ggplot(noise_stats, aes(abs(t))) + geom_histogram(binwidth = .2, fill = "#a9a6b0", color = "white") +
  geom_vline(xintercept = placebo$curvature_abs_t, color = "#ae422e", linewidth = 1.2) +
  labs(x = "|t| випадкової ознаки (червона лінія — квадрат потужності)", y = "Симуляцій"))
source("analysis_epa.R", local = TRUE, encoding = "UTF-8")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
