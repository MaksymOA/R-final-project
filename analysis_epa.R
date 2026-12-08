# This extension runs after the original Auto MPG analysis.
epa_raw <- fread("data/raw/epa_2024_fuel_economy.csv")
stopifnot(all(epa_raw$MODEL_YEAR == 2024), !anyDuplicated(epa_raw))
epa_raw[, row_id := .I]
epa_passenger <- epa_raw[`Compliance Category Desc` == "Passenger Vehicles"]
epa_gasoline <- epa_passenger[startsWith(FUEL_USAGE_DESC, "Gasoline") &
                               DRIVE_SOURCE == "C" & HYBRID_YN == "N" & FE_UNIT == "MPG"]
epa <- epa_gasoline[, .(
  row_id, make = MFR_DIVISION_SHORT_NM, carline = CARLINE_NAME,
  model_type = MODEL_TYPE_INDEX, fuel = FUEL_USAGE_DESC,
  mpg = MFR_CITY_FE_LABEL, horsepower = ENG_RATED_HP,
  test_weight = `CAFE Base Level Inertia Weight`)]
epa <- epa[is.finite(mpg) & mpg > 0 & is.finite(horsepower) & horsepower > 0 &
             is.finite(test_weight) & test_weight > 0 &
             !is.na(make) & nzchar(trimws(make)) & !is.na(carline) & nzchar(trimws(carline))]
epa[, group := tolower(paste(trimws(make), sub(" .*", "", trimws(carline))))]

# Same overlap, cohort-specific models. A name prefix keeps related rows together.
historical <- d[, .(row_id, mpg, horsepower, weight1000,
                    group = sub("^([^ ]+ +[^ ]+).*", "\\1", group))]
epa[, weight1000 := test_weight / 1000]
support <- c(max(min(historical$horsepower), min(epa$horsepower)),
             min(max(historical$horsepower), max(epa$horsepower)))
stopifnot(support[1] < support[2])
historical <- historical[between(horsepower, support[1], support[2])]
modern <- epa[between(horsepower, support[1], support[2])]
epa[, in_shared_range := between(horsepower, support[1], support[2])]
fwrite(epa, "data/processed/epa_2024_passenger_gasoline.csv")
epa_sample <- data.table(
  stage = c("Усі рядки EPA", "Клас Passenger Vehicles", "Бензиновий ДВЗ без гібридів",
            "Повні коректні записи EPA", "EPA у спільному діапазоні",
            "Auto MPG у спільному діапазоні"),
  n = c(nrow(epa_raw), nrow(epa_passenger), nrow(epa_gasoline), nrow(epa),
        nrow(modern), nrow(historical)))
save_table(epa_sample, "epa_sample")

cohorts <- list("Auto MPG · 1970–1982" = historical, "EPA · 2024" = modern)
epa_specs <- list(linear = mpg ~ hp10, quadratic = mpg ~ hp10 + I(hp10^2),
                  linear_weight = mpg ~ hp10 + weight1000,
                  quadratic_weight = mpg ~ hp10 + I(hp10^2) + weight1000)
set.seed(1208)
cohort_results <- lapply(cohorts, function(cars) {
  cars[, hp10 := (horsepower - 100) / 10]
  families <- sample(sort(unique(cars$group)))
  stopifnot(length(families) >= 5L, !anyDuplicated(cars$row_id))
  folds <- data.table(group = families, fold = rep(1:5, length.out = length(families)))
  cars[folds, fold := i.fold, on = "group"]
  stopifnot(!anyNA(cars$fold))
  predictions <- rbindlist(lapply(1:5, function(k) {
    assessment <- cars[fold == k]
    training <- cars[fold != k]
    stopifnot(!length(intersect(training$group, assessment$group)))
    rbindlist(lapply(names(epa_specs), function(model) {
      predicted <- predict(lm(epa_specs[[model]], data = training), assessment)
      assessment[, .(model, fold, row_id, group, mpg, predicted, error = mpg - predicted)]
    }))
  }))
  stopifnot(all(is.finite(predictions$predicted)),
            predictions[, all(.N == nrow(cars) & uniqueN(row_id) == .N), by = model]$V1)
  models <- lapply(epa_specs, lm, data = cars)
  metrics <- predictions[, .(n = .N, groups = uniqueN(group), RMSE = sqrt(mean(error^2)),
                             MAE = mean(abs(error))), by = model]
  curvature <- rbindlist(lapply(c("quadratic", "quadratic_weight"), function(model)
    cbind(data.table(model = model), interval(models[[model]], iq, cars$group))))
  curve <- data.table(horsepower = seq(support[1], support[2], length.out = 150))
  curve[, hp10 := (horsepower - 100) / 10]
  for (model in c("linear", "quadratic"))
    curve[, (model) := predict(models[[model]], curve)]
  list(metrics = metrics, curvature = curvature, predictions = predictions,
       points = cars[, .(horsepower, mpg)], curve = curve)
})
cohort_table <- function(name) rbindlist(lapply(cohort_results, "[[", name), idcol = "cohort")
epa_metrics <- cohort_table("metrics")
epa_curvature <- cohort_table("curvature")
epa_comparison <- dcast(epa_metrics, cohort + n + groups ~ model, value.var = "RMSE")
epa_comparison[, `:=`(gain = linear - quadratic,
                      gain_weight = linear_weight - quadratic_weight)]
save_table(epa_metrics, "epa_cv_metrics")
save_table(epa_comparison, "epa_cv_comparison")
save_table(epa_curvature, "epa_curvature")
save_table(cohort_table("predictions"), "epa_cv_predictions")
save_table(cohort_table("curve"), "epa_curves")
save_table(data.table(hp_min = support[1], hp_max = support[2]), "epa_support")

epa_plot <- ggplot(cohort_table("points"), aes(horsepower, mpg)) +
  geom_point(alpha = .42, size = 2, color = "#777182") +
  geom_line(data = melt(cohort_table("curve"), id.vars = c("cohort", "horsepower"),
                        measure.vars = c("linear", "quadratic")),
            aes(y = value, color = variable, linetype = variable), linewidth = 1.15) +
  facet_wrap(~cohort) +
  scale_color_manual(values = c(linear = "#62596c", quadratic = "#ad422e"),
                     labels = c("Пряма", "Квадратична")) +
  scale_linetype_manual(values = c(linear = "dashed", quadratic = "solid"),
                        labels = c("Пряма", "Квадратична")) +
  labs(x = "Потужність, к.с.", y = "Міська економічність, mpg", color = NULL, linetype = NULL) +
  theme_minimal(base_size = 16) +
  theme(legend.position = "top", strip.text = element_text(face = "bold"),
        panel.spacing.x = grid::unit(1.5, "lines"),
        plot.margin = margin(4, 14, 4, 8))
ggsave("outputs/figures/epa_comparison.png", epa_plot, width = 10, height = 3.4, dpi = 180, bg = "white")
