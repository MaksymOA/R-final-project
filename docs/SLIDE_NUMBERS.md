# Числа для перевірки слайдів

| Слайд | Число або результат | Джерело |
|---|---|---|
| Мотивація | +33% між 1980 і 2022 | [U.S. DOE FOTW №1289](https://www.energy.gov/cmei/vehicles/articles/fotw-1289-may-8-2023-new-vehicle-fuel-economy-improved-33-1980-2022-while) |
| Еталон | 0,606 → 0,688 | Розділ 3.3.2 і `outputs/tables/replication.csv`, поле published |
| Дані | 398, 392, 6, 1970–1982 | `sample.csv`, `missing.csv` |
| Графік кривої | Точки і дві лінії | `eda_points.csv`, `replication_curves.csv` |
| Метод | 100 к.с. і масштаб 10, 95% | `PROTOCOL.md`, `analysis.R` |
| Збіг | Обидва R² і квадрат | `replication.csv`, `original_spec.csv` |
| Контролі | Оцінка, ДІ та контраст 100→110 | `robustness.csv`, `coefficients.csv`, `hp_contrast.csv` |
| Стійкість | П’ять змін і N | `robustness.csv` |
| Плацебо | 1 000, 5,7%, 7,65 | `placebo.csv`, `placebo_runs.csv` |
| Прогноз | N, RMSE, MAE, 5 folds | `cv_summary.csv`, `cv_predictions.csv`, `cv_groups.csv` |
| EPA 2024 | 78–230 к.с., 288 і 128 записів, RMSE 4,11 → 3,82 і 2,55 → 2,79 | `epa_support.csv`, `epa_sample.csv`, `epa_cv_comparison.csv`. Криві — `epa_curves.csv`. Оцінки з масою та ДІ — `epa_cv_metrics.csv`, `epa_curvature.csv` |
| Періоди | Два періоди, N, оцінки та ДІ | `heterogeneity.csv`, `era_support.csv` |

Таблиці без зазначення каталогу знаходяться в `outputs/tables/`. HTML завантажує CSV при збиранні. У готовому файлі вже вбудовано результати та JavaScript графіків.
