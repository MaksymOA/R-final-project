# Числа для перевірки слайдів

| Слайд | Число або результат | Джерело |
|---|---|---|
| Дані | 398, 392, 6, 1970–1982 | `sample.csv`, `missing.csv` |
| Графік кривої | Точки і дві лінії | `eda_points.csv`, `replication_curves.csv` |
| Метод | 100 к.с. і масштаб 10, 95% | `PROTOCOL.md`, `analysis.R` |
| Порівняння з підручником | R² 0,606 і 0,688, коефіцієнт квадрата 0,0012 | ISLR, розділ 3.3.2. `replication.csv`, `original_spec.csv` |
| Контролі | Оцінка, ДІ та контраст 100→110 | `robustness.csv`, `coefficients.csv`, `hp_contrast.csv` |
| Стійкість | П’ять змін і N | `robustness.csv` |
| Прогноз | N, RMSE, MAE, 5 folds | `cv_summary.csv`, `cv_predictions.csv`, `cv_groups.csv` |
| Спільний діапазон | Частки записів в інтервалах по 20 к.с. У діапазоні 78–230 к.с. є 288 із 392 та 128 із 410 записів | `eda_points.csv`, `epa_support.csv`, `epa_sample.csv`, `data/processed/epa_2024_passenger_gasoline.csv` |
| EPA 2024 | 78–230 к.с., 288 і 128 записів, RMSE 4,11 → 3,82 і 2,55 → 2,79 | `epa_support.csv`, `epa_sample.csv`, `epa_cv_comparison.csv`. Криві — `epa_curves.csv`. Оцінки з масою та ДІ — `epa_cv_metrics.csv`, `epa_curvature.csv` |
| Періоди | Два періоди, N, оцінки та ДІ | `heterogeneity.csv`, `era_support.csv` |
| Випадкова ознака | 1 000 симуляцій, 5,7% інтервалів поза нулем, абсолютне t квадрата потужності 7,65 | `placebo.csv`, `placebo_runs.csv` |
| Залишки історичної моделі | Оцінки MPG і різниця між спостереженням та оцінкою в M3 | `diagnostics.csv` |

Таблиці без зазначення каталогу знаходяться в `outputs/tables/`. HTML завантажує CSV при збиранні. У готовому файлі вже вбудовано результати та JavaScript графіків.
