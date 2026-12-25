# nonGaussianityInWestgard

Репозиторий воспроизводит расчётную часть дизайна из `plan.txt`: Lean-формализацию структурных утверждений и R-симуляции конечной выборки правил Вестгарда. Полный текст статьи в этот репозиторий не входит.

[REPORT.md](REPORT.md) — сводный отчёт по результатам этапов 1–3: основные выводы, числа и таблицы. Детальные протоколы и аудит сохранены в [REPORT_STEP2.md](REPORT_STEP2.md) и [REPORT_STEP3.md](REPORT_STEP3.md), исходные результаты — в `results/step2/` и `results/step3/`. Шаг 1 с `Δ = Sigma − 1.96` сохранён как исторический; финальный протокол использует `Δ = Sigma − 1.65` и strict-калибровку `B = 5000`. Старые результаты этапа 1 сохранены в `archive/step1/`.

## Состав

- `lean/` — Lean 4.37.1 + Mathlib v4.37.1. В `Westgard/Basic.lean` — правила и их аффинная инвариантность; `FiniteSample.lean` — разложение MSE; `Inflation.lean` — абстрактная лемма Йенсена; `Bound.lean` — граница Кантелли/Чебышёва и plug-in сравнение.
- `R/` — генераторы распределений, оценки Phase I, правила, таблицы, симуляция нулевой сетки, потоковая серия Phase II, а также `article_data.R` и `make_article_figures.R` для ассетов статьи.
- `results/` — результаты этапов 1–3; `results/article/` — общие данные, рисунки и Excel-таблицы статьи.
- `scripts/` — экспорт таблиц статьи в XLSX (`make_article_tables_xlsx.py`).
- `plan.txt` — исходный дизайн.

## Lean без Visual Studio

Visual Studio и VS Code не требуются: используются консольные `lean` и `lake`.

Штатная установка через `elan` в этой среде не работала из-за TLS-ошибки `release.lean-lang.org`, поэтому Lean 4.37.1 установлен вручную из GitHub-релиза и зарегистрирован в elan под официальным именем версии:

```powershell
curl.exe -fL -C - --retry 5 -o D:\lair\tools\lean-4.37.1-windows.zip `
  https://github.com/leanprover/lean4/releases/download/v4.37.1/lean-4.37.1-windows.zip
Expand-Archive D:\lair\tools\lean-4.37.1-windows.zip -DestinationPath D:\lair\tools
Move-Item D:\lair\tools\lean-4.37.1-windows D:\lean
& "$env:USERPROFILE\.elan\bin\elan.exe" toolchain link `
  'leanprover/lean4:v4.37.1' D:\lean
& "$env:USERPROFILE\.elan\bin\elan.exe" default 'leanprover/lean4:v4.37.1'
Set-Content D:\lair\nonGaussianityInWestgard\lean\lean-toolchain 'leanprover/lean4:v4.37.1'
```

Имя toolchain должно совпадать с `Mathlib/lean-toolchain`, иначе `lake exe cache get` отказывается работать. `elan` умеет использовать локально зарегистрированный toolchain с официальным именем, не скачивая его.

В текущей среде toolchain уже перенесён в `D:\lean`; ссылки `elan` для `leanprover/lean4:v4.37.1` и `lean-4.37.1` указывают туда, а официальное имя выбрано toolchain по умолчанию. Проверка из любого каталога:

```powershell
cd D:\
lean --version
lake --version
```

## Использование в других проектах

`lean` и `lake` в PATH — это shims `elan` из `C:\Users\Angel\.elan\bin`. Они читают `lean-toolchain` проекта, а сам Lean физически лежит в `D:\lean`. Поэтому новый проект может использовать тот же toolchain:

```powershell
cd D:\work
lake new my-lean-project
cd my-lean-project
Set-Content .\lean-toolchain 'leanprover/lean4:v4.37.1'
```

Для проекта с Mathlib нужно добавить зависимость в `lakefile.toml`/`lakefile.lean`, выполнить `lake update` и загрузить кеш:

```powershell
$env:PATH = 'D:\mySoft\Git\usr\bin;' + $env:PATH
lake exe cache get
```

Кеш артефактов Mathlib (`C:\Users\Angel\.cache\mathlib`) общий для всех проектов; каталоги `.lake/packages` остаются проектными. Toolchain `D:\lean` тоже общий, а версия Mathlib задаётся в каждом проекте отдельно.

Для `lake exe cache get` в PATH нужен `uname.exe` из Git for Windows (`D:\mySoft\Git\usr\bin` в этой среде): инструмент кеша вызывает `uname` даже на Windows. Перед загрузкой кеша:

```powershell
$env:PATH = 'D:\mySoft\Git\usr\bin;' + $env:PATH
```

После этого из каталога проекта:

```powershell
cd D:\lair\nonGaussianityInWestgard\lean
lean --version
```

Mathlib закреплён на теге `v4.37.1`. Кеш `.olean` загружается с `cache.mathlib.org`; сборка Mathlib из исходников не предусмотрена. Для чистого клонирования:

```powershell
$env:PATH = 'D:\mySoft\Git\usr\bin;' + $env:PATH
$env:MATHLIB_NO_CACHE_ON_UPDATE = "1"
lake update
lake exe cache get
lake build Westgard.Basic
lake build Westgard.FiniteSample
lake build Westgard.Inflation
lake build Westgard.Bound
lake build
```

Модули собираются по одному: на машине с 5.9 ГБ RAM одновременная загрузка четырёх файлов с Mathlib приводила к ошибке выделения памяти. Проверка аксиом:

```powershell
lake env lean CheckAxioms.lean
```

Она печатает для каждой основной теоремы только `propext`, `Classical.choice`, `Quot.sound`.

## R

R 4.3.1: `D:\R\R-4.3.1\bin\Rscript.exe`; Rtools43 установлен. Пакеты `PearsonDS` и `tolerance` установлены в пользовательскую библиотеку R (сборки под R 4.3.3, работают под 4.3.1 с предупреждением). Остальные (`robustbase`, `future.apply`, `ggplot2`, `matrixStats`, `SuppDists`, `boot`, `jsonlite`) уже присутствовали.

Порядок воспроизведения этапа 1 (исторический; старые результаты сохранены):

```powershell
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\run_tolerance_table.R
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\run_table1.R
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\tests.R
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\run_null_grid.R
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\run_bridge.R
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\run_fig1_data.R
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\six_sigma.R
& 'D:\R\R-4.3.1\bin\Rscript.exe' R\make_figures.R
```

`R\run_all.R` инкапсулирует этот порядок, пропуская уже созданные тяжёлые результаты. `R\six_sigma.R` этапа 1 использует `Δ = Sigma − 1.96`; для новой трактовки смотрите `R\step2_six_sigma.R` и `REPORT_STEP2.md`. Кроме того, старый `null_grid` из-за `future::multisession` использовал `L'Ecuyer-CMRG`; это зафиксировано в `R\step2_audit_rng.R`.

Размеры этапа 1: нулевая сетка — `B = 10 000` виртуальных лабораторий на сценарий, 16 распределений × 6 объёмов Phase I, условные `P_fr` одиночных правил считаются по CDF, `R_4s` — квадратура Гаусса—Лежандра. Потоковая серия — `B = 1000`, `M = 2000`, `n∈{20,50}`, три распределения, три метода, условия `null`, `SE1`, `SE2`, `SE3`, `RE1.5`.

### Этап 2: аудит и толерантное мультиправило

Порядок из корня проекта (сырые файлы уже существуют; `step2_run.R` по умолчанию пропускает готовые группы):

```powershell
$r = 'D:\R\R-4.3.1\bin\Rscript.exe'
& $r R\step2_config.R
$env:WG_STEP2_WORKERS = '2'
& $r R\step2_run.R
& $r R\step2_audit_normal.R
& $r R\step2_audit_estimators.R
& $r R\step2_audit_old_bridge.R
& $r R\step2_audit_rng.R
& $r R\step2_audit_old_bridge_repro.R
& $r R\step2_batch_consistency.R
& $r R\step2_summarize.R
& $r R\step2_decision.R
& $r R\step2_decision_single.R
& $r R\step2_tables.R
& $r R\step2_six_sigma.R
& $r R\step2_arl_diagnostics.R
& $r R\step2_flags.R
& $r R\step2_figures.R
& $r R\step2_manifest.R
& $r R\step2_verify.R
```

Этап 2 использует `B = 2000` для основной сетки (два независимых батча по 1000) и `B = 1000` для чувствительностей; `M = 2000`. Сырые данные — `results/step2/raw/`, таблицы — `results/step2/tables/`, рисунки — `results/step2/figures/`, паспорт — `results/step2/manifest.json`. Старые результаты не перезаписываются.

### Этап 3: union-калибровка

Краткий порядок (калибровка запускается отдельно для `N=1` и `N=2`; полный лог — в `results/step3/logs/`):

```powershell
$r = 'D:\R\R-4.3.1\bin\Rscript.exe'
& $r R\step3_attribution.R
$env:WG_STEP3_N = '1'; & $r R\step3_calibrate.R
$env:WG_STEP3_N = '2'; & $r R\step3_calibrate.R
& $r R\step3_evaluate.R
& $r R\step3_calibrate_B5000.R
& $r R\step3_evaluate_B5000.R
& $r R\step3_tables.R
& $r R\step3_figures.R
$env:WG_STEP3_N = '1'; & $r R\step3_skew_oracle.R
$env:WG_STEP3_N = '2'; & $r R\step3_skew_oracle.R
$env:WG_STEP3_SKEW_B = '1000'
$env:WG_STEP3_N = '1'; & $r R\step3_skew_bootstrap.R
$env:WG_STEP3_N = '2'; & $r R\step3_skew_bootstrap.R
& $r R\step3_skew_tables.R
& $r R\step3_manifest.R
& $r R\step3_verify.R
```

Этап 3 использует архитектуру из `plan_step3.txt`: `R_4s` только межуровневый при `N=2`; для `N=1` правила `R_4s` нет. Поэтому этап 3 не сравнивается напрямую с этапом 2, где для `N=1` применялся внутриуровневый `R_4s`. Рабочий протокол по результатам: `12_xbar` при `n < 50` (кроме `n=20, N=1`, где на строгой цели 0.90% нужен `14_xbar`), `10_xbar` при `n >= 50`, пороги масштабируются множителем `lambda`, найденным union-калибровкой; для `N=2` добавляется межуровневый `R_4s`. Финальная строгая поправка для КДЛ — [union_recommended_B5000.csv](results/step3/tables/union_recommended_B5000.csv) (`B=5000`, запас 0.90%/1.80%, точные 95% ДИ). Детали, ограничения и отрицательный результат по чистому случайному сдвигу — в [REPORT_STEP3.md](REPORT_STEP3.md).

### Ассеты статьи

Все материалы статьи собраны в `results/article/`:

- `data/` — общий снимок данных для рисунков и таблиц; собран `R/article_data.R` из результатов этапов 1–3. Состав и источники — в `data/manifest.csv`.
- `figures/` — Figure 1–3 и Graphical Abstract; собираются `R/make_article_figures.R` из `data/`.
- `tables/imrad_tables.xlsx` — Table 1–3 на отдельных листах; собирается `scripts/make_article_tables_xlsx.py` из тех же `data/`.

Полный порядок пересборки:

```powershell
$r = 'D:\R\R-4.3.1\bin\Rscript.exe'
$py = 'C:\Users\Angel\.dsh\dsh-runtimes\dsh-primary-runtime\dependencies\python\python.exe'
& $r R\article_data.R
& $r R\make_article_figures.R
& $py scripts\make_article_tables_xlsx.py
& $py article\build_print_docx.py   # DOCX из article/imrad_v4_print.md
```

Для табличного экспорта нужен Python с `openpyxl`. Figure 2 в статье состоит только из панели атрибуции; Table 1 использует `Qn efficiency` для нормы вместо `E[σ̂/σ]`.

## Определения и отличия от исходного наброска

- `multi` — объединение правил отклонения `1_3s`, `2_2s`, `R_4s`, `4_1s`, `10_xbar`; `1_2s` здесь предупреждающее правило и в объединение не входит. В отдельных столбцах `1_2s` оценивается самостоятельно.
- Пороги сравниваются как абсолютные границы либо как явная пара «оценка масштаба + множитель». Оценки `S` и `Q_n` не смешиваются.
- Смесь `0.95 N(0,1) + 0.05 N(0,9)` стандартизована к дисперсии 1; фактические асимметрия и эксцесс сохранены.
- ГОСТ-усечение ограничено 200 итерациями; несходимость фиксируется, а не замалчивается.
- Для нормальной модели `P_fr`, усреднённый по лабораториям, сравнивается с точной маргинальной формулой через распределение Стьюдента.

## Ограничения

Формализация в Lean покрывает алгебраическую инвариантность, разложение MSE, лемму Йенсена и границу Кантелли/Чебышёва с plug-in сравнением. Аналитическая выпуклость хвостовой функции для конкретных плотностей (симметричных, унимодальных) в Lean не доказывается; она остаётся условием леммы Йенсена и проверяется численно в R. Клинические выводы в отчёте имеют статус модельных и не являются рекомендацией для конкретной лаборатории.
