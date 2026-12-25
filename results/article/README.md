# Ассеты статьи

Здесь лежат только материалы рукописи. Исходные расчётные результаты по-прежнему находятся в `results/step2/` и `results/step3/`.

## Структура

- `data/` — общий снимок данных для рисунков и таблиц.
- `figures/` — Figure 1–3 и Graphical Abstract (PDF + PNG).
- `tables/imrad_tables.xlsx` — Table 1–3 на отдельных листах.

## Общий слой данных

`R/article_data.R` собирает `data/` из результатов этапов. Состав:

| Файл | Что использует |
|---|---|
| `figure1_lab_pfr.csv` | Figure 1A |
| `estimator_audit.csv` | Figure 1B |
| `rule_attribution_tol_scale_all.csv` | Figure 2 |
| `p_ed_grid_B5000.csv` | Figure 3 |
| `union_recommended_B5000.csv` | Table 3 и Graphical Abstract |
| `null_grid.csv`, `table1_thresholds.csv`, `qn_efficiency.csv` | Table 1 |
| `decision_matrix_multi.csv` | Table 2 |
| `stage2_null_ga.csv` | Graphical Abstract |

Соответствие файлов исходным результатам и число строк записаны в `data/manifest.csv`. Числовые расчёты в `R/article_data.R` не дублируются: берутся подготовленные таблицы этапов 2–3; исключение — `figure1_lab_pfr.csv`, где из stage-1 RDS извлекаются лабораторные `P_fr` для панели Figure 1A в процентной шкале.

## Пересборка

```powershell
$r = 'D:\R\R-4.3.1\bin\Rscript.exe'
$py = 'C:\Users\Angel\.dsh\dsh-runtimes\dsh-primary-runtime\dependencies\python\python.exe'

& $r R\article_data.R
& $r R\make_article_figures.R
& $py scripts\make_article_tables_xlsx.py
& $py article\build_print_docx.py
```

Print-ready DOCX собирается из `article/imrad_v4_print.md` скриптом `article/build_print_docx.py` и встраивает рисунки из `figures/`.

Порядок важен: `article_data.R` создаёт `data/`, затем рисунки и XLSX читают только этот общий слой. Для табличного экспорта нужен Python с `openpyxl`.

После изменения исходных результатов этапов 2–3 достаточно повторить эти три команды; пути в статье и отчётах при этом не меняются.
