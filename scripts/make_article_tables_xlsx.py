#!/usr/bin/env python3
"""Render results/article/tables/imrad_tables.xlsx from the shared article data.

The input is results/article/data, prepared by R/article_data.R and shared
with the figure generator. One worksheet per article table. All numeric
cells are computed from those data; no table value is entered by hand.
"""
from __future__ import annotations

import csv
from pathlib import Path

from openpyxl import Workbook
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / "results" / "article" / "data"
OUT = ROOT / "results" / "article" / "tables" / "imrad_tables.xlsx"


def read_csv(name: str) -> list[dict[str, str]]:
    with (DATA / name).open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


def require_one(rows: list[dict[str, str]], description: str) -> dict[str, str]:
    if len(rows) != 1:
        raise RuntimeError(f"expected exactly one row for {description}, got {len(rows)}")
    return rows[0]


def pct(value: str | float, digits: int) -> str:
    return f"{100 * float(value):.{digits}f}"


def pair_pct(left: str | float, right: str | float, digits: int = 1) -> str:
    return f"{100 * float(left):.{digits}f} / {100 * float(right):.{digits}f}"


# ---------------------------------------------------------------------------
# Data
# ---------------------------------------------------------------------------
ng = read_csv("null_grid.csv")
qn_eff = read_csv("qn_efficiency.csv")
table1_k = read_csv("table1_thresholds.csv")
dm = read_csv("decision_matrix_multi.csv")
union = read_csv("union_recommended_B5000.csv")
ped = read_csv("p_ed_grid_B5000.csv")

# ---------------------------------------------------------------------------
# Table 1
# ---------------------------------------------------------------------------
def get_ng(dist: str, method: str) -> dict[str, str]:
    return require_one(
        [
            row
            for row in ng
            if row["n"] == "20"
            and row["distribution"] == dist
            and row["method"] == method
            and row["rule"] == "1_3s"
        ],
        f"Table 1 {dist}/{method}",
    )


def qn_efficiency(n: int) -> float:
    return float(
        require_one(
            [
                row
                for row in qn_eff
                if row["distribution"] == "normal" and row["n"] == str(n)
            ],
            f"Qn efficiency n={n}",
        )["qn_efficiency"]
    )


k_ti = float(
    require_one(
        [
            row
            for row in table1_k
            if row["n"] == "20" and abs(float(row["target_pfr"]) - 0.01) < 1e-12
        ],
        "k_TI n=20 target=0.01",
    )["k_ti_conf_95"]
)

t1_rows: list[dict[str, object]] = []
for dist_id, dist_label in [
    ("normal", "Normal (0, 0)"),
    ("pearson_s1.5_k3.0", "Pearson (1.5, 3)"),
]:
    for method, label, is_tolerance in [
        ("Classic", "Classical (X̄, S), 3s", False),
        ("GOST_Trim", "± 3S trimming, 3s", False),
        ("Robust_Qn", "Robust (Med, Qn), 3s", False),
        ("Tol_TI_target_0.01", f"Tolerance 1_3s (k_TI = {k_ti:.3f})", True),
    ]:
        row = get_ng(dist_id, method)
        mean = None if is_tolerance else 100 * float(row["mean"])
        p95 = 100 * float(row["p95"]) if (is_tolerance or method == "Classic") else None
        labs = (
            100 * float(row["share_gt_0.01"])
            if (is_tolerance or method == "Classic")
            else None
        )
        qn_text = None
        if dist_id == "normal" and method == "Robust_Qn":
            qn_text = f"{qn_efficiency(20):.3f} / {qn_efficiency(100):.3f}"
        t1_rows.append(
            {
                "Distribution": dist_label,
                "Estimator / Threshold": label,
                "Mean P_fr (%)": mean,
                "95th pct P_fr (%)": p95,
                "Labs >1% (%)": labs,
                "Qn efficiency (normal; n = 20 / n = 100)": qn_text,
            }
        )

# ---------------------------------------------------------------------------
# Table 2
# ---------------------------------------------------------------------------
def get_dm(n: int, N: int, policy: str) -> dict[str, str]:
    return require_one(
        [
            row
            for row in dm
            if row["suite"] == "main"
            and row["distribution"] == "normal"
            and row["condition"] == "S6_165"
            and row["n"] == str(n)
            and row["N"] == str(N)
            and row["policy"] == policy
        ],
        f"Table 2 n={n} N={N} {policy}",
    )


def mean_q95(row: dict[str, str]) -> str:
    return f"{100 * float(row['mean_rate_null']):.2f} / {100 * float(row['p95_rate_null']):.2f}"


t2_rows: list[list[object]] = []
for n, N in [(20, 1), (30, 1), (50, 1), (100, 1), (20, 2), (100, 2)]:
    classic = get_dm(n, N, "Classic")
    tol_all = get_dm(n, N, "Tol_scale_all")
    tol_only = get_dm(n, N, "Tol_only3") if N == 1 else None
    t2_rows.append(
        [
            n,
            N,
            mean_q95(classic),
            mean_q95(tol_only) if tol_only else "—",
            mean_q95(tol_all),
            f"{100 * float(tol_all['share_gt_0.01_null']):.1f}" if N == 1 else "—",
        ]
    )

# ---------------------------------------------------------------------------
# Table 3
# ---------------------------------------------------------------------------
union_sorted = sorted(union, key=lambda row: (int(row["N"]), int(row["n"])))
t3_rows: list[list[object]] = []
for row in union_sorted:
    t3_rows.append(
        [
            int(row["n"]),
            int(row["N"]),
            row["policy"].removeprefix("No10x/"),
            100 * float(row["target_q95"]),
            100 * float(row["budget_q95"]),
            float(row["lambda"]),
            100 * float(row["val_q95"]),
            f"[{100 * float(row['val_q95_ci_low']):.2f}, {100 * float(row['val_q95_ci_high']):.2f}]",
            "Yes" if row["ci_ok"].upper() == "TRUE" else "No",
        ]
    )

# ---------------------------------------------------------------------------
# Table 4
# ---------------------------------------------------------------------------
def get_ped(n: int, N: int, condition: str) -> dict[str, str]:
    return require_one(
        [
            row
            for row in ped
            if row["n"] == str(n)
            and row["N"] == str(N)
            and row["condition"] == condition
        ],
        f"Table 4 n={n} N={N} {condition}",
    )


t4_rows: list[list[object]] = []
for N in (1, 2):
    for n in (20, 30, 50, 100):
        se4 = get_ped(n, N, "SE4")
        se5 = get_ped(n, N, "SE5")
        re15 = get_ped(n, N, "RE1.5")
        re20 = get_ped(n, N, "RE2.0")
        t4_rows.append(
            [
                n,
                N,
                pair_pct(se4["P_ed_mean"], se4["P_ed_q05"]),
                float(se4["ARL1_median_km"]),
                pair_pct(se5["P_ed_mean"], se5["P_ed_q05"]),
                float(se5["ARL1_median_km"]),
                100 * float(re15["P_ed_mean"]),
                pair_pct(re20["P_ed_mean"], re20["P_ed_q05"]),
                float(re20["ARL1_median_km"]),
            ]
        )

# ---------------------------------------------------------------------------
# Workbook
# ---------------------------------------------------------------------------
NAVY = "1B365D"
GRID = "D0D7DE"
ALT = "F4F7FA"

header_fill = PatternFill("solid", fgColor=NAVY)
header_font = Font(name="Calibri", size=10, bold=True, color="FFFFFF")
caption_font = Font(name="Calibri", size=11, bold=True, color="000000")
body_font = Font(name="Calibri", size=10, color="000000")
note_font = Font(name="Calibri", size=9, italic=True, color="444444")
thin = Side(style="thin", color=GRID)
border = Border(left=thin, right=thin, top=thin, bottom=thin)
header_border = Border(
    left=Side(style="thin", color="FFFFFF"),
    right=Side(style="thin", color="FFFFFF"),
    top=Side(style="thin", color="FFFFFF"),
    bottom=Side(style="thin", color="FFFFFF"),
)


def write_sheet(
    wb: Workbook,
    title: str,
    caption: str,
    headers: list[str],
    rows: list[list[object]],
    widths: list[float],
    *,
    note: str | None = None,
    header_height: float = 42,
    body_height: float = 28,
    landscape: bool = False,
    center_columns: set[int] | None = None,
    text_columns: set[int] | None = None,
    number_formats: dict[tuple[int, int], str] | None = None,
) -> None:
    ws = wb.create_sheet(title)
    ws.sheet_view.showGridLines = False
    ncols = len(headers)
    last_col = get_column_letter(ncols)

    # Caption
    ws.merge_cells(f"A1:{last_col}1")
    ws["A1"] = caption
    ws["A1"].font = caption_font
    ws["A1"].alignment = Alignment(horizontal="left", vertical="top", wrap_text=True)
    ws.row_dimensions[1].height = 34
    ws.row_dimensions[2].height = 6

    # Header
    for c, header in enumerate(headers, start=1):
        cell = ws.cell(row=3, column=c, value=header)
        cell.fill = header_fill
        cell.font = header_font
        cell.alignment = Alignment(horizontal="center", vertical="center", wrap_text=True)
        cell.border = header_border
    ws.row_dimensions[3].height = header_height

    center_columns = center_columns or set()
    text_columns = text_columns or set()
    number_formats = number_formats or {}

    # Data
    for r_idx, values in enumerate(rows, start=1):
        excel_row = 3 + r_idx
        for c_idx, value in enumerate(values, start=1):
            if value is None:
                value = "—"
            cell = ws.cell(row=excel_row, column=c_idx, value=value)
            cell.font = body_font
            cell.border = border
            if isinstance(value, (int, float)) and not isinstance(value, bool):
                horizontal = "right" if c_idx not in center_columns else "center"
            elif c_idx in text_columns:
                horizontal = "left"
            else:
                horizontal = "center"
            cell.alignment = Alignment(horizontal=horizontal, vertical="top", wrap_text=True)
            fmt = number_formats.get((excel_row, c_idx))
            if fmt:
                cell.number_format = fmt
            if r_idx % 2 == 0:
                cell.fill = PatternFill("solid", fgColor=ALT)
        ws.row_dimensions[excel_row].height = body_height

    if note is not None:
        note_row = 3 + len(rows) + 2
        ws.merge_cells(f"A{note_row}:{last_col}{note_row}")
        ws.cell(row=note_row, column=1, value=note)
        ws.cell(row=note_row, column=1).font = note_font
        ws.cell(row=note_row, column=1).alignment = Alignment(
            horizontal="left", vertical="top", wrap_text=True
        )
        ws.row_dimensions[note_row].height = 30

    for c_idx, width in enumerate(widths, start=1):
        ws.column_dimensions[get_column_letter(c_idx)].width = width

    ws.freeze_panes = "A4"
    ws.print_title_rows = "1:3"
    ws.page_setup.orientation = "landscape" if landscape else "portrait"
    ws.page_setup.paperSize = ws.PAPERSIZE_A4
    ws.page_setup.fitToWidth = 1
    ws.page_setup.fitToHeight = 0
    ws.sheet_properties.pageSetUpPr.fitToPage = True


wb = Workbook()
wb.remove(wb.active)

# Table 1
t1_headers = [
    "Distribution",
    "Estimator / Threshold",
    "Mean P_fr (%)",
    "95th pct P_fr (%)",
    "Labs >1% (%)",
    "Qn efficiency (normal; n = 20 / n = 100)",
]
t1_values = [
    [
        row["Distribution"],
        row["Estimator / Threshold"],
        row["Mean P_fr (%)"],
        row["95th pct P_fr (%)"],
        row["Labs >1% (%)"],
        row["Qn efficiency (normal; n = 20 / n = 100)"],
    ]
    for row in t1_rows
]
# Row-specific display precision mirrors the article table.
t1_formats = {
    (4, 3): "0.000", (5, 3): "0.000", (6, 3): "0.000", (7, 3): "0.000",
    (8, 3): "0.00", (9, 3): "0.00", (10, 3): "0.00", (11, 3): "0.00",
    (4, 4): "0.00", (7, 4): "0.000", (8, 4): "0.00", (11, 4): "0.00",
    (4, 5): "0.0", (7, 5): "0.00", (8, 5): "0.0", (11, 5): "0.0",
}
write_sheet(
    wb,
    "Table 1",
    "Table 1. Single-rule 1_3s false-rejection rates (n = 20) and finite-sample Qn efficiency under normality across Gaussian and skewed Pearson distributions",
    t1_headers,
    t1_values,
    [18, 36, 13, 17, 12, 34],
    note="Qn efficiency = var(S_n)/var(Q_n) under the normal distribution; values are shown for n = 20 / n = 100. Dashes indicate not applicable.",
    header_height=44,
    text_columns={1, 2},
    number_formats=t1_formats,
)

# Table 2
write_sheet(
    wb,
    "Table 2",
    "Table 2. Failure of single-rule tolerance calibration (Tol_only3, Tol_scale_all) on the classical multi-rule under normality (N = 1 and N = 2)",
    [
        "n",
        "N",
        "Classic mean / q0.95 (%)",
        "Tol_only3 mean / q0.95 (%)",
        "Tol_scale_all mean / q0.95 (%)",
        "Labs >1% (Tol_scale_all, %)",
    ],
    t2_rows,
    [7, 7, 27, 27, 29, 28],
    header_height=46,
)

# Table 3
write_sheet(
    wb,
    "Table 3",
    "Table 3. Final union-calibrated multi-rule parameters and independent out-of-sample validation (B = 5,000, M = 2,000)",
    [
        "n",
        "N",
        "Policy",
        "Target q0.95 (%)",
        "Budget (%)",
        "λ*",
        "Validated q0.95 (%)",
        "Exact 95% CI (%)",
        "Passes",
    ],
    t3_rows,
    [7, 7, 18, 16, 13, 13, 18, 18, 11],
    header_height=46,
    landscape=True,
    center_columns={1, 2, 9},
    text_columns={3, 8},
    number_formats={
        (r, 4): "0.00" for r in range(4, 12)
    } | {
        (r, 5): "0.00" for r in range(4, 12)
    } | {
        (r, 6): "0.000000" for r in range(4, 12)
    } | {
        (r, 7): "0.00" for r in range(4, 12)
    },
)

# Table 4
write_sheet(
    wb,
    "Table 4",
    "Table 4. Error-detection performance (P_ed and ARL_1) of the strict union-calibrated multi-rule protocol (B = 5,000, M = 2,000)",
    [
        "n",
        "N",
        "4σ P_ed mean / p05 (%)",
        "4σ med ARL_1",
        "5σ P_ed mean / p05 (%)",
        "5σ med ARL_1",
        "ΔRE=1.5 mean P_ed (%)",
        "ΔRE=2.0 mean / p05 P_ed (%)",
        "ΔRE=2.0 med ARL_1",
    ],
    t4_rows,
    [7, 7, 27, 18, 27, 18, 21, 30, 19],
    header_height=58,
    landscape=True,
    center_columns={1, 2},
    number_formats={
        (r, 4): "0" for r in range(4, 12)
    } | {
        (r, 6): "0" for r in range(4, 12)
    } | {
        (r, 7): "0.0" for r in range(4, 12)
    } | {
        (r, 9): "0" for r in range(4, 12)
    },
)

OUT.parent.mkdir(parents=True, exist_ok=True)
wb.save(OUT)
print(f"Wrote {OUT} ({len(wb.sheetnames)} sheets): {', '.join(wb.sheetnames)}")
