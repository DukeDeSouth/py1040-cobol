# py1040-cobol

IRS Form 1040 tax calculator for Tax Year 2025, translated from Python to COBOL.

Original Python: [b-k/py1040](https://github.com/b-k/py1040)

## What This Does

Takes your W-2 and other tax information via terminal prompts and calculates your federal income tax — line by line, matching IRS Form 1040.

The original py1040 is a Python tax calculator that uses a cell-based dependency graph (like a spreadsheet) with `eval()` for dynamic formula evaluation. This COBOL translation replaces the dependency graph with explicit sequential computation (topological sort), `eval()` with `COMPUTE` statements, and Python dicts with `WORKING-STORAGE` tables using `REDEFINES`.

## Coverage

| Form | Status |
|------|--------|
| Form 1040 (all lines) | Implemented |
| Schedule 1 (additional income/adjustments) | Implemented |
| Schedule 2 (additional taxes) | Basic |
| Schedule 3 (nonrefundable credits) | Implemented |
| EITC (Earned Income Tax Credit) | Full (4 statuses × 4 kid brackets) |
| CTC Schedule 8812 (Child Tax Credit) | Parts I and IIA |
| Qualified Dividends Worksheet | Implemented |
| Student Loan Interest Worksheet | Implemented |
| Standard Deduction | All statuses, over-65 adjustments |
| Tax Brackets | All 4 statuses, 7 brackets (2025 rates) |

Not covered: Schedule A (itemized), Schedule C/SE (self-employment), Schedule E (rental), AMT, Form 8582/8863/4562.

## Quick Start

### Prerequisites

- [GnuCOBOL](https://gnucobol.sourceforge.io/) 3.x (`brew install gnucobol` on macOS)
- Python 3 (for test harness only)

### Compile and Run

```bash
# Compile
cobc -x -free TAX1040.cob

# Run
./TAX1040

# Or use the script
./run.sh
```

### Run Tests

```bash
python3 test_tax.py
```

## Python → COBOL Translation Map

| Python (py1040) | COBOL (TAX1040.cob) |
|-----------------|---------------------|
| `cell_list` dict with `eval(self.calc)` | `WORKING-STORAGE` fields with `COMPUTE` |
| `deps` dict (dependency graph) | Sequential `PERFORM` order (topological sort) |
| `Cv('cell_name')` lookup | Direct `WS-` variable reference |
| `tax_table()` while loop | `PERFORM VARYING` with bracket table |
| `tax_calc()` $50 rounding | `DIVIDE ... GIVING ... REMAINDER` |
| `std_ded_fn()` | `EVALUATE WS-FILING-STATUS` |
| `eitc()` table + interpolation | EITC table with `REDEFINES` + `COMPUTE ROUNDED` |
| `actc()` function | `1310-ACTC-CALC` paragraph |
| `ctc_status()` ceil math | Manual ceil with integer truncation |
| `max(a,b)` / `min(a,b)` | `FUNCTION MAX` / `FUNCTION MIN` (COBOL-2002) |
| `interview.py` (text editor) | `ACCEPT` / `DISPLAY` (terminal) |
| `print_a_form()` | `9000-DISPLAY-RESULTS` with formatted output |

## Example Output

```
>>>>>>>>>> Form 1040 <<<<<<<<<<
   1 | Wages, salaries, tips                              |     55200.00
   2 | Taxable interest                                   |       200.00
   9 | Total income                                       |     55200.00
  11 | Adjusted gross income                              |     55200.00
  12 | Standard deduction                                 |     15750.00
  15 | Taxable income                                     |     39450.00
  16 | Tax                                                |      4498.50
  22 | Tax minus credits                                  |      4498.50
  24 | Total tax                                          |      4498.50
  25 | Federal tax withheld                               |      6000.00
  33 | Total payments                                     |      6000.00

  34 | *** REFUND ***                                     |      1501.50
```

## Test Results

| Scenario | Filing Status | Wages | Kids | Result |
|----------|--------------|-------|------|--------|
| Single, W-2 only | Single | $55,000 | 0 | Refund $1,501.50 |
| MFJ with CTC | Married Jointly | $85,000 | 2 | Refund $6,894.00 |
| HOH with EITC | Head of Household | $22,000 | 1 | Refund $7,828.00 |

18/18 checks pass — exact match with py1040 Python calculations.

## Project Structure

```
py1040-cobol/
├── TAX1040.cob      ← COBOL program (1,156 lines)
├── test_tax.py      ← Python test harness
├── run.sh           ← Compile & run script
├── README.md
├── LICENSE          ← GPL-2.0 (inherited from py1040)
└── .gitignore
```

## Stats

- **1,156 lines** of COBOL from ~845 lines of Python (1.37× expansion)
- **20 paragraphs** replacing a dynamic dependency graph
- **0 external dependencies** (just GnuCOBOL compiler)
- Tax Year **2025** brackets and rates

## License

GPL-2.0 — derivative work of [b-k/py1040](https://github.com/b-k/py1040).

## Disclaimer

This is a tax calculator, not tax advice. See the [py1040 caveats](https://github.com/b-k/py1040#caveats). The output should be cross-checked against other tax software.
