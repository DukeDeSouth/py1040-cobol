#!/usr/bin/env python3
"""
Test harness for TAX1040.cob — compares COBOL output with py1040 calculations.

Runs the compiled COBOL binary with piped input and verifies key output lines
match expected values computed from py1040 formulas.
"""
import subprocess
import re
import sys
import math

def tax_table(inval, status):
    brackets = {
        "single":   [0, 11925, 48475, 103350, 197300, 250525, 626350, 1e20],
        "mfj":      [0, 23850, 96950, 206700, 394600, 501050, 751600, 1e20],
        "mfs":      [0, 11925, 48475, 103350, 197300, 250525, 375800, 1e20],
        "hoh":      [0, 17000, 64850, 103350, 197300, 250500, 626350, 1e20],
    }
    rates = [0.10, 0.12, 0.22, 0.24, 0.32, 0.35, 0.37]
    cuts = brackets[status]
    total = 0
    i = 0
    while inval >= cuts[i]:
        total += (min(inval, cuts[i+1]) - cuts[i]) * rates[i]
        i += 1
    return total

def tax_calc(inval, status):
    if inval == 0: return 0
    if inval >= 100000: return tax_table(inval, status)
    return tax_table(round(inval/50)*50 + 25, status)

def std_ded(status, over65_count):
    if status == "single":
        return 15750 + 2000 * over65_count
    if status == "mfj":
        return [31500, 33100, 34700, 36300, 37900][min(over65_count, 4)]
    if status == "mfs":
        return [15750, 17350, 18950, 20550, 22150][min(over65_count, 4)]
    if status == "hoh":
        return 23625 + over65_count * 2000
    return 0

def eitc(income, kids, status):
    if status == "mfs": return 0
    data = [
        [8490, 649, 10620, 19104, 17730, 26214],
        [12730, 4328, 23350, 50434, 30470, 57554],
        [17880, 7152, 23350, 57310, 30470, 64430],
        [17880, 8046, 23350, 61555, 30470, 68675],
    ]
    row = min(kids, 3)
    if status == "mfj":
        po_start, po_end = 4, 5
    else:
        po_start, po_end = 2, 3

    if income >= data[row][po_end]: return 0
    if income >= data[row][po_start]:
        return round(100*data[row][1]*(1-(income-data[row][po_start])
                     /(data[row][po_end]-data[row][po_start])))/100
    if income <= data[row][0]:
        return round(income*data[row][1]/data[row][0])/100
    return data[row][1]

def run_cobol(inputs):
    """Run TAX1040 with given inputs, return output text."""
    input_str = "\n".join(str(x) for x in inputs) + "\n"
    result = subprocess.run(
        ["./TAX1040"],
        input=input_str,
        capture_output=True,
        text=True,
        timeout=10
    )
    return result.stdout

def parse_output(output):
    """Extract line_number -> amount from COBOL output."""
    values = {}
    for line in output.split("\n"):
        m = re.match(r'\s*(\d+)\s*\|\s*(.+?)\s*\|\s*([-\d,.]+)', line)
        if m:
            line_num = int(m.group(1))
            label = m.group(2).strip()
            amount = float(m.group(3).replace(",", ""))
            values[line_num] = (label, amount)
    return values

def assert_close(label, actual, expected, tolerance=1.0):
    """Assert values are within tolerance (default $1)."""
    if abs(actual - expected) <= tolerance:
        print(f"  PASS: {label}: ${actual:.2f} (expected ${expected:.2f})")
        return True
    else:
        print(f"  FAIL: {label}: ${actual:.2f} (expected ${expected:.2f}, diff ${abs(actual-expected):.2f})")
        return False

def test_scenario_1():
    """Single filer, $55,000 wages, $200 interest, no kids, $6000 withheld."""
    print("\n=== Scenario 1: Single, $55k wages, no kids ===")

    status_code = 1  # single
    over65 = 0
    kids = 0
    dependents = 0
    has_sloans = 0
    has_capgains = 0
    wages = 55000
    interest = 200
    dividends = 0
    iras = 0
    pensions = 0
    ss = 0
    qbi = 0
    # sch1 all zeros
    s1_state = 0; s1_alimony = 0; s1_sale = 0; s1_farm = 0
    s1_unemploy = 0; s1_other = 0
    s1_hsa = 0; s1_ira = 0; s1_other_adj = 0
    # sch3 all zeros
    s3_ftc = 0; s3_depcare = 0; s3_retire = 0
    # payments
    fed_withheld = 6000
    other_cr = 0

    inputs = [
        status_code, over65, kids, dependents, has_sloans, has_capgains,
        wages, interest, dividends, iras, pensions, ss, qbi,
        s1_state, s1_alimony, s1_sale, s1_farm, s1_unemploy, s1_other,
        s1_hsa, s1_ira, s1_other_adj,
        s3_ftc, s3_depcare, s3_retire,
        fed_withheld, other_cr,
    ]

    output = run_cobol(inputs)
    parsed = parse_output(output)

    agi = wages + interest
    sd = std_ded("single", 0)
    ti = max(agi - sd, 0)
    tax = tax_calc(ti, "single")
    refund = max(fed_withheld - tax, 0)

    ok = True
    ok &= assert_close("AGI (L11)", parsed.get(11, ("", 0))[1], agi)
    ok &= assert_close("Std Ded (L12)", parsed.get(12, ("", 0))[1], sd)
    ok &= assert_close("Taxable Inc (L15)", parsed.get(15, ("", 0))[1], ti)
    ok &= assert_close("Tax (L16)", parsed.get(16, ("", 0))[1], tax)
    ok &= assert_close("Total Tax (L24)", parsed.get(24, ("", 0))[1], tax)
    ok &= assert_close("Refund (L34)", parsed.get(34, ("", 0))[1], refund)
    return ok

def test_scenario_2():
    """MFJ, $85,000 wages, $500 interest, 2 kids, $8500 withheld."""
    print("\n=== Scenario 2: MFJ, $85k wages, 2 kids ===")

    inputs = [
        2, 0, 0,   # MFJ, not over 65, spouse not over 65
        2, 0,       # 2 kids, 0 other dependents
        0, 0,       # no student loans, no cap gains
        85000, 500, # wages, interest
        0, 0, 0, 0, 0, # dividends, iras, pensions, ss, qbi
        0, 0, 0, 0, 0, 0,   # sch1 income
        0, 0, 0,             # sch1 adjustments
        0, 0, 0,             # sch3 credits
        0,                   # ss/med withheld for CTC
        8500, 0,             # fed withheld, other credits
    ]

    output = run_cobol(inputs)
    parsed = parse_output(output)

    agi = 85500
    sd = 31500
    ti = max(agi - sd, 0)  # 54000
    tax = tax_calc(ti, "mfj")

    ctc_per_child = 2 * 2200
    ctc_remaining = ctc_per_child
    ctc_nonref = min(tax, ctc_remaining)
    credits = ctc_nonref
    tax_minus_cr = max(tax - credits, 0)
    total_tax = tax_minus_cr

    e = eitc(agi, 2, "mfj")  # should be 0 (above phaseout)
    refund = max(8500 + e - total_tax, 0)

    ok = True
    ok &= assert_close("AGI (L11)", parsed.get(11, ("", 0))[1], agi)
    ok &= assert_close("Taxable Inc (L15)", parsed.get(15, ("", 0))[1], ti)
    ok &= assert_close("Tax (L16)", parsed.get(16, ("", 0))[1], tax)
    ok &= assert_close("Credits (L19)", parsed.get(19, ("", 0))[1], credits)
    ok &= assert_close("Total Tax (L24)", parsed.get(24, ("", 0))[1], total_tax)
    ok &= assert_close("Refund (L34)", parsed.get(34, ("", 0))[1], refund)
    return ok

def test_scenario_3():
    """HOH, $22,000 wages, 1 kid, EITC eligible, $1800 withheld."""
    print("\n=== Scenario 3: HOH, $22k wages, 1 kid, EITC ===")

    inputs = [
        4, 0,       # HOH, not over 65
        1, 0,       # 1 kid, 0 other dependents
        0, 0,       # no student loans, no cap gains
        22000, 0,   # wages, interest
        0, 0, 0, 0, 0, # dividends, iras, pensions, ss, qbi
        0, 0, 0, 0, 0, 0,   # sch1 income
        0, 0, 0,             # sch1 adjustments
        0, 0, 0,             # sch3 credits
        3000,                # ss/med withheld
        1800, 0,             # fed withheld, other credits
    ]

    output = run_cobol(inputs)
    parsed = parse_output(output)

    agi = 22000
    sd = 23625
    ti = max(agi - sd, 0)  # 0
    tax = 0

    ctc_per_child = 1 * 2200
    ctc_nonref = min(tax, ctc_per_child)  # min(0, 2200) = 0
    total_tax = 0

    e = eitc(agi, 1, "hoh")  # plateau: 4328
    # CTC-IIA: unused = 2200-0 = 2200, seventeen = 1700
    # ltd_unused = min(2200,1700) = 1700
    # scaled = max(0, 0.15*(22000-2500)) = 2925
    # actc: kids<3, ltd_unused(1700) <= scaled(2925) → min(1700,2925) = 1700
    actc = 1700
    total_pay = 1800 + e + actc
    refund = max(total_pay - total_tax, 0)

    ok = True
    ok &= assert_close("AGI (L11)", parsed.get(11, ("", 0))[1], agi)
    ok &= assert_close("Taxable Inc (L15)", parsed.get(15, ("", 0))[1], ti)
    ok &= assert_close("EITC (L27)", parsed.get(27, ("", 0))[1], e)
    ok &= assert_close("ACTC (L28)", parsed.get(28, ("", 0))[1], actc)
    ok &= assert_close("Total Payments (L33)", parsed.get(33, ("", 0))[1], total_pay)
    ok &= assert_close("Refund (L34)", parsed.get(34, ("", 0))[1], refund)
    return ok

if __name__ == "__main__":
    all_pass = True
    all_pass &= test_scenario_1()
    all_pass &= test_scenario_2()
    all_pass &= test_scenario_3()

    print("\n" + "=" * 50)
    if all_pass:
        print("ALL TESTS PASSED")
        sys.exit(0)
    else:
        print("SOME TESTS FAILED")
        sys.exit(1)
