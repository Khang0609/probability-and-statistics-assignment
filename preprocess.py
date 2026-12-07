"""
Vivado Power & Switching Activity Preprocessing Script
======================================================
Parses Vivado post-implementation power reports (.rpt) and switching activity
interchange format files (.saif) across 30 simulation batches (5 input modes)
for Booth and Array 8x8 multiplier architectures.

Extracted & computed metrics for both Booth and Array:
  - Total_TC, Transitions_per_bit, Switching_Activity_MHz, Total_Toggle_Rate_MHz
  - Dynamic_Power_mW, Static_Power_mW, Total_On_Chip_Power_mW
  - Junction_Temp_C, Dynamic_Energy_nJ

Outputs:
  1. Booth_Switching_and_Power.csv
  2. Array_Switching_and_Power.csv
  3. Booth_Array_Switching_Regression.xlsx (Combined_Regression, Booth, Array)
"""

import os
import re
import pandas as pd

# ---------------------------------------------------------------------------
# Configuration (automatically uses the folder where this script is located)
# ---------------------------------------------------------------------------
BASE_DIR = os.path.dirname(os.path.abspath(__file__))

BOOTH_POWER_DIR = os.path.join(BASE_DIR, "power_booth")
ARRAY_POWER_DIR = os.path.join(BASE_DIR, "power_array")
BOOTH_SAIF_DIR = os.path.join(BASE_DIR, "saif_booth")
ARRAY_SAIF_DIR = os.path.join(BASE_DIR, "saif_array")

BOOTH_CSV = os.path.join(BASE_DIR, "Booth_Switching_and_Power.csv")
ARRAY_CSV = os.path.join(BASE_DIR, "Array_Switching_and_Power.csv")
OUTPUT_XLSX = os.path.join(BASE_DIR, "Booth_Array_Switching_Regression.xlsx")

NUM_BATCHES = 30
BATCHES_PER_MODE = 6
INPUT_BITS = 16          # 8-bit operand a[7:0] + 8-bit operand b[7:0]
DEFAULT_DURATION_US = 19.08

MODE_DESCRIPTIONS = {
    0: "Mode 0 (Low Switching)",
    1: "Mode 1 (Sequential)",
    2: "Mode 2 (0x55/0xAA)",
    3: "Mode 3 (Random)",
    4: "Mode 4 (0x00/0xFF)",
}


# ---------------------------------------------------------------------------
# Parsing Functions
# ---------------------------------------------------------------------------
def parse_power_report(rpt_path: str) -> dict[str, float]:
    """
    Extract Dynamic Power, Device Static Power, Total On-Chip Power (all
    converted from W to mW), and Junction Temperature (C) from a Vivado .rpt file.
    """
    with open(rpt_path, "r", encoding="utf-8", errors="ignore") as f:
        content = f.read()

    patterns = {
        "Dynamic_Power_W": r"Dynamic\s*\(W\)\s*\|\s*([0-9\.]+)",
        "Static_Power_W": r"Device Static\s*\(W\)\s*\|\s*([0-9\.]+)",
        "Total_On_Chip_Power_W": r"Total On-Chip Power\s*\(W\)\s*\|\s*([0-9\.]+)",
        "Junction_Temp_C": r"Junction Temperature\s*\(C\)\s*\|\s*([0-9\.]+)",
    }

    extracted = {}
    for key, pattern in patterns.items():
        match = re.search(pattern, content)
        if not match:
            raise ValueError(f"{key} not found in {rpt_path}")
        extracted[key] = float(match.group(1))

    return {
        "Dynamic_Power_mW": round(extracted["Dynamic_Power_W"] * 1000.0, 3),
        "Static_Power_mW": round(extracted["Static_Power_W"] * 1000.0, 3),
        "Total_On_Chip_Power_mW": round(extracted["Total_On_Chip_Power_W"] * 1000.0, 3),
        "Junction_Temp_C": round(extracted["Junction_Temp_C"], 2),
    }


def parse_saif_file(saif_path: str) -> tuple[float, int]:
    """
    Extract simulation duration (in microseconds) and total input bit
    transitions (TC) across all 16 input bits (a[7:0], b[7:0]) from a .saif file.
    """
    with open(saif_path, "r", encoding="utf-8", errors="ignore") as f:
        content = f.read()

    # 1. Extract simulation duration (ps -> us assuming 1ns/1ps timescale)
    dur_match = re.search(r"\(DURATION\s+(\d+)\)", content)
    duration_us = round(int(dur_match.group(1)) / 1e6, 2) if dur_match else DEFAULT_DURATION_US

    # 2. Extract TC for input ports a[0..7] and b[0..7]
    # Handles both standard a[0] and Vivado-escaped a\[0\] with nested (T0/T1/TX) blocks
    tc_matches = re.findall(
        r"\((?:a|b)(?:_IBUF)?\\?\[\d+\\?\](?:\s*\([A-Z0-9]+\s+\d+\))*\s*\(TC\s+(\d+)\)",
        content,
    )

    # Fallback if net names differ in post-route netlist
    if len(tc_matches) < INPUT_BITS:
        tc_matches = re.findall(r"\(TC\s+(\d+)\)", content)[:INPUT_BITS]

    total_tc = sum(int(val) for val in tc_matches)
    return duration_us, total_tc


def compute_switching_metrics(total_tc: int, duration_us: float) -> tuple[float, float, float]:
    """
    Compute derived switching activity metrics for linear regression:
      - Transitions_per_bit     = Total_TC / 16
      - Switching_Activity_MHz  = Transitions_per_bit / Duration_us
      - Total_Toggle_Rate_MHz   = Total_TC / Duration_us
    """
    transitions_per_bit = total_tc / INPUT_BITS
    switching_activity_mhz = transitions_per_bit / duration_us
    total_toggle_rate_mhz = total_tc / duration_us

    return (
        round(transitions_per_bit, 3),
        round(switching_activity_mhz, 4),
        round(total_toggle_rate_mhz, 3),
    )


# ---------------------------------------------------------------------------
# Dataset Builder
# ---------------------------------------------------------------------------
def build_architecture_dataframe(power_dir: str, saif_dir: str) -> pd.DataFrame:
    """Parse all 30 batches for a single multiplier architecture."""
    rows = []

    for batch_idx in range(1, NUM_BATCHES + 1):
        mode = (batch_idx - 1) // BATCHES_PER_MODE
        rpt_file = os.path.join(power_dir, f"power_{batch_idx:02d}.rpt")
        saif_file = os.path.join(saif_dir, f"batch_{batch_idx:02d}.saif")

        power_metrics = parse_power_report(rpt_file)
        duration_us, total_tc = parse_saif_file(saif_file)
        trans_per_bit, sw_act_mhz, toggle_rate_mhz = compute_switching_metrics(
            total_tc, duration_us
        )

        # Dynamic Energy (nJ) = Dynamic Power (mW) * Duration (us)
        dynamic_energy_nj = round(power_metrics["Dynamic_Power_mW"] * duration_us, 3)

        rows.append({
            "Batch": f"Batch {batch_idx:02d}",
            "Mode": mode,
            "Mode_Description": MODE_DESCRIPTIONS[mode],
            "Duration_us": duration_us,
            "Input_Bits": INPUT_BITS,
            "Total_TC": total_tc,
            "Transitions_per_bit": trans_per_bit,
            "Switching_Activity_MHz": sw_act_mhz,
            "Total_Toggle_Rate_MHz": toggle_rate_mhz,
            "Dynamic_Power_mW": power_metrics["Dynamic_Power_mW"],
            "Static_Power_mW": power_metrics["Static_Power_mW"],
            "Total_On_Chip_Power_mW": power_metrics["Total_On_Chip_Power_mW"],
            "Junction_Temp_C": power_metrics["Junction_Temp_C"],
            "Dynamic_Energy_nJ": dynamic_energy_nj,
        })

    return pd.DataFrame(rows)


def main() -> None:
    df_booth = build_architecture_dataframe(BOOTH_POWER_DIR, BOOTH_SAIF_DIR)
    df_array = build_architecture_dataframe(ARRAY_POWER_DIR, ARRAY_SAIF_DIR)

    # 1. Export two separate CSV files (Booth and Array)
    df_booth.to_csv(BOOTH_CSV, index=False)
    df_array.to_csv(ARRAY_CSV, index=False)

    # 2. Export combined Excel workbook (.xlsx) to preserve numeric formatting across locales
    shared_cols = [
        "Batch", "Mode", "Mode_Description", "Duration_us", "Input_Bits",
        "Total_TC", "Transitions_per_bit", "Switching_Activity_MHz", "Total_Toggle_Rate_MHz",
    ]
    df_combined = df_booth[shared_cols].copy()
    for col in [
        "Dynamic_Power_mW", "Static_Power_mW", "Total_On_Chip_Power_mW",
        "Junction_Temp_C", "Dynamic_Energy_nJ",
    ]:
        df_combined[f"Booth_{col}"] = df_booth[col]
        df_combined[f"Array_{col}"] = df_array[col]

    with pd.ExcelWriter(OUTPUT_XLSX, engine="openpyxl") as writer:
        df_combined.to_excel(writer, sheet_name="Combined_Regression", index=False)
        df_booth.to_excel(writer, sheet_name="Booth", index=False)
        df_array.to_excel(writer, sheet_name="Array", index=False)

    print("Successfully generated:")
    print(f"  - {BOOTH_CSV} ({len(df_booth)} batches)")
    print(f"  - {ARRAY_CSV} ({len(df_array)} batches)")
    print(f"  - {OUTPUT_XLSX} ({len(df_combined)} batches)")


if __name__ == "__main__":
    main()
