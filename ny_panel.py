#!/usr/bin/env python3
"""
NY Latino Voter Panel - Memory-efficient incremental version
"""

import pandas as pd
import numpy as np
import os
import glob
import re

NY_BASE   = "/Volumes/TOSHIBA EXT/NY_VoterFiles"
PANEL_DIR = os.path.join(NY_BASE, "panel")
os.makedirs(PANEL_DIR, exist_ok=True)

ny_files = sorted(glob.glob(
    os.path.join(NY_BASE, "**/*_bisg.csv"),
    recursive=True
))

print(f"Found {len(ny_files)} NY files")
print(f"First: {os.path.basename(ny_files[0])}")
print(f"Last:  {os.path.basename(ny_files[-1])}")

ACTIVE_CODES = {"ACTIVE", "A", "AM", "AF", "AP", "AU"}

PARTY_SCORE = {
    "DEM":  2,
    "WOR":  1,
    "BLK":  0,
    "IND":  0,
    "OTH":  0,
    "CON": -1,
    "REP": -1
}

def extract_date_ny(filename):
    match = re.search(r"(\d{4}\.\d{2}\.\d{2})", os.path.basename(filename))
    return pd.to_datetime(match.group(1), format="%Y.%m.%d") if match else None

# =============================================================================
# STEP 1: BASELINE COHORT - first file, active Latinos only
# =============================================================================

print("\nLoading baseline cohort...")

baseline_df = pd.read_csv(
    ny_files[0],
    usecols=["SBOEID", "STATUS", "ENROLLMENT", "likely_hispanic"]
)

baseline_df = baseline_df[
    (baseline_df["STATUS"].isin(ACTIVE_CODES)) &
    (baseline_df["likely_hispanic"] == True)
].copy()

baseline_df = baseline_df.rename(columns={
    "SBOEID":     "VoterID",
    "ENROLLMENT": "PartyAffiliation"
})
baseline_df["baseline_party"] = baseline_df["PartyAffiliation"]
baseline_df["baseline_score"] = baseline_df["PartyAffiliation"].map(PARTY_SCORE)
baseline_df = baseline_df[["VoterID", "baseline_party", "baseline_score"]]

print(f"Baseline Latino cohort: {len(baseline_df):,}")
print(baseline_df["baseline_party"].value_counts())

cohort_ids      = set(baseline_df["VoterID"].values)
baseline_lookup = baseline_df.set_index("VoterID")[
    ["baseline_party", "baseline_score"]
].to_dict("index")

# =============================================================================
# STEP 2: INCREMENTAL PANEL
# =============================================================================

prev_snapshot = None
all_summaries = []
party_dists   = []

for i, f in enumerate(ny_files):
    file_date = extract_date_ny(f)
    print(f"  [{i+1}/{len(ny_files)}] {os.path.basename(f)}...", end=" ")

    try:
        df = pd.read_csv(
            f,
            usecols=["SBOEID", "ENROLLMENT", "STATUS", "likely_hispanic"]
        )

        # Filter to Latino cohort only
        df = df[df["SBOEID"].isin(cohort_ids)].copy()
        df = df.rename(columns={
            "SBOEID":     "VoterID",
            "ENROLLMENT": "PartyAffiliation"
        })

        df["date"]             = file_date
        df["is_active"]        = df["STATUS"].isin(ACTIVE_CODES)
        df["party_score"]      = df["PartyAffiliation"].map(PARTY_SCORE)
        df["baseline_score"]   = df["VoterID"].map(
            lambda x: baseline_lookup.get(x, {}).get("baseline_score")
        )
        df["cumulative_shift"] = df["party_score"] - df["baseline_score"]

        # Party distribution
        dist = df.groupby("PartyAffiliation").size().reset_index(name="n")
        dist["date"]     = file_date
        dist["n_total"]  = len(df)
        dist["n_active"] = df["is_active"].sum()
        party_dists.append(dist)

        # Switches vs previous snapshot
        if prev_snapshot is not None:

            merged = df[["VoterID", "PartyAffiliation", "party_score",
                         "is_active", "cumulative_shift"]].merge(
                prev_snapshot[["VoterID", "PartyAffiliation", "party_score"]].rename(
                    columns={"PartyAffiliation": "prev_party",
                             "party_score":      "prev_score"}
                ),
                on="VoterID", how="inner"
            )

            merged["switched"]        = merged["PartyAffiliation"] != merged["prev_party"]
            merged["switched_to_DEM"] = (merged["PartyAffiliation"] == "DEM") & (merged["prev_party"] != "DEM")
            merged["switched_to_REP"] = (merged["PartyAffiliation"] == "REP") & (merged["prev_party"] != "REP")
            merged["switched_to_BLK"] = (merged["PartyAffiliation"] == "BLK") & (merged["prev_party"] != "BLK")
            merged["switched_to_WOR"] = (merged["PartyAffiliation"] == "WOR") & (merged["prev_party"] != "WOR")
            merged["REP_to_DEM"]      = (merged["prev_party"] == "REP") & (merged["PartyAffiliation"] == "DEM")
            merged["REP_to_BLK"]      = (merged["prev_party"] == "REP") & (merged["PartyAffiliation"] == "BLK")
            merged["BLK_to_DEM"]      = (merged["prev_party"] == "BLK") & (merged["PartyAffiliation"] == "DEM")
            merged["DEM_to_REP"]      = (merged["prev_party"] == "DEM") & (merged["PartyAffiliation"] == "REP")
            merged["DEM_to_BLK"]      = (merged["prev_party"] == "DEM") & (merged["PartyAffiliation"] == "BLK")
            merged["BLK_to_REP"]      = (merged["prev_party"] == "BLK") & (merged["PartyAffiliation"] == "REP")
            merged["score_change"]    = merged["party_score"] - merged["prev_score"]

            def summarise(data, label):
                n = len(data)
                if n == 0:
                    return None
                row = {
                    "date":                  file_date,
                    "sample":                label,
                    "n_voters":              n,
                    "n_switched":            data["switched"].sum(),
                    "n_to_DEM":              data["switched_to_DEM"].sum(),
                    "n_to_REP":              data["switched_to_REP"].sum(),
                    "n_to_BLK":              data["switched_to_BLK"].sum(),
                    "n_to_WOR":              data["switched_to_WOR"].sum(),
                    "n_REP_to_DEM":          data["REP_to_DEM"].sum(),
                    "n_REP_to_BLK":          data["REP_to_BLK"].sum(),
                    "n_BLK_to_DEM":          data["BLK_to_DEM"].sum(),
                    "n_DEM_to_REP":          data["DEM_to_REP"].sum(),
                    "n_DEM_to_BLK":          data["DEM_to_BLK"].sum(),
                    "n_BLK_to_REP":          data["BLK_to_REP"].sum(),
                    "mean_score_change":     data["score_change"].mean(),
                    "mean_cumulative_shift": data["cumulative_shift"].mean(),
                }
                for col in ["n_to_DEM","n_to_REP","n_to_BLK","n_to_WOR",
                            "n_REP_to_DEM","n_REP_to_BLK","n_BLK_to_DEM",
                            "n_DEM_to_REP","n_DEM_to_BLK","n_BLK_to_REP"]:
                    row[col.replace("n_","rate_")] = round(row[col] / n * 1000, 4)
                return row

            all_summaries.append(summarise(merged, "all"))
            all_summaries.append(summarise(
                merged[merged["is_active"] == True], "active_only"
            ))

            print(f"{len(df):,} rows | switches: {merged['switched'].sum():,}")

        else:
            print(f"{len(df):,} rows | (baseline)")

        prev_snapshot = df[["VoterID", "PartyAffiliation", "party_score"]].copy()
        del df

    except Exception as e:
        print(f"ERROR: {e}")
        prev_snapshot = None

# =============================================================================
# STEP 3: SAVE
# =============================================================================

print("\nSaving...")

summary_df    = pd.DataFrame([s for s in all_summaries if s is not None])
party_dist_df = pd.concat(party_dists, ignore_index=True)

summary_all    = summary_df[summary_df["sample"] == "all"].drop(columns="sample")
summary_active = summary_df[summary_df["sample"] == "active_only"].drop(columns="sample")

summary_all.to_csv(
    os.path.join(PANEL_DIR, "ny_switch_summary_latino_all.csv"), index=False
)
summary_active.to_csv(
    os.path.join(PANEL_DIR, "ny_switch_summary_latino_active.csv"), index=False
)
party_dist_df.to_csv(
    os.path.join(PANEL_DIR, "ny_party_dist_latino.csv"), index=False
)

print("\nPreview:")
print(summary_all.tail(5).to_string())
print("\nDone.")