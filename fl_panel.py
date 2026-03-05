#!/usr/bin/env python3
"""
FL Voter Panel - Memory-efficient version
Summarises each snapshot incrementally, never holds full panel in memory
"""

import pandas as pd
import numpy as np
import os
import glob
import re

FL_BASE   = "/Volumes/TOSHIBA EXT/FL_VoterFiles"
PANEL_DIR = os.path.join(FL_BASE, "panel")
os.makedirs(PANEL_DIR, exist_ok=True)

fl_files = sorted(glob.glob(
    os.path.join(FL_BASE, "**/*registration_clean.csv"),
    recursive=True
))

RACE_GROUPS  = {"Latino": 4, "Black": 3, "White": 5}
ACTIVE_CODES = {True}

PARTY_SCORE = {
    "DEM":  2, "NPA":  1,
    "OTH":  0, "GRN":  0, "LIB": 0,
    "REP": -1
}

def extract_date(filename):
    match = re.search(r"(\d{4}\.\d{2}\.\d{2})", os.path.basename(filename))
    return pd.to_datetime(match.group(1), format="%Y.%m.%d") if match else None

# =============================================================================
# STEP 1: BASELINE COHORT
# =============================================================================

print("Loading baseline cohort...")
baseline_df = pd.read_csv(
    fl_files[0],
    usecols=["VoterID", "IsActive", "Race", "PartyAffiliation"]
)
baseline_df = baseline_df[
    (baseline_df["IsActive"] == True) &
    (baseline_df["Race"].isin(RACE_GROUPS.values()))
].copy()

baseline_df["race_label"]     = baseline_df["Race"].map({v: k for k, v in RACE_GROUPS.items()})
baseline_df["baseline_party"] = baseline_df["PartyAffiliation"]
baseline_df["baseline_score"] = baseline_df["PartyAffiliation"].map(PARTY_SCORE)
baseline_df = baseline_df[["VoterID", "race_label", "baseline_party", "baseline_score"]]

print(f"Baseline cohort: {len(baseline_df):,}")
print(baseline_df["race_label"].value_counts())

# =============================================================================
# STEP 2: PROCESS EACH RACE GROUP - INCREMENTAL SUMMARISATION
# =============================================================================

for race_name, race_code in RACE_GROUPS.items():

    print(f"\n{'='*60}")
    print(f"Processing: {race_name}")
    print(f"{'='*60}")

    race_baseline = baseline_df[baseline_df["race_label"] == race_name].copy()
    cohort_ids    = set(race_baseline["VoterID"].values)
    
    # Convert to dict for fast lookup: VoterID -> (baseline_party, baseline_score)
    baseline_lookup = race_baseline.set_index("VoterID")[
        ["baseline_party", "baseline_score"]
    ].to_dict("index")

    print(f"Cohort size: {len(cohort_ids):,}")

    # Store previous snapshot for computing switches
    prev_snapshot = None

    # Collect per-snapshot summaries
    all_summaries  = []
    party_dists    = []

    for i, f in enumerate(fl_files):
        file_date = extract_date(f)
        print(f"  [{i+1}/{len(fl_files)}] {os.path.basename(f)}...", end=" ")

        try:
            df = pd.read_csv(f, usecols=["VoterID", "PartyAffiliation", "IsActive"])
            df = df[df["VoterID"].isin(cohort_ids)].copy()

            df["date"]        = file_date
            df["is_active"]   = df["IsActive"] == True
            df["party_score"] = df["PartyAffiliation"].map(PARTY_SCORE)

            # Add baseline info
            df["baseline_party"] = df["VoterID"].map(
                lambda x: baseline_lookup.get(x, {}).get("baseline_party")
            )
            df["baseline_score"] = df["VoterID"].map(
                lambda x: baseline_lookup.get(x, {}).get("baseline_score")
            )

            df["cumulative_shift"] = df["party_score"] - df["baseline_score"]

            # Party distribution for this snapshot
            dist = df.groupby("PartyAffiliation").size().reset_index(name="n")
            dist["date"]       = file_date
            dist["race_label"] = race_name
            dist["n_total"]    = len(df)
            dist["n_active"]   = df["is_active"].sum()
            party_dists.append(dist)

            # Compute switches vs previous snapshot
            if prev_snapshot is not None:

                # Merge current and previous on VoterID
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
                merged["switched_to_NPA"] = (merged["PartyAffiliation"] == "NPA") & (merged["prev_party"] != "NPA")
                merged["REP_to_DEM"]      = (merged["prev_party"] == "REP") & (merged["PartyAffiliation"] == "DEM")
                merged["REP_to_NPA"]      = (merged["prev_party"] == "REP") & (merged["PartyAffiliation"] == "NPA")
                merged["NPA_to_DEM"]      = (merged["prev_party"] == "NPA") & (merged["PartyAffiliation"] == "DEM")
                merged["DEM_to_REP"]      = (merged["prev_party"] == "DEM") & (merged["PartyAffiliation"] == "REP")
                merged["NPA_to_REP"]      = (merged["prev_party"] == "NPA") & (merged["PartyAffiliation"] == "REP")
                merged["DEM_to_NPA"]      = (merged["prev_party"] == "DEM") & (merged["PartyAffiliation"] == "NPA")
                merged["score_change"]    = merged["party_score"] - merged["prev_score"]

                def summarise(data, label):
                    n = len(data)
                    if n == 0:
                        return None
                    row = {
                        "date":                   file_date,
                        "race_label":             race_name,
                        "sample":                 label,
                        "n_voters":               n,
                        "n_switched":             data["switched"].sum(),
                        "n_to_DEM":               data["switched_to_DEM"].sum(),
                        "n_to_REP":               data["switched_to_REP"].sum(),
                        "n_to_NPA":               data["switched_to_NPA"].sum(),
                        "n_REP_to_DEM":           data["REP_to_DEM"].sum(),
                        "n_REP_to_NPA":           data["REP_to_NPA"].sum(),
                        "n_NPA_to_DEM":           data["NPA_to_DEM"].sum(),
                        "n_DEM_to_REP":           data["DEM_to_REP"].sum(),
                        "n_NPA_to_REP":           data["NPA_to_REP"].sum(),
                        "n_DEM_to_NPA":           data["DEM_to_NPA"].sum(),
                        "mean_score_change":      data["score_change"].mean(),
                        "mean_cumulative_shift":  data["cumulative_shift"].mean(),
                    }
                    # Rates per 1000
                    for col in ["n_to_DEM","n_to_REP","n_to_NPA",
                                "n_REP_to_DEM","n_REP_to_NPA","n_NPA_to_DEM",
                                "n_DEM_to_REP","n_NPA_to_REP","n_DEM_to_NPA"]:
                        row[col.replace("n_","rate_")] = round(row[col] / n * 1000, 4)
                    return row

                all_summaries.append(summarise(merged, "all"))
                active_merged = merged[merged["is_active"] == True]
                all_summaries.append(summarise(active_merged, "active_only"))

                print(f"{len(df):,} rows | switches: {merged['switched'].sum():,}")

            else:
                print(f"{len(df):,} rows | (baseline)")

            # Store current as previous - only keep what's needed
            prev_snapshot = df[["VoterID", "PartyAffiliation", "party_score"]].copy()

            # Free memory
            del df
            if prev_snapshot is not None and i > 0:
                pass  # keep prev_snapshot for next iteration

        except Exception as e:
            print(f"ERROR: {e}")
            prev_snapshot = None

    # ==========================================================================
    # SAVE SUMMARIES
    # ==========================================================================

    summary_df = pd.DataFrame([s for s in all_summaries if s is not None])
    party_dist_df = pd.concat(party_dists, ignore_index=True)

    summary_all    = summary_df[summary_df["sample"] == "all"].drop(columns="sample")
    summary_active = summary_df[summary_df["sample"] == "active_only"].drop(columns="sample")

    summary_all.to_csv(
        os.path.join(PANEL_DIR, f"fl_switch_summary_{race_name.lower()}_all.csv"),
        index=False
    )
    summary_active.to_csv(
        os.path.join(PANEL_DIR, f"fl_switch_summary_{race_name.lower()}_active.csv"),
        index=False
    )
    party_dist_df.to_csv(
        os.path.join(PANEL_DIR, f"fl_party_dist_{race_name.lower()}.csv"),
        index=False
    )

    print(f"\nSaved summaries for {race_name}")
    print(summary_all.tail(3).to_string())

    # Free memory before next race group
    del race_baseline, cohort_ids, baseline_lookup
    del all_summaries, party_dists, prev_snapshot, summary_df
    print(f"Memory freed. Moving to next group.\n")

print("\nAll done.")