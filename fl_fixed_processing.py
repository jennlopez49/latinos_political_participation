#!/usr/bin/env python3

"""
FL Voter File Processor - Registration Only
Combines per-county files into one statewide file per snapshot date.

FL zips contain per-county files named: CountyCode_YYYYMMDD.txt (registration)
History files are commented out but can be re-enabled if needed.

Output fields:
    VoterID, NameLast, NameFirst, NameMiddle, NameSuffix,
    CountyCode, ResidenceZipcode, ResidenceCity, PartyAffiliation,
    Race, Gender, BirthDate, RegistrationDate, VoterStatus, IsActive,
    SnapshotDate
"""

import pandas as pd
import numpy as np
from pathlib import Path
import re
import zipfile
import shutil
from datetime import datetime
import warnings
warnings.filterwarnings('ignore')

# =============================================================================
# CONFIGURATION
# =============================================================================

# Source — old drive where raw zip files live
SOURCE_PATH = Path("/Volumes/easystore")
FL_PATH     = SOURCE_PATH / "FL_VoterFiles"
TEMP_PATH   = SOURCE_PATH / "temp_unzipped" / "FL"

# Destination — new drive where cleaned output goes
# Update this to match your new drive's name (run `ls /Volumes/` to check)
OUTPUT_PATH = Path("/Volumes/TOSHIBA EXT")

CHUNK_SIZE = 100000

# =============================================================================
# FL COLUMN DEFINITIONS
# =============================================================================

FL_REGISTRATION_COLS = [
    "CountyCode", "VoterID", "NameLast", "NameSuffix", "NameFirst",
    "NameMiddle", "Exemption", "ResidenceAddressLine1", "ResidenceAddressLine2",
    "ResidenceCity", "ResidenceState", "ResidenceZipcode",
    "MailingAddressLine1", "MailingAddressLine2", "MailingAddressLine3",
    "MailingCity", "MailingState", "MailingZipcode", "MailingCountry",
    "Gender", "Race", "BirthDate", "RegistrationDate", "PartyAffiliation",
    "Precinct", "PrecinctGroup", "PrecinctSplit", "PrecinctSuffix",
    "VoterStatus", "CongressionalDistrict", "HouseDistrict", "SenateDistrict",
    "CountyCommissionDistrict", "SchoolBoardDistrict",
    "DaytimeAreaCode", "DaytimePhoneNumber", "DaytimePhoneExtension", "EmailAddress"
]

# Fields to keep in final output — everything needed for BISG + tracking
REGISTRATION_KEEP_COLS = [
    "VoterID",
    "NameLast", "NameFirst", "NameMiddle", "NameSuffix",
    "CountyCode",
    "ResidenceZipcode", "ResidenceCity",
    "PartyAffiliation",
    "Race",
    "Gender",
    "BirthDate",
    "RegistrationDate",
    "VoterStatus",
    "IsActive",
    "SnapshotDate",
    "State"
]

# # FL history columns — uncomment if you need history files
# FL_HISTORY_COLS = [
#     "CountyCode", "VoterID", "ElectionDate", "ElectionType", "HistoryCode"
# ]

# # History output fields
# HISTORY_KEEP_COLS = [
#     "VoterID", "CountyCode", "ElectionDate", "ElectionYear",
#     "ElectionType", "HistoryCode", "VotingMethod", "VoteCounted",
#     "SnapshotDate", "State"
# ]

# =============================================================================
# UTILITY FUNCTIONS
# =============================================================================

def clean_name(x):
    """Clean name fields — uppercase, strip special chars"""
    if pd.isna(x):
        return np.nan
    x = str(x).strip().upper()
    x = re.sub(r"[^A-Z\s\-']", "", x)
    x = re.sub(r"\s+", " ", x).strip()
    return x if x else np.nan

def parse_date_mdy(x):
    """Parse MM/DD/YYYY date format (FL uses this)"""
    if pd.isna(x) or str(x).strip() == "":
        return pd.NaT
    return pd.to_datetime(str(x), format="%m/%d/%Y", errors="coerce")

def standardize_party_fl(x):
    """Standardize FL party codes"""
    if pd.isna(x):
        return "OTH"
    x = str(x).strip().upper()
    mapping = {
        "DEM": "DEM", "DEMOCRATIC": "DEM",
        "REP": "REP", "REPUBLICAN": "REP",
        "NPA": "NPA",
        "LPF": "LIB",
        "GRE": "GRN",
    }
    return mapping.get(x, "OTH")

def extract_county_from_filename(filename):
    """
    Extract county code from FL filename.
    e.g. 'ALA_20240813.txt'   -> 'ALA'
         'ALA_H_20240813.txt' -> 'ALA'
    """
    stem  = Path(filename).stem
    parts = stem.split("_")
    return parts[0].upper()

def extract_date_from_filename(filename):
    """
    Extract 8-digit date from FL filename.
    e.g. 'ALA_20240813.txt' -> '20240813'
    """
    match = re.search(r"(\d{8})", Path(filename).stem)
    return match.group(1) if match else None

def is_history_file(filename):
    """
    Determine if a file is a voter history file.
    History files typically have '_H_' or 'History'/'Hist' in the name,
    or have only 5 columns.
    """
    fname = Path(filename).name.upper()
    if re.search(r"_H_|HISTORY|HIST", fname):
        return True
    # Fall back to column count
    try:
        with open(filename, "r", encoding="latin-1") as f:
            first_line = f.readline()
        col_count = len(first_line.split("\t"))
        return col_count <= 6
    except Exception:
        return False

# =============================================================================
# FL REGISTRATION CHUNK PROCESSING
# =============================================================================

def process_registration_chunk(chunk, county_code, snapshot_date):
    """Clean one chunk of a registration file, return only needed columns"""

    # Overwrite CountyCode from filename to ensure consistency
    chunk["CountyCode"]   = county_code
    chunk["SnapshotDate"] = snapshot_date

    # Filter on critical fields
    chunk = chunk[chunk["VoterID"].notna() & (chunk["VoterID"].astype(str) != "")]
    if len(chunk) == 0:
        return pd.DataFrame()

    # Clean names
    for col in ["NameLast", "NameFirst", "NameMiddle", "NameSuffix"]:
        chunk[col] = chunk[col].apply(clean_name)

    # Drop rows with no last or first name
    chunk = chunk[
        chunk["NameLast"].notna() & (chunk["NameLast"] != "") &
        chunk["NameFirst"].notna() & (chunk["NameFirst"] != "")
    ]
    if len(chunk) == 0:
        return pd.DataFrame()

    # Zip code — keep first 5 digits
    chunk["ResidenceZipcode"] = chunk["ResidenceZipcode"].astype(str).str.strip().str[:5]

    # City
    chunk["ResidenceCity"] = chunk["ResidenceCity"].str.strip().str.upper()

    # Dates
    chunk["BirthDate"]        = chunk["BirthDate"].apply(parse_date_mdy)
    chunk["RegistrationDate"] = chunk["RegistrationDate"].apply(parse_date_mdy)

    # Gender
    chunk["Gender"] = chunk["Gender"].str.strip().str.upper()
    chunk["Gender"] = chunk["Gender"].map(
        {"F": "F", "FEMALE": "F", "M": "M", "MALE": "M"}
    ).fillna("U")

    # Race — keep as integer (FL records actual race, used for BISG validation)
    chunk["Race"] = pd.to_numeric(chunk["Race"], errors="coerce").astype("Int64")

    # Party
    chunk["PartyAffiliation"] = chunk["PartyAffiliation"].apply(standardize_party_fl)

    # Voter status
    chunk["VoterStatus"] = chunk["VoterStatus"].str.strip().str.upper()
    chunk["IsActive"]    = chunk["VoterStatus"] == "ACT"

    chunk["State"] = "FL"

    # Return only the columns we need
    available = [c for c in REGISTRATION_KEEP_COLS if c in chunk.columns]
    return chunk[available]


# # =============================================================================
# # FL HISTORY CHUNK PROCESSING — uncomment to enable
# # =============================================================================
#
# VOTING_METHOD_MAP = {
#     "A": "Absentee/Mail",
#     "E": "Early Voting",
#     "Y": "Polling Place",
#     "P": "Provisional (Not Counted)",
#     "B": "Mail Ballot (Not Counted)",
#     "L": "Mail Late (Not Counted)",
#     "N": "Did Not Vote",
# }
#
# def process_history_chunk(chunk, county_code, snapshot_date):
#     """Clean one chunk of a history file"""
#
#     chunk["CountyCode"]   = county_code
#     chunk["SnapshotDate"] = snapshot_date
#
#     chunk = chunk[chunk["VoterID"].notna() & (chunk["VoterID"].astype(str) != "")]
#     if len(chunk) == 0:
#         return pd.DataFrame()
#
#     chunk["ElectionDate"] = chunk["ElectionDate"].apply(parse_date_mdy)
#     chunk = chunk[chunk["ElectionDate"].notna()]
#     if len(chunk) == 0:
#         return pd.DataFrame()
#
#     chunk["ElectionYear"] = chunk["ElectionDate"].dt.year
#     chunk["ElectionType"] = chunk["ElectionType"].str.strip().str.upper()
#     chunk["HistoryCode"]  = chunk["HistoryCode"].str.strip().str.upper()
#
#     chunk["VotingMethod"] = chunk["HistoryCode"].map(VOTING_METHOD_MAP).fillna("Unknown")
#     chunk["VoteCounted"]  = ~chunk["HistoryCode"].isin(["B", "L", "P", "N"])
#
#     chunk["State"] = "FL"
#
#     available = [c for c in HISTORY_KEEP_COLS if c in chunk.columns]
#     return chunk[available]


# =============================================================================
# SINGLE COUNTY FILE PROCESSOR
# =============================================================================

def process_county_file(file_path, file_type):
    """
    Stream through one county file in chunks.
    Returns a list of cleaned DataFrames (one per chunk).
    file_type: 'registration'   (history support commented out)
    """
    county_code   = extract_county_from_filename(file_path)
    snapshot_date = extract_date_from_filename(file_path)

    # # Uncomment to re-enable history:
    # cols       = FL_HISTORY_COLS if file_type == "history" else FL_REGISTRATION_COLS
    # process_fn = process_history_chunk if file_type == "history" else process_registration_chunk
    cols       = FL_REGISTRATION_COLS
    process_fn = process_registration_chunk

    chunks_out = []

    try:
        chunk_iter = pd.read_csv(
            file_path,
            sep="\t",
            names=cols,
            header=None,
            encoding="latin-1",
            on_bad_lines="skip",
            chunksize=CHUNK_SIZE,
            low_memory=False,
            dtype=str
        )

        for chunk in chunk_iter:
            # Drop any accidental header rows baked into data
            chunk   = chunk[chunk.iloc[:, 0].str.upper() != "COUNTYCODE"]
            cleaned = process_fn(chunk, county_code, snapshot_date)
            if len(cleaned) > 0:
                chunks_out.append(cleaned)

    except Exception as e:
        print(f"      ERROR reading {Path(file_path).name}: {e}")

    return chunks_out

# =============================================================================
# COMBINE ALL COUNTY FILES FOR ONE SNAPSHOT
# =============================================================================

def combine_county_files(extracted_files, year_clean_path, snapshot_label):
    """
    Given all .txt files from one unzipped snapshot:
    - Process registration files only (history skipped)
    - Combine all counties into one statewide CSV
    """
    reg_files = [f for f in extracted_files if not is_history_file(f)]

    # # Uncomment to re-enable history:
    # hist_files = [f for f in extracted_files if is_history_file(f)]

    results = {}

    # --- Registration ---
    if reg_files:
        print(f"    Combining {len(reg_files)} county registration files...")
        all_chunks = []

        for f in sorted(reg_files):
            county = extract_county_from_filename(f)
            print(f"      Reading: {county}")
            all_chunks.extend(process_county_file(f, "registration"))

        if all_chunks:
            combined = pd.concat(all_chunks, ignore_index=True)
            out_name = f"{snapshot_label}_registration_clean.csv"
            out_path = year_clean_path / out_name
            combined.to_csv(out_path, index=False)
            print(f"    Saved: {out_name} ({len(combined):,} records)")
            results["registration"] = len(combined)

    # # --- History --- uncomment to re-enable
    # if hist_files:
    #     print(f"    Combining {len(hist_files)} county history files...")
    #     all_chunks = []
    #
    #     for f in sorted(hist_files):
    #         county = extract_county_from_filename(f)
    #         print(f"      Reading: {county}")
    #         all_chunks.extend(process_county_file(f, "history"))
    #
    #     if all_chunks:
    #         combined = pd.concat(all_chunks, ignore_index=True)
    #         out_name = f"{snapshot_label}_history_clean.csv"
    #         out_path = year_clean_path / out_name
    #         combined.to_csv(out_path, index=False)
    #         print(f"    Saved: {out_name} ({len(combined):,} records)")
    #         results["history"] = len(combined)

    return results

# =============================================================================
# ZIP EXTRACTION
# =============================================================================

def extract_zip(zip_path, temp_dir):
    """Unzip a single zip file, return list of extracted .txt/.csv files"""
    zip_stem = Path(zip_path).stem
    out_dir  = Path(temp_dir) / zip_stem
    out_dir.mkdir(parents=True, exist_ok=True)

    print(f"  Unzipping: {Path(zip_path).name}")
    try:
        with zipfile.ZipFile(zip_path, "r") as zf:
            zf.extractall(out_dir)
    except zipfile.BadZipFile:
        print(f"    WARNING: Bad zip file: {Path(zip_path).name}")
        return []
    except Exception as e:
        print(f"    ERROR unzipping: {e}")
        return []

    extracted = list(out_dir.rglob("*.txt")) + list(out_dir.rglob("*.csv"))
    return extracted

def get_snapshot_label(zip_path, extracted_files):
    """
    Derive a clean YYYY.MM.DD label from the zip name or first extracted filename.
    e.g. '2024.08.13_VoterDetail.zip' -> '2024.08.13'
         'ALA_20240813.txt'           -> '2024.08.13'
    """
    # Try zip name first
    match = re.search(r"(\d{4})\.(\d{2})\.(\d{2})", Path(zip_path).name)
    if match:
        return f"{match.group(1)}.{match.group(2)}.{match.group(3)}"

    # Try 8-digit date from first extracted file
    if extracted_files:
        date_str = extract_date_from_filename(extracted_files[0])
        if date_str:
            dt = datetime.strptime(date_str, "%Y%m%d")
            return dt.strftime("%Y.%m.%d")

    return Path(zip_path).stem

# =============================================================================
# SKIP HISTORY ZIPS
# =============================================================================

def is_history_zip(zip_path):
    """
    Skip zip files that are history-only.
    Uncomment this filter in process_year_folder to skip entirely,
    or comment it out to process history zips too.
    """
    fname = Path(zip_path).name.upper()
    return bool(re.search(r"HISTORY|HIST|_H_", fname))

# =============================================================================
# YEAR FOLDER PROCESSING
# =============================================================================

def process_year_folder(year_path, year_clean_path, temp_base):
    """Process all registration zip files in one year folder"""
    year_label = year_path.name
    print(f"\nProcessing: {year_label}")

    zip_files = sorted(year_path.glob("*.zip"))
    if not zip_files:
        print("  No zip files found, skipping.")
        return {}

    # Filter out history zips — remove this filter to re-enable history
    reg_zips  = [z for z in zip_files if not is_history_zip(z)]
    # hist_zips = [z for z in zip_files if is_history_zip(z)]  # uncomment if needed

    print(f"  Found {len(zip_files)} zip files ({len(reg_zips)} registration)")
    year_clean_path.mkdir(parents=True, exist_ok=True)

    results = {}

    for zip_file in reg_zips:
        # Check if already processed
        snapshot_label = get_snapshot_label(zip_file, [])
        existing = list(year_clean_path.glob(f"{snapshot_label}*_registration_clean.csv"))
        if existing:
            print(f"\n  [SKIP] {zip_file.name} — already processed")
            continue

        # Extract
        extracted = extract_zip(zip_file, temp_base)
        if not extracted:
            continue

        # Refine snapshot label now that we have real filenames
        snapshot_label = get_snapshot_label(zip_file, extracted)
        print(f"\n  Snapshot: {snapshot_label} ({len(extracted)} county files)")

        result = combine_county_files(extracted, year_clean_path, snapshot_label)
        results[zip_file.name] = result

        # Clean up extracted files immediately to save disk space
        shutil.rmtree(Path(temp_base) / Path(zip_file).stem, ignore_errors=True)

    return results

# =============================================================================
# MAIN
# =============================================================================

def process_fl_only():
    print("=" * 70)
    print("PROCESSING FL VOTER FILES — REGISTRATION ONLY")
    print("=" * 70)

    if not FL_PATH.exists():
        print(f"ERROR: FL_VoterFiles folder not found at: {FL_PATH}")
        return {}

    if not OUTPUT_PATH.exists():
        print(f"ERROR: Output drive not found at: {OUTPUT_PATH}")
        print(f"Run `ls /Volumes/` to check your new drive's name.")
        return {}

    # Find year folders: FL_VoterFiles_YYYY
    year_folders = sorted([
        f for f in FL_PATH.iterdir()
        if f.is_dir() and re.match(r"^FL_VoterFiles_\d{4}$", f.name)
    ])

    if not year_folders:
        print("No FL year folders found.")
        return {}

    print(f"\nFound {len(year_folders)} year folders:")
    for yf in year_folders:
        zips     = list(yf.glob("*.zip"))
        reg_zips = [z for z in zips if not is_history_zip(z)]
        print(f"  - {yf.name} ({len(reg_zips)} registration zips, {len(zips) - len(reg_zips)} history zips skipped)")

    TEMP_PATH.mkdir(parents=True, exist_ok=True)

    all_results = {}

    for year_folder in year_folders:
        year      = re.search(r"\d{4}$", year_folder.name).group()
        clean_dir = OUTPUT_PATH / "FL_VoterFiles" / year_folder.name / "cleaned_data"
        result    = process_year_folder(year_folder, clean_dir, TEMP_PATH)
        all_results[year] = result

    # Clean up temp
    shutil.rmtree(TEMP_PATH, ignore_errors=True)

    # Summary
    print("\n" + "=" * 70)
    print("FL PROCESSING COMPLETE")
    print("=" * 70)
    for year, year_results in all_results.items():
        print(f"\n  Year: {year}")
        for zip_name, counts in year_results.items():
            for ftype, count in counts.items():
                print(f"    {zip_name} [{ftype}]: {count:,} records")

    return all_results


if __name__ == "__main__":
    process_fl_only()