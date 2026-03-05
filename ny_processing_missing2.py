#!/usr/bin/env python3
"""
Process the 2 missing NY voter files with nested paths
"""

import pandas as pd
import numpy as np
from pathlib import Path
import re
from datetime import datetime
import warnings
warnings.filterwarnings('ignore')

BASE_PATH = Path("/Volumes/easystore")
CHUNK_SIZE = 100000

# Column definitions
COLS_45 = [
    "LASTNAME", "FIRSTNAME", "MIDDLENAME", "NAMESUFFIX",
    "RADDNUMBER", "RHALFCODE", "RAPARTMENT", "RPREDIRECTION",
    "RSTREETNAME", "RPOSTDIRECTION", "RCITY", "RZIP5", "RZIP4",
    "MAILADD1", "MAILADD2", "MAILADD3", "MAILADD4",
    "DOB", "GENDER", "ENROLLMENT", "OTHERPARTY",
    "COUNTYCODE", "ED", "LD", "TOWNCITY", "WARD",
    "CD", "SD", "AD",
    "LASTVOTEDDATE", "PREVYEARVOTED", "PREVCOUNTY", "PREVADDRESS", "PREVNAME",
    "COUNTYVRNUMBER", "REGDATE", "VRSOURCE", "IDREQUIRED", "IDMET",
    "STATUS", "REASONCODE", "INACT_DATE", "PURGE_DATE",
    "SBOEID", "VoterHistory"
]

def clean_name(x):
    if pd.isna(x):
        return ""
    x = str(x).strip().upper()
    x = re.sub(r"[^A-Z\s\-']", "", x)
    x = re.sub(r"\s+", " ", x).strip()
    return x if x else np.nan

def standardize_party(x):
    if pd.isna(x):
        return "UNENROLLED"
    x = str(x).strip().upper()
    if x in ["DEM", "DEMOCRATIC"]:
        return "DEM"
    elif x in ["REP", "REPUBLICAN"]:
        return "REP"
    elif x in ["IND", "INDEPENDENCE"]:
        return "IND"
    elif x in ["CON", "CONSERVATIVE"]:
        return "CON"
    elif x in ["WOR", "WORKING FAMILIES"]:
        return "WFP"
    elif x in ["GRE", "GREEN"]:
        return "GRN"
    elif x in ["LIB", "LIBERTARIAN"]:
        return "LIB"
    elif x == "BLANK" or x == "":
        return "UNENROLLED"
    else:
        return "OTH"

def parse_date(x):
    if pd.isna(x) or x == "":
        return pd.NaT
    try:
        return pd.to_datetime(str(x), format='%Y%m%d', errors='coerce')
    except:
        return pd.NaT

def process_chunk(chunk):
    chunk = chunk[chunk['SBOEID'].notna() & (chunk['SBOEID'] != "")]
    if len(chunk) == 0:
        return pd.DataFrame()
    
    chunk['LASTNAME'] = chunk['LASTNAME'].apply(clean_name)
    chunk['FIRSTNAME'] = chunk['FIRSTNAME'].apply(clean_name)
    chunk['MIDDLENAME'] = chunk['MIDDLENAME'].apply(clean_name)
    
    chunk = chunk[
        chunk['LASTNAME'].notna() & (chunk['LASTNAME'] != "") &
        chunk['FIRSTNAME'].notna() & (chunk['FIRSTNAME'] != "")
    ]
    
    if len(chunk) == 0:
        return pd.DataFrame()
    
    chunk['PartyEnrollment'] = chunk['ENROLLMENT'].apply(standardize_party)
    chunk['DOB'] = chunk['DOB'].apply(parse_date)
    chunk['REGDATE'] = chunk['REGDATE'].apply(parse_date)
    chunk['STATUS'] = chunk['STATUS'].fillna("").str.upper().str.strip()
    chunk['IsActive'] = chunk['STATUS'].isin(['A', 'AM', 'AF', 'AP', 'AU'])
    chunk['State'] = 'NY'
    
    return chunk

def process_one_file(file_path, output_path, file_label):
    print(f"\n{'='*70}")
    print(f"Processing: {file_label}")
    print(f"{'='*70}")
    print(f"Input:  {file_path}")
    print(f"Output: {output_path}")
    
    output_path.parent.mkdir(parents=True, exist_ok=True)
    
    total_rows = 0
    total_processed = 0
    first_chunk = True
    
    try:
        chunk_iter = pd.read_csv(
            file_path,
            names=COLS_45,
            header=0,
            encoding='latin-1',
            on_bad_lines='skip',
            chunksize=CHUNK_SIZE,
            low_memory=False,
            dtype=str
        )
        
        for i, chunk in enumerate(chunk_iter):
            total_rows += len(chunk)
            cleaned = process_chunk(chunk)
            
            if len(cleaned) > 0:
                cleaned.to_csv(output_path, mode='w' if first_chunk else 'a',
                              header=first_chunk, index=False)
                total_processed += len(cleaned)
                first_chunk = False
            
            if (i + 1) % 10 == 0:
                print(f"  Processed: {total_rows:,} rows | Kept: {total_processed:,}")
        
        print(f"  ✓ DONE: {total_processed:,} rows saved")
        return total_processed
        
    except Exception as e:
        print(f"  ✗ ERROR: {str(e)}")
        return 0

# File specifications
files_to_process = [
    {
        "input": Path("/Volumes/easystore/NY_VoterFiles/extracted_files/AllNYSVoters_2020.04.13/AllNYSVoters_2020.04.13/AllNYSVoters_20200413/AllNYSVoters_20200413.txt"),
        "output": Path("/Volumes/easystore/NY_VoterFiles/NY_VoterFiles_2020/cleaned_data/AllNYSVoters_2020.04.13_clean.csv"),
        "label": "AllNYSVoters_2020.04.13"
    },
    {
        "input": Path("/Volumes/easystore/NY_VoterFiles/extracted_files/AllNYSVoters_2021.02.16/AllNYSVoters_20210216/AllNYSVoters_20210216.txt"),
        "output": Path("/Volumes/easystore/NY_VoterFiles/NY_VoterFiles_2021/cleaned_data/AllNYSVoters_2021.02.16_clean.csv"),
        "label": "AllNYSVoters_2021.02.16"
    }
]

print("="*70)
print("PROCESSING 2 MISSING NY VOTER FILES")
print("="*70)

total_saved = 0

for file_spec in files_to_process:
    if file_spec["output"].exists():
        print(f"\n[SKIP] {file_spec['label']} - Already processed")
        continue
    
    if not file_spec["input"].exists():
        print(f"\n[ERROR] {file_spec['label']} - Input file not found!")
        print(f"  Looking for: {file_spec['input']}")
        continue
    
    rows = process_one_file(file_spec["input"], file_spec["output"], file_spec["label"])
    total_saved += rows

print(f"\n{'='*70}")
print("COMPLETE!")
print(f"{'='*70}")
print(f"Total rows saved: {total_saved:,}")
print()