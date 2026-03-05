#!/usr/bin/env python3
"""
NY Voter File Processor - Python Version
Much more robust CSV handling than R
"""

import pandas as pd
import numpy as np
from pathlib import Path
import re
from datetime import datetime
import warnings
warnings.filterwarnings('ignore')

# Configuration
BASE_PATH = Path("/Volumes/easystore")
EXTRACT_PATH = BASE_PATH / "NY_VoterFiles" / "extracted_files"
CHUNK_SIZE = 100000  # Process 100k rows at a time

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

COLS_47 = [
    "LASTNAME", "FIRSTNAME", "MIDDLENAME", "NAMESUFFIX",
    "RADDNUMBER", "RHALFCODE", "RPREDIRECTION", "RSTREETNAME", "RPOSTDIRECTION",
    "RAPARTMENTTYPE", "RAPARTMENT", "RADDRNONSTD", "RCITY", "RZIP5", "RZIP4",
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
    """Clean name fields"""
    if pd.isna(x):
        return ""
    x = str(x).strip().upper()
    x = re.sub(r"[^A-Z\s\-']", "", x)
    x = re.sub(r"\s+", " ", x).strip()
    return x if x else np.nan

def standardize_party(x):
    """Standardize party codes for NY"""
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
    """Parse YYYYMMDD date format"""
    if pd.isna(x) or x == "":
        return pd.NaT
    try:
        return pd.to_datetime(str(x), format='%Y%m%d', errors='coerce')
    except:
        return pd.NaT

def detect_columns(file_path):
    """Detect if 45 or 47 column layout"""
    with open(file_path, 'r', encoding='latin-1') as f:
        first_line = f.readline()
    
    # Count commas (rough estimate of columns)
    col_count = first_line.count(',') + 1
    
    if col_count >= 46:
        return COLS_47, 47
    else:
        return COLS_45, 45

def process_chunk(chunk, col_count):
    """Process a chunk of data"""
    
    # Filter out bad rows
    chunk = chunk[chunk['SBOEID'].notna() & (chunk['SBOEID'] != "")]
    
    if len(chunk) == 0:
        return pd.DataFrame()
    
    # Clean names
    chunk['LASTNAME'] = chunk['LASTNAME'].apply(clean_name)
    chunk['FIRSTNAME'] = chunk['FIRSTNAME'].apply(clean_name)
    chunk['MIDDLENAME'] = chunk['MIDDLENAME'].apply(clean_name)
    
    # Filter out records with no name
    chunk = chunk[
        chunk['LASTNAME'].notna() & (chunk['LASTNAME'] != "") &
        chunk['FIRSTNAME'].notna() & (chunk['FIRSTNAME'] != "")
    ]
    
    if len(chunk) == 0:
        return pd.DataFrame()
    
    # Standardize party
    chunk['PartyEnrollment'] = chunk['ENROLLMENT'].apply(standardize_party)
    
    # Parse dates
    chunk['DOB'] = chunk['DOB'].apply(parse_date)
    chunk['REGDATE'] = chunk['REGDATE'].apply(parse_date)
    
    # Status
    chunk['STATUS'] = chunk['STATUS'].fillna("").str.upper().str.strip()
    chunk['IsActive'] = chunk['STATUS'].isin(['A', 'AM', 'AF', 'AP', 'AU'])
    
    chunk['State'] = 'NY'
    
    return chunk

def process_one_file(file_path, output_path):
    """Process a single voter file"""
    
    print(f"\n{file_path.name}")
    
    # Detect layout
    columns, col_count = detect_columns(file_path)
    print(f"  Columns: {col_count}")
    
    # Create output directory
    output_path.parent.mkdir(parents=True, exist_ok=True)
    
    # Process in chunks
    total_rows = 0
    total_processed = 0
    first_chunk = True
    
    try:
        # Read in chunks
        chunk_iter = pd.read_csv(
            file_path,
            names=columns,
            header=0,  # Skip first row (has headers)
            encoding='latin-1',  # Handle special characters
            on_bad_lines='skip',  # Skip problematic lines
            chunksize=CHUNK_SIZE,
            low_memory=False,
            dtype=str  # Read everything as string initially
        )
        
        for i, chunk in enumerate(chunk_iter):
            total_rows += len(chunk)
            
            # Process this chunk
            cleaned = process_chunk(chunk, col_count)
            
            if len(cleaned) > 0:
                # Write to output
                cleaned.to_csv(
                    output_path,
                    mode='w' if first_chunk else 'a',
                    header=first_chunk,
                    index=False
                )
                
                total_processed += len(cleaned)
                first_chunk = False
            
            # Progress
            if (i + 1) % 10 == 0:
                print(f"  Processed: {total_rows:,} rows | Kept: {total_processed:,}")
        
        print(f"  DONE: {total_processed:,} rows saved")
        return total_processed
        
    except Exception as e:
        print(f"  ERROR: {str(e)}")
        return 0

def process_all_files():
    """Process all extracted NY voter files"""
    
    print("=" * 70)
    print("PROCESSING NY VOTER FILES (PYTHON)")
    print("=" * 70)
    
    # Find all extracted folders
    month_folders = [f for f in EXTRACT_PATH.iterdir() 
                     if f.is_dir() and f.name.startswith("AllNYSVoters_")]
    
    print(f"\nFound {len(month_folders)} folders\n")
    
    results = {}
    
    for folder in sorted(month_folders):
        folder_name = folder.name
        
        # Extract year from folder name
        match = re.search(r'(\d{4})', folder_name)
        if not match:
            continue
        year = match.group(1)
        
        # Find txt file
        txt_files = list(folder.glob("*.txt"))
        if not txt_files:
            print(f"\n[SKIP] {folder_name} - No txt files")
            continue
        
        data_file = txt_files[0]
        
        # Output path
        output_dir = BASE_PATH / "NY_VoterFiles" / f"NY_VoterFiles_{year}" / "cleaned_data"
        output_file = output_dir / f"{folder_name}_clean.csv"
        
        # Skip if already processed
        if output_file.exists():
            print(f"\n[SKIP] {folder_name} - Already processed")
            continue
        
        # Process
        print(f"\n[PROCESSING] {folder_name}")
        count = process_one_file(data_file, output_file)
        results[folder_name] = count
    
    # Summary
    print("\n" + "=" * 70)
    print("PROCESSING COMPLETE")
    print("=" * 70)
    
    total = sum(results.values())
    print(f"\nTotal files processed: {len(results)}")
    print(f"Total rows saved: {total:,}\n")
    
    return results

if __name__ == "__main__":
    results = process_all_files()