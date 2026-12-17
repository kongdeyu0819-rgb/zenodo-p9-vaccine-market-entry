P9 replication package - vaccine market entry and procurement prices
=====================================================================
Companion to the manuscript "Entry of Chinese vaccine manufacturers and
procurement prices: a staggered event study using WHO market information,
2005-2025" (submitted to Vaccine).

Contents
  scripts/  14 R and Python scripts; each reported number is produced by one of them.
  results/  29 derived results files (CSV, PNG, TIF, TXT) written by those scripts.
  MANIFEST.txt  SHA-256 checksums for every file in this record.

Data availability (restricted source - NOT redistributed here)
  The WHO MI4A purchase dataset (September 2026 release) is owned by the World
  Health Organization and is distributed under its terms of use. It is NOT
  included in this record. Eligible users may obtain the workbook from the
  WHO MI4A platform (https://www.who.int/publications/m/item/market-information-for-
  medical-products-vaccines-immunization-devices-and-injections-mi4a). No
  patient-level or restricted data are contained in this record.

Re-running
  Set two environment variables before running any script:
    P9_DATA   absolute path to who-mi4a-dataset-sept2026.xlsx
    P9_OUT    directory where results are written
  Example (Windows):
    set P9_DATA=C://data//who-mi4a-dataset-sept2026.xlsx
    set P9_OUT=C://data//out
    Rscript.exe scripts\p9_main_eventstudy.R
  Scripts read the workbook through readxl. On a machine whose locale is not
  UTF-8, pass the data path through the environment variables rather than on
  the command line.

Order of execution
  p9_stage0_explore.R -> p9_stage0_final.R -> p9_diagnostics.R ->
  p9_main_eventstudy.R -> p9_robustness.R -> p9_robustness_fix07.R ->
  p9_subsample_entryyear_sensitivity.R -> p9_descriptives.R ->
  p9_diag_identifying.R -> p9_fig1_300dpi.R
  p9_subsample_entryyear_sensitivity.R is independent and may be run at any point;
  it writes results/subsample_entryyear_sensitivity.csv (the two-row table in
  Supplementary Material S1).
  p9_reference_check.py verifies the 23 citations against Crossref and the
  publishing bodies' pages and requires network access.

Software
  R 4.6.0 with readxl, sandwich and lmtest; Python 3 for p9_reference_check.py.

Notes on two files
  robustness_all.csv is the output of p9_robustness.R merged with
    robustness_07_kw22_fixed.csv (the row written by p9_robustness_fix07.R).
    Reading the two scripts in the order above reproduces it; running
    p9_robustness.R alone writes the 13-row version without that row.
  descriptives_main.csv stores events_distinct_entry_years as the span of entry
    years (2014-2025, i.e. 12), not the number of years with an entry (10),
    which is the quantity the manuscript reports.

Index
  Supplementary Material S1 maps every reported number to its script and results
  file.
