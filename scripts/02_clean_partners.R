# =============================================================================
# UCSB NRS | Public Use — Qualitative Partner & Community Engagement Dataset
# =============================================================================
# Source: RAMS platform export (public_user_groups_fy24-25.csv)
# Workflow: Raw CSV → tidy long-form data
# Author: Sarayu Ramnath 
# Date: 2026-29-04

# NOTE: This dataset was manually compiled from qualitative RAMS public use
# entries exported site-by-site. It cannot be downloaded directly from RAMS
# as a single dataset. Entries were reviewed, categorized, and structured
# by the project team in FY 2024-25. Institution types and visitor counts
# reflect best interpretation of source text; flagged rows should be reviewed
# with Reserve Directors before use in public-facing outputs.
# =============================================================================

# 0. SETUP --------------------------------------------------------------------
library(tidyverse)
library(janitor)
library(dplyr)

# 1. READ SITE-LEVEL CSVs -----------------------------------------------------
# CSV was manually compiled from qualitative RAMS public use entries for
# one reserve site. Entries describe partner visits, community programs, and
# public engagement activities logged under the "Public Use" category in RAMS.
# Columns are consistent across all site files:
#   - ucsb_reserve:    lowercase reserve code (e.g. "copr", "snarl")
#   - institution_type: categorized affiliation of visiting org
#                       (uc, csu, k_12, ngo_non_profit, gov_agency,
#                        tribal_gov, tribal_community, business, individual,
#                        out_of_state_college)
#   - org_name:        name of visiting organization
#   - visit_title:     title of the visit or program as logged in RAMS
#   - owner_affiliation: department or unit of the RAMS entry owner
#   - date:            visit start date (YYYY-MM-DD); date ranges use start date
#   - visitor_type:    one row per visitor type per visit (snake_case)
#   - users:           number of users for that visitor type
#   - user_days:       NA throughout — not captured in qualitative entries
#   - notes:           flags for director review or data quality 

public_user_raw <- read_csv(
  "data/public_user_groups_fy24-25.csv",
  show_col_types = FALSE
)

#2 TIDY DATA ----------------------------------------------------------------

public_user_raw <- public_user_raw %>%
  mutate(
    date = as.Date(date),
    month = format(date, "%m"),
    day   = format(date, "%d"),
    year  = format(date, "%Y")
  )