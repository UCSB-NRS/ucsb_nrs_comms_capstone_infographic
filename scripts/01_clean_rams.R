# =============================================================================
# UCSB NRS | RAMS FY24-25 Use Data — Wrangling
# =============================================================================
# Source: RAMS platform export (FY24-25_RAMS_Use_Numbers_UCSB_NRS_18Jan26.xlsx)
# Workflow: Raw CSV → tidy long-form data
# Author: Sarayu Ramnath 
# Date: 2026-04-03
# =============================================================================


# 0. SETUP --------------------------------------------------------------------
library(tidyverse)
library(janitor)
library(here)
library(readr)


# 1. READ RAW DATA ------------------------------------------------------------
# The raw export is a hierarchical spreadsheet with:
#   - No true header row (rows 0–2 are multi-level labels)
#   - Blocks per reserve (ALL, COPR, CSMR, RMR, SCIR, SEDG, SNARL, VALENTINE)
#   - Within each reserve: sub-blocks by use type (Research, Class, Public Use,
#     Meeting, Housing) followed by visitor-type rows and a SUBTOTAL row
#   - Columns: institution category pairs (Users + User-Days each)

raw <- read_csv(
  "data/FY24-25 RAMS Use Numbers UCSB NRS 18Jan26.xlsx - FY24-25.csv",
  col_names = FALSE,
  show_col_types = FALSE
)

# Quick sanity check
dim(raw)   # expect ~398 rows × 36 cols


# 2. ASSIGN & CLEAN COLUMN NAMES ----------------------------------------------
# Provide descriptive names first, then let janitor::clean_names() standardize
# to snake_case (handles spacing, punctuation, duplicates consistently).
#
# Column layout (0-indexed from the raw file):
#   col 0      = row label (reserve name, use type, visitor type, SUBTOTAL, etc.)
#   cols 1–2   = UC Home              (Users, User-Days)
#   cols 3–4   = UC Other             (Users, User-Days)
#   cols 5–6   = CSU System           (Users, User-Days)
#   cols 7–8   = CA Comm College      (Users, User-Days)
#   cols 9–10  = Other CA College     (Users, User-Days)
#   cols 11–12 = Out of State College (Users, User-Days)
#   cols 13–14 = Int. University      (Users, User-Days)
#   cols 15–16 = K-12 School          (Users, User-Days)
#   cols 17–18 = NGO/Non-Profit       (Users, User-Days)
#   cols 19–20 = Government           (Users, User-Days)
#   cols 21–22 = Business Entity      (Users, User-Days)
#   cols 23–24 = Other                (Users, User-Days)
#   cols 25–26 = Total                (Users, User-Days)
#   cols 27–35 = ancillary / notes (drop)

col_names <- c(
  "label",
  "UC Home Users",              "UC Home UDs",
  "UC Other Users",             "UC Other UDs",
  "CSU Users",                  "CSU UDs",
  "CA Comm College Users",      "CA Comm College UDs",
  "Other CA College Users",     "Other CA College UDs",
  "Out of State College Users", "Out of State College UDs",
  "Int University Users",       "Int University UDs",
  "K12 School Users",           "K12 School UDs",
  "NGO Users",                  "NGO UDs",
  "Government Users",           "Government UDs",
  "Business Users",             "Business UDs",
  "Other Users",                "Other UDs",
  "Total Users",                "Total UDs",
  # ancillary columns — dropped in next step
  "anc_1","anc_2","anc_3","anc_4","anc_5","anc_6","anc_7","anc_8","anc_9"
)

raw <- raw |>
  set_names(col_names) |>
  clean_names() |>              # → uc_home_users, k12_school_uds, etc.
  select(label:total_u_ds)      # drop ancillary cols
# note: clean_names() renders "UDs" as "u_ds"


# 3. TAG EACH ROW WITH ucsb_reserve + use_type --------------------------------
# Strategy: flag rows that are reserve or use-type headers, then use
# fill() to propagate those values downward into every data row below.

RESERVES  <- c("ALL", "COPR", "CSMR", "RMR", "SCIR", "SEDG", "SNARL", "VALENTINE")
USE_TYPES <- c("Research", "Class", "Public Use", "Meeting", "Housing", "Total")

raw_tagged <- raw |>
  mutate(
    ucsb_reserve = if_else(label %in% RESERVES,  label, NA_character_),
    use_type     = if_else(label %in% USE_TYPES, label, NA_character_)
  ) |>
  # Reset use_type to NA at each new reserve boundary before filling,
  # so use_type doesn't bleed across from one reserve into the next
  mutate(use_type = if_else(!is.na(ucsb_reserve), NA_character_, use_type)) |>
  fill(ucsb_reserve, .direction = "down") |>
  fill(use_type,     .direction = "down")


# 4. FILTER TO DATA ROWS ONLY -------------------------------------------------
# Keep rows where:
#   - ucsb_reserve is a known site
#   - label is a recognized visitor type (not a header, SUBTOTAL, or % row)
#   - total_users parses to a number

visitor_types <- c(
  "Faculty",
  "Research Scientist/Post Doc",
  "Research Assistant (non-student/faculty/postdoc)",
  "Graduate Student",
  "Undergraduate Student",
  "K-12 Instructor",
  "K-12 Student",
  "Professional",
  "Other",
  "Docent",
  "Volunteer",
  "Reserve Staff"
)

rams_long <- raw_tagged |>
  filter(
    !is.na(ucsb_reserve),
    label %in% visitor_types
  ) |>
  mutate(across(uc_home_users:total_u_ds, ~ suppressWarnings(as.numeric(.)))) |>
  filter(!is.na(total_users)) |>
  rename(visitor_type = label)


# 5. MUTATE & CLEAN LABELS ----------------------------------------------------

rams_long <- rams_long |>
  mutate(
    
    # 5a. Lowercase reserve code (e.g. "copr", "snarl", "valentine")
    ucsb_reserve = str_to_lower(ucsb_reserve),
    
    # # 5b. # reserve_name lookup — add back before final output
    # reserve_name = case_when(
    #   ucsb_reserve == "all"       ~ "All Reserves",
    #   ucsb_reserve == "copr"      ~ "Coal Oil Point Reserve",
    #   ucsb_reserve == "csmr"      ~ "Carpinteria Salt Marsh Reserve",
    #   ucsb_reserve == "rmr"       ~ "Rancho Marino Reserve",
    #   ucsb_reserve == "scir"      ~ "Santa Cruz Island Reserve",
    #   ucsb_reserve == "sedg"      ~ "Sedgwick Reserve",
    #   ucsb_reserve == "snarl"     ~ "Sierra Nevada Aquatic Research Laboratory",
    #   ucsb_reserve == "valentine" ~ "Valentine Eastern Sierra Reserve",
    #   TRUE                        ~ ucsb_reserve
    # ),
    
    visitor_type_clean = case_when(
      visitor_type == "Research Scientist/Post Doc"                      ~ "research_scientist_post_doc",
      visitor_type == "Research Assistant (non-student/faculty/postdoc)" ~ "research_assistant",
      TRUE                                                                ~ str_to_lower(str_replace_all(visitor_type, "[ -]", "_"))
    ),
    
    education = case_when(
      visitor_type %in% c(
        "Faculty",
        "Research Scientist/Post Doc",
        "Research Assistant (non-student/faculty/postdoc)",
        "Graduate Student",
        "Undergraduate Student"
      )                                                       ~ "higher_education",
      visitor_type %in% c("K-12 Instructor", "K-12 Student") ~ "k_12",
      visitor_type %in% c(
        "Professional", "Docent", "Volunteer", "Other"
      )                                                       ~ "community_outreach",
      visitor_type == "Reserve Staff"                         ~ "reserve_operations",
      TRUE                                                    ~ "other"
    )
  )


# 6. SPLIT INTO SITE-LEVEL vs SYSTEM-LEVEL DATASETS ---------------------------
# Keep "all" rows in a separate object to avoid double-counting when
# summarising across individual sites.

rams_sites  <- rams_long |> filter(ucsb_reserve != "all")
rams_system <- rams_long |> filter(ucsb_reserve == "all")


# Quick check
glimpse(rams_sites)
count(rams_sites, ucsb_reserve, use_type)

#----------------------------------------------------------------------------
# Save datasets to "data" folder
#---------------------------------------------------------------------------

write_csv(rams_long,   "data/rams_fy2425_tidy_all.csv")
write_csv(rams_sites,  "data/rams_fy2425_tidy_sites.csv")
write_csv(rams_system, "data/rams_fy2425_tidy_system.csv")