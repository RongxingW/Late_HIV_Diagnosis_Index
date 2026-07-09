# PHN_lookups.R -----------------------------------------------------------
# Fixed PHN reference tables (code / name / state / number).
# These do not depend on the data, so they live here and are shared by the
# stacked-bar chunk, the mapping chunks, and anywhere else that needs them.
#
# Usage in the main script (Initialise chunk):
#   source(file.path(Rcode, "PHN_lookups.R"))
#   lk <- get_phn_lookups()
#
# Requires: tibble (for enframe / tribble)

get_phn_lookups <- function() {
  
  # --- code -> state ------------------------------------------------------
  phn_to_state <- list(
    "PHN108" = "NSW", "PHN110" = "NSW", "PHN107" = "NSW", "PHN103" = "NSW",
    "PHN109" = "NSW", "PHN105" = "NSW", "PHN104" = "NSW", "PHN106" = "NSW",
    "PHN101" = "NSW", "PHN102" = "NSW",
    "PHN202" = "VIC", "PHN204" = "VIC", "PHN203" = "VIC", "PHN201" = "VIC",
    "PHN206" = "VIC", "PHN205" = "VIC",
    "PHN302" = "QLD", "PHN304" = "QLD", "PHN307" = "QLD", "PHN305" = "QLD",
    "PHN306" = "QLD", "PHN303" = "QLD", "PHN301" = "QLD",
    "PHN402" = "SA",  "PHN401" = "SA",
    "PHN503" = "WA",  "PHN502" = "WA",  "PHN501" = "WA",
    "PHN601" = "TAS",
    "PHN801" = "ACT",
    "PHN701" = "NT"
  )
  
  # --- code -> full name --------------------------------------------------
  phn_to_name <- list(
    "PHN108" = "Hunter New England and Central Coast",
    "PHN110" = "Murrumbidgee",
    "PHN107" = "Western NSW",
    "PHN103" = "Western Sydney",
    "PHN109" = "North Coast",
    "PHN105" = "South Western Sydney",
    "PHN104" = "Nepean Blue Mountains",
    "PHN106" = "South Eastern NSW",
    "PHN101" = "Central and Eastern Sydney",
    "PHN102" = "Northern Sydney",
    "PHN202" = "Eastern Melbourne",
    "PHN204" = "Gippsland",
    "PHN203" = "South Eastern Melbourne",
    "PHN201" = "North Western Melbourne",
    "PHN206" = "Western Victoria",
    "PHN205" = "Murray",
    "PHN302" = "Brisbane South",
    "PHN304" = "Darling Downs and West Moreton",
    "PHN307" = "Northern Queensland",
    "PHN305" = "Western Queensland",
    "PHN306" = "Central Queensland, Wide Bay, Sunshine Coast",
    "PHN303" = "Gold Coast",
    "PHN301" = "Brisbane North",
    "PHN402" = "Country SA",
    "PHN401" = "Adelaide",
    "PHN503" = "Country WA",
    "PHN502" = "Perth South",
    "PHN501" = "Perth North",
    "PHN601" = "Tasmania",
    "PHN801" = "Australian Capital Territory",
    "PHN701" = "Northern Territory"
  )
  
  # --- number -> name -> state (used by the basic-PHN-info map) -----------
  phn_number_key <- tibble::tribble(
    ~phn_no, ~PHN_NAME, ~state,
    1,  "Central and Eastern Sydney", "New South Wales",
    2,  "Northern Sydney",            "New South Wales",
    3,  "Western Sydney",             "New South Wales",
    4,  "Nepean Blue Mountains",      "New South Wales",
    5,  "South Western Sydney",       "New South Wales",
    6,  "South Eastern NSW",          "New South Wales",
    7,  "Western NSW",                "New South Wales",
    8,  "Hunter New England and Central Coast", "New South Wales",
    9,  "North Coast",                "New South Wales",
    10, "Murrumbidgee",               "New South Wales",
    11, "North Western Melbourne",    "Victoria",
    12, "Eastern Melbourne",          "Victoria",
    13, "South Eastern Melbourne",    "Victoria",
    14, "Gippsland",                  "Victoria",
    15, "Murray",                     "Victoria",
    16, "Western Victoria",           "Victoria",
    17, "Brisbane North",             "Queensland",
    18, "Brisbane South",             "Queensland",
    19, "Gold Coast",                 "Queensland",
    20, "Darling Downs and West Moreton", "Queensland",
    21, "Western Queensland",         "Queensland",
    22, "Central Queensland, Wide Bay, Sunshine Coast", "Queensland",
    23, "Northern Queensland",        "Queensland",
    24, "Adelaide",                   "South Australia",
    25, "Country SA",                 "South Australia",
    26, "Perth North",                "Western Australia",
    27, "Perth South",                "Western Australia",
    28, "Country WA",                 "Western Australia",
    29, "Tasmania",                   "Tasmania",
    30, "Northern Territory",         "Northern Territory",
    31, "Australian Capital Territory","Australian Capital Territory"
  )
  
  list(
    phn_to_state   = phn_to_state,
    phn_to_name    = phn_to_name,
    phn_number_key = phn_number_key,
    state_lookup   = tibble::enframe(unlist(phn_to_state, use.names = FALSE),
                                     name = "phn_code", value = "state"),
    name_lookup    = tibble::enframe(unlist(phn_to_name,  use.names = FALSE),
                                     name = "phn_code", value = "phn_name"),
    state_order    = c("NSW", "VIC", "QLD", "SA", "WA", "TAS", "NT", "ACT")
  )
}