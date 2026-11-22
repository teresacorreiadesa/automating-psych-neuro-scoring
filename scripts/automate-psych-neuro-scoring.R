# --------------------------------------------------------------------------
#
# Automating standardised scoring of psychological questionnaires
# and neuropsychological batteries
#
# --------------------------------------------------------------------------

# Load libraries
library(tidyverse)
library(readxl)
library(writexl)

# make sure data is clean and tidy:
# - NAs are empty cells,
# - observations are rows,
# - columns are variables,
# - variables that are supposed to be numeric have no text/strings
# (check, e.g., CBCL_Item113)

# 'toggle' all instances of "na.rm = FALSE" to "na.rm = TRUE", to have all
# scores computed despite any NAs in items

# --- Clean data helper ---
remove_empty_observations <- function(df, column) {
  df |>
    drop_na({{ column }})
}

# Read raw data
data_cprs <- read_excel(file.choose(), range = "CPRS-R-S!A1:AG296")
data_cbcl <- read_excel(file.choose(), range = "CBCL!A1:DU138")
data_brief <- read_excel(file.choose(), range = "BRIEF!A1:CM124")
data_erc <- read_excel(file.choose(), range = "ERC!A1:AC125")
# data_banc <- read_excel(file.choose(), range = "BANC!C1:O145")
# data_wisc <- read_excel(file.choose(), range = "WISC!C1:L141")
# data_nepsy <- read_excel(file.choose(), range = "NEPSY!C1:AF142")

# Filter out empty observations
data_cprs <- remove_empty_observations(data_cprs, ID)
data_cbcl <- remove_empty_observations(data_cbcl, ID)
data_brief <- remove_empty_observations(data_brief, ID)
data_erc <- remove_empty_observations(data_erc, ID)
# data_banc <- remove_empty_observations(data_banc, ID)
# data_wisc <- remove_empty_observations(data_wisc, ID)
# data_nepsy <- remove_empty_observations(data_nepsy, ID)

# --- Standardize demographic helper columns ---
clean_sex <- function(x) {
  case_when(
    str_detect(
      as.character(x),
      regex("^(f|2|mulher|rapariga)", ignore_case = TRUE)
    ) ~ "Female",
    str_detect(
      as.character(x),
      regex("^(m|1|homem|rapaz)", ignore_case = TRUE)
    ) ~ "Male",
    TRUE ~ NA_character_
  )
}

data_cprs <- data_cprs |>
  mutate(sex_clean = clean_sex(SEX))

data_cbcl <- data_cbcl |>
  mutate(
    sex_clean = clean_sex(SEX),
    age_group = case_when(
      AGEyears >= 6 & AGEyears <= 11 ~ "6-11",
      AGEyears >= 12 & AGEyears <= 18 ~ "12-18",
      TRUE ~ NA_character_
    )
  )

# ==========================================================================
# 1. CPRS-R-S Scoring
# ==========================================================================

# --- 1.1 Calculate Raw Scores ---
data_cprs <- data_cprs |>
  mutate(
    # Oppositional (Items 2, 11, 16, 20, 24)
    CPRS_Oppositional_raw = CPRS_Item2 +
      CPRS_Item11 +
      CPRS_Item16 +
      CPRS_Item20 +
      CPRS_Item24,

    # Cognitive Problems / Inattention (Items 3, 8, 12, 17, 21)
    CPRS_Cognitive_Problems_or_Inattention_raw = CPRS_Item3 +
      CPRS_Item8 +
      CPRS_Item12 +
      CPRS_Item17 +
      CPRS_Item21,

    # Hyperactivity (Items 4, 9, 14, 18, 22, 25, 26)
    CPRS_Hyperactivity_raw = CPRS_Item4 +
      CPRS_Item9 +
      CPRS_Item14 +
      CPRS_Item18 +
      CPRS_Item22 +
      CPRS_Item25 +
      CPRS_Item26,

    # ADHD Index (Items 1, 5, 7, 10, 13, 15, 17, 19, 21, 23, 25, 27)
    CPRS_ADHD_Index_raw = CPRS_Item1 +
      CPRS_Item5 +
      CPRS_Item7 +
      CPRS_Item10 +
      CPRS_Item13 +
      CPRS_Item15 +
      CPRS_Item17 +
      CPRS_Item19 +
      CPRS_Item21 +
      CPRS_Item23 +
      CPRS_Item25 +
      CPRS_Item27
  )

# --- 1.2 Read CPRS Norms & Define Lookup Helper ---
cprs_norms <- read_csv(
  "lookup-tables/cprs_lookup_norms.csv",
  show_col_types = FALSE
)

lookup_cprs_t <- function(raw, scale_name, sex_val) {
  if (is.na(raw) || is.na(sex_val)) {
    return(NA_real_)
  }

  res <- cprs_norms |>
    filter(scale == scale_name, sex == sex_val, raw_score == raw) |>
    pull(t_score)

  if (length(res) == 0) {
    if (raw > 20) return(90) else return(38)
  }
  return(res[1])
}

# --- 1.3 Map T-Scores ---
data_cprs <- data_cprs |>
  rowwise() |>
  mutate(
    CPRS_Oppositional_T = NA_real_,
    CPRS_Cognitive_Problems_or_Inattention_T = lookup_cprs_t(
      CPRS_Cognitive_Problems_or_Inattention_raw,
      "Cognitive_Problems_or_Inattention",
      sex_clean
    ),
    CPRS_Hyperactivity_T = lookup_cprs_t(
      CPRS_Hyperactivity_raw,
      "Hyperactivity",
      sex_clean
    ),
    CPRS_ADHD_Index_T = lookup_cprs_t(
      CPRS_ADHD_Index_raw,
      "ADHD_Index",
      sex_clean
    )
  ) |>
  ungroup()

# --- 1.4 Categorise CPRS T-Scores ---
categorise_cprs_t <- function(score) {
  case_when(
    score < 55.5 ~ "Normative",
    score < 60.5 ~ "Borderline",
    score >= 60.5 ~ "Atypical",
    TRUE ~ NA_character_
  )
}

data_cprs <- data_cprs |>
  mutate(
    across(
      c(
        CPRS_Cognitive_Problems_or_Inattention_T,
        CPRS_Hyperactivity_T,
        CPRS_ADHD_Index_T
      ),
      categorise_cprs_t,
      .names = "{.col}_cat"
    )
  )

glimpse(data_cprs |> select(ID, SEX, AGEyears, starts_with("CPRS_")))


# ==========================================================================
# 2. CBCL 6-18 Scoring
# ==========================================================================

# in item 113, set NA to 0, where observations are not NA
data_cbcl <- data_cbcl |>
  mutate(
    CBCL_Item113 = if_else(
      is.na(CBCL_Item113) & !is.na(CBCL_Item112),
      0,
      CBCL_Item113
    )
  )
# # or
# data_cbcl <- data_cbcl |>
#   mutate(CBCL_Item113 = case_when(
#     is.na(CBCL_Item113) & !is.na(CBCL_Item112) ~ 0,
#     .default = CBCL_Item113
#   ))

# --- 2.1 Calculate Raw Scores for CBCL ---
data_cbcl <- data_cbcl |>
  rowwise() |>
  mutate(
    # I. Anxious/Depressed
    CBCL_Anxious_Depressed_raw = sum(
      c_across(c(
        CBCL_Item14,
        CBCL_Item29,
        CBCL_Item30,
        CBCL_Item31,
        CBCL_Item32,
        CBCL_Item33,
        CBCL_Item35,
        CBCL_Item45,
        CBCL_Item50,
        CBCL_Item52,
        CBCL_Item64,
        CBCL_Item84,
        CBCL_Item105
      )),
      na.rm = FALSE
    ),

    # II. Withdrawn/Depressed
    CBCL_Withdrawn_Depressed_raw = sum(
      c_across(c(
        CBCL_Item5,
        CBCL_Item42,
        CBCL_Item58,
        CBCL_Item62,
        CBCL_Item68,
        CBCL_Item95,
        CBCL_Item96,
        CBCL_Item104
      )),
      na.rm = FALSE
    ),

    # III. Somatic Complaints
    CBCL_Somatic_Complaints_raw = sum(
      c_across(c(
        CBCL_Item47,
        CBCL_Item49,
        CBCL_Item51,
        CBCL_Item54,
        CBCL_Item56a,
        CBCL_Item56b,
        CBCL_Item56c,
        CBCL_Item56d,
        CBCL_Item56e,
        CBCL_Item56f,
        CBCL_Item56g
      )),
      na.rm = FALSE
    ),

    # IV. Social Problems
    CBCL_Social_Problems_raw = sum(
      c_across(c(
        CBCL_Item11,
        CBCL_Item12,
        CBCL_Item25,
        CBCL_Item27,
        CBCL_Item34,
        CBCL_Item36,
        CBCL_Item38,
        CBCL_Item48,
        CBCL_Item62,
        CBCL_Item64,
        CBCL_Item79
      )),
      na.rm = FALSE
    ),

    # V. Thought Problems
    CBCL_Thought_Problems_raw = sum(
      c_across(c(
        CBCL_Item9,
        CBCL_Item18,
        CBCL_Item40,
        CBCL_Item46,
        CBCL_Item58,
        CBCL_Item59,
        CBCL_Item60,
        CBCL_Item66,
        CBCL_Item70,
        CBCL_Item76,
        CBCL_Item83,
        CBCL_Item84,
        CBCL_Item85,
        CBCL_Item92,
        CBCL_Item100
      )),
      na.rm = FALSE
    ),

    # VI. Attention Problems
    CBCL_Attention_Problems_raw = sum(
      c_across(c(
        CBCL_Item1,
        CBCL_Item4,
        CBCL_Item8,
        CBCL_Item10,
        CBCL_Item13,
        CBCL_Item17,
        CBCL_Item41,
        CBCL_Item61,
        CBCL_Item78,
        CBCL_Item80
      )),
      na.rm = FALSE
    ),

    # VII. Rule-Breaking Behaviour
    CBCL_Rule_Breaking_Behaviour_raw = sum(
      c_across(c(
        CBCL_Item2,
        CBCL_Item26,
        CBCL_Item28,
        CBCL_Item39,
        CBCL_Item43,
        CBCL_Item63,
        CBCL_Item67,
        CBCL_Item72,
        CBCL_Item73,
        CBCL_Item81,
        CBCL_Item82,
        CBCL_Item90,
        CBCL_Item96,
        CBCL_Item99,
        CBCL_Item101,
        CBCL_Item105,
        CBCL_Item106
      )),
      na.rm = FALSE
    ),

    # VIII. Aggressive Behaviour
    CBCL_Aggressive_Behaviour_raw = sum(
      c_across(c(
        CBCL_Item3,
        CBCL_Item16,
        CBCL_Item19,
        CBCL_Item20,
        CBCL_Item21,
        CBCL_Item22,
        CBCL_Item23,
        CBCL_Item37,
        CBCL_Item57,
        CBCL_Item68,
        CBCL_Item86,
        CBCL_Item87,
        CBCL_Item88,
        CBCL_Item89,
        CBCL_Item94,
        CBCL_Item95,
        CBCL_Item97,
        CBCL_Item104
      )),
      na.rm = FALSE
    ),

    # IX. Other Problems
    CBCL_Other_problems_raw = sum(
      c_across(c(
        CBCL_Item6,
        CBCL_Item7,
        CBCL_Item15,
        CBCL_Item24,
        CBCL_Item44,
        CBCL_Item53,
        CBCL_Item55,
        CBCL_Item56h,
        CBCL_Item74,
        CBCL_Item77,
        CBCL_Item93,
        CBCL_Item98,
        CBCL_Item107,
        CBCL_Item108,
        CBCL_Item109,
        CBCL_Item110,
        CBCL_Item113
      )),
      na.rm = FALSE
    ),

    # Broad-band Scales
    CBCL_Internalising_Problems_raw = CBCL_Anxious_Depressed_raw +
      CBCL_Withdrawn_Depressed_raw +
      CBCL_Somatic_Complaints_raw,

    CBCL_Externalising_Problems_raw = CBCL_Rule_Breaking_Behaviour_raw +
      CBCL_Aggressive_Behaviour_raw,

    CBCL_c_Other_problems_raw = CBCL_Social_Problems_raw +
      CBCL_Thought_Problems_raw +
      CBCL_Attention_Problems_raw +
      CBCL_Other_problems_raw,

    CBCL_Total_Problems_raw = CBCL_Internalising_Problems_raw +
      CBCL_Externalising_Problems_raw +
      CBCL_c_Other_problems_raw
  ) |>
  ungroup()

# --- 2.2 Read CBCL Norms & Define Lookup Helper ---
cbcl_norms <- read_csv(
  "lookup-tables/cbcl_lookup_norms.csv",
  show_col_types = FALSE
)

lookup_cbcl_t <- function(raw, scale_name, sex_val, age_grp) {
  if (is.na(raw) || is.na(sex_val) || is.na(age_grp)) {
    return(NA_real_)
  }

  res <- cbcl_norms |>
    filter(
      scale == scale_name,
      sex == sex_val,
      age_group == age_grp,
      raw_score == raw
    ) |>
    pull(t_score)

  if (length(res) == 0) {
    if (raw > 40) return(100) else return(30)
  }
  return(res[1])
}

# --- 2.3 Map T-Scores ---
data_cbcl <- data_cbcl |>
  rowwise() |>
  mutate(
    CBCL_Anxious_Depressed_T = lookup_cbcl_t(
      CBCL_Anxious_Depressed_raw,
      "Anxious_Depressed",
      sex_clean,
      age_group
    ),
    CBCL_Withdrawn_Depressed_T = lookup_cbcl_t(
      CBCL_Withdrawn_Depressed_raw,
      "Withdrawn_Depressed",
      sex_clean,
      age_group
    ),
    CBCL_Somatic_Complaints_T = lookup_cbcl_t(
      CBCL_Somatic_Complaints_raw,
      "Somatic_Complaints",
      sex_clean,
      age_group
    ),
    CBCL_Social_Problems_T = lookup_cbcl_t(
      CBCL_Social_Problems_raw,
      "Social_Problems",
      sex_clean,
      age_group
    ),
    CBCL_Thought_Problems_T = lookup_cbcl_t(
      CBCL_Thought_Problems_raw,
      "Thought_Problems",
      sex_clean,
      age_group
    ),
    CBCL_Attention_Problems_T = lookup_cbcl_t(
      CBCL_Attention_Problems_raw,
      "Attention_Problems",
      sex_clean,
      age_group
    ),
    CBCL_Rule_Breaking_Behaviour_T = lookup_cbcl_t(
      CBCL_Rule_Breaking_Behaviour_raw,
      "Rule_Breaking_Behaviour",
      sex_clean,
      age_group
    ),
    CBCL_Aggressive_Behaviour_T = lookup_cbcl_t(
      CBCL_Aggressive_Behaviour_raw,
      "Aggressive_Behaviour",
      sex_clean,
      age_group
    ),
    CBCL_Internalising_Problems_T = lookup_cbcl_t(
      CBCL_Internalising_Problems_raw,
      "Internalising_Problems",
      sex_clean,
      age_group
    ),
    CBCL_Externalising_Problems_T = lookup_cbcl_t(
      CBCL_Externalising_Problems_raw,
      "Externalising_Problems",
      sex_clean,
      age_group
    ),
    CBCL_Total_Problems_T = lookup_cbcl_t(
      CBCL_Total_Problems_raw,
      "Total_Problems",
      sex_clean,
      age_group
    )
  ) |>
  ungroup()

# --- 2.4 Categorise CBCL T-Scores (Official ASEBA Cutoffs) ---
categorise_cbcl_syndrome <- function(score) {
  case_when(
    score < 65 ~ "Normative",
    score <= 69 ~ "Borderline",
    score >= 70 ~ "Clinical",
    TRUE ~ NA_character_
  )
}

categorise_cbcl_broadband <- function(score) {
  case_when(
    score < 60 ~ "Normative",
    score <= 63 ~ "Borderline",
    score >= 64 ~ "Clinical",
    TRUE ~ NA_character_
  )
}

data_cbcl <- data_cbcl |>
  mutate(
    # Syndromes: Borderline 65-69, Clinical >= 70
    across(
      c(
        CBCL_Anxious_Depressed_T,
        CBCL_Withdrawn_Depressed_T,
        CBCL_Somatic_Complaints_T,
        CBCL_Social_Problems_T,
        CBCL_Thought_Problems_T,
        CBCL_Attention_Problems_T,
        CBCL_Rule_Breaking_Behaviour_T,
        CBCL_Aggressive_Behaviour_T
      ),
      categorise_cbcl_syndrome,
      .names = "{.col}_cat"
    ),
    # Broad-band & Total: Borderline 60-63, Clinical >= 64
    across(
      c(
        CBCL_Internalising_Problems_T,
        CBCL_Externalising_Problems_T,
        CBCL_Total_Problems_T
      ),
      categorise_cbcl_broadband,
      .names = "{.col}_cat"
    )
  )

# Inspect scored data
glimpse(
  data_cbcl |>
    select(
      ID,
      SEX,
      AGEyears,
      starts_with("CBCL_") & ends_with(c("_raw", "_T", "_cat"))
    )
)

# ==========================================================================
# 3. BRIEF-P Scoring
# ==========================================================================

# --- 3.1 Calculate BRIEF raw scores ---

data_brief <- data_brief |>
  rowwise() |>
  mutate(
    BRIEF_Inhibit_raw = sum(
      c_across(c(
        BRIEF_Item38,
        BRIEF_Item41,
        BRIEF_Item43,
        BRIEF_Item44,
        BRIEF_Item49,
        BRIEF_Item54,
        BRIEF_Item55,
        BRIEF_Item56,
        BRIEF_Item59,
        BRIEF_Item65
      )),
      na.rm = FALSE
    ),
    BRIEF_Shift_raw = sum(
      c_across(c(
        BRIEF_Item5,
        BRIEF_Item6,
        BRIEF_Item8,
        BRIEF_Item12,
        BRIEF_Item13,
        BRIEF_Item23,
        BRIEF_Item30,
        BRIEF_Item39
      )),
      na.rm = FALSE
    ),
    BRIEF_Emotional_Control_raw = sum(
      c_across(c(
        BRIEF_Item1,
        BRIEF_Item7,
        BRIEF_Item20,
        BRIEF_Item25,
        BRIEF_Item26,
        BRIEF_Item45,
        BRIEF_Item50,
        BRIEF_Item62,
        BRIEF_Item64,
        BRIEF_Item70
      )),
      na.rm = FALSE
    ),
    BRIEF_Initiate_raw = sum(
      c_across(c(
        BRIEF_Item3,
        BRIEF_Item10,
        BRIEF_Item16,
        BRIEF_Item47,
        BRIEF_Item48,
        BRIEF_Item61,
        BRIEF_Item66,
        BRIEF_Item71
      )),
      na.rm = FALSE
    ),
    BRIEF_Working_Memory_raw = sum(
      c_across(c(
        BRIEF_Item2,
        BRIEF_Item19,
        BRIEF_Item17,
        BRIEF_Item19,
        BRIEF_Item24,
        BRIEF_Item27,
        BRIEF_Item32,
        BRIEF_Item33,
        BRIEF_Item37,
        BRIEF_Item57
      )),
      na.rm = FALSE
    ),
    BRIEF_Plan_Organise_raw = sum(
      c_across(c(
        BRIEF_Item11,
        BRIEF_Item15,
        BRIEF_Item18,
        BRIEF_Item22,
        BRIEF_Item28,
        BRIEF_Item35,
        BRIEF_Item36,
        BRIEF_Item40,
        BRIEF_Item46,
        BRIEF_Item51,
        BRIEF_Item53,
        BRIEF_Item58
      )),
      na.rm = FALSE
    ),
    BRIEF_Organisation_of_Materials_raw = sum(
      c_across(c(
        BRIEF_Item4,
        BRIEF_Item29,
        BRIEF_Item67,
        BRIEF_Item68,
        BRIEF_Item69,
        BRIEF_Item72
      )),
      na.rm = FALSE
    ),
    BRIEF_Monitor_raw = sum(
      c_across(c(
        BRIEF_Item14,
        BRIEF_Item21,
        BRIEF_Item31,
        BRIEF_Item34,
        BRIEF_Item42,
        BRIEF_Item52,
        BRIEF_Item60,
        BRIEF_Item63
      )),
      na.rm = FALSE
    ),

    # Broad indexes
    BRIEF_Behaviour_Regulation_Index_raw = BRIEF_Inhibit_raw +
      BRIEF_Shift_raw +
      BRIEF_Emotional_Control_raw,

    BRIEF_Metacognition_Index_raw = BRIEF_Initiate_raw +
      BRIEF_Working_Memory_raw +
      BRIEF_Plan_Organise_raw +
      BRIEF_Organisation_of_Materials_raw +
      BRIEF_Monitor_raw,

    BRIEF_Global_Executive_Composite_raw = BRIEF_Behaviour_Regulation_Index_raw +
      BRIEF_Metacognition_Index_raw
  ) |>
  ungroup()

# Inspect scored data
glimpse(
  data_brief |>
    select(
      ID,
      starts_with("BRIEF_") & ends_with("_raw")
    )
)

# ==========================================================================
# 4. ERC Scoring
# ==========================================================================

# To reverse code a numeric item in R, subtract the original score from the
# sum of the scale's minimum and maximum possible values: (min + max) - score.
# For a standard 1-to-4 Likert scale, this simplifies to 5 - score

data_erc <- data_erc |>
  mutate(across(
    .cols = c(
      ERC_Item2,
      ERC_Item4,
      ERC_Item5,
      ERC_Item6,
      ERC_Item8,
      ERC_Item9,
      ERC_Item10,
      ERC_Item11,
      ERC_Item13,
      ERC_Item14,
      ERC_Item16,
      ERC_Item17,
      ERC_Item18,
      ERC_Item19,
      ERC_Item20,
      ERC_Item22,
      ERC_Item24
    ),
    .fns = ~ 5 - .x,
    .names = "{.col}_rev"
  ))

data_erc <- data_erc |>
  rowwise() |>
  mutate(
    ERC_Lability_Negativity_raw = sum(
      c_across(c(
        ERC_Item2,
        ERC_Item6,
        ERC_Item8,
        ERC_Item10,
        ERC_Item13,
        ERC_Item14,
        ERC_Item17,
        ERC_Item19,
        ERC_Item20,
        ERC_Item22,
        ERC_Item24,
        ERC_Item4_rev,
        ERC_Item5_rev,
        ERC_Item9_rev,
        ERC_Item11_rev
      )),
      na.rm = FALSE
    ),
    ERC_Emotion_Regulation_raw = sum(
      c_across(c(
        ERC_Item1,
        ERC_Item3,
        ERC_Item7,
        ERC_Item15,
        ERC_Item21,
        ERC_Item23,
        ERC_Item16_rev,
        ERC_Item18_rev
      )),
      na.rm = FALSE
    ),
    ERC_Total_raw = sum(
      c_across(c(
        ERC_Item1,
        ERC_Item3,
        ERC_Item4,
        ERC_Item5,
        ERC_Item7,
        ERC_Item9,
        ERC_Item11,
        ERC_Item15,
        ERC_Item21,
        ERC_Item23,
        ERC_Item2_rev,
        ERC_Item6_rev,
        ERC_Item8_rev,
        ERC_Item10_rev,
        ERC_Item13_rev,
        ERC_Item14_rev,
        ERC_Item16_rev,
        ERC_Item17_rev,
        ERC_Item18_rev,
        ERC_Item19_rev,
        ERC_Item20_rev,
        ERC_Item22_rev,
        ERC_Item24_rev
      ))
    )
  )

glimpse(
  data_erc |>
    select(
      ID,
      starts_with("ERC_") & ends_with("_raw")
    )
)

# ==========================================================================
# 5. BANC Scoring
# ==========================================================================

# ==========================================================================
# 6. WISC Scoring
# ==========================================================================

# ==========================================================================
# 7. NEPSY Scoring
# ==========================================================================

# ==========================================================================
# 8. WRITE EVERYTHING TO EXCEL FILE
# ==========================================================================

data <- list(
  cprs = data_cprs,
  cbcl = data_cbcl,
  brief = data_brief,
  erc = data_erc,
  banc = data_banc,
  wisc = data_wisc,
  nepsy = data_nepsy
)

write_xlsx(data, "psych_scoring.xlsx")
