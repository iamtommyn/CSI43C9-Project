# ============================================================
# Clean: Linking database (child roster, 39,568 rows / 20,866 children)
#
# Addresses (from diagnostic pass):
#   - 13,474 exact duplicate rows
#   - sex == "Fix" placeholder values
#   - missing sex / location
#   - per-child sex conflicts (needs manual review, not auto-fixed)
#   - per-child location changes (preserved as real history, not "fixed")
#   - inconsistent nickname parsing across first/last name fields
#
# ============================================================

# install.packages(c("readxl", "dplyr", "stringr", "writexl"))
library(readxl)
library(dplyr)
library(stringr)
library(writexl)

file_path <- list.files(pattern = "Linking.*Baylor.*\\.xlsx$", full.names = TRUE)[1]
cat("Using file:", file_path, "\n")

raw_full <- read_excel(file_path, sheet = "Linking database")

# Select by position rather than by original header name, since columns
# 7-45 are entirely blank and the last 3 (years_in_program, current_location,
# risk_status) have no header at all in the source file.
raw <- raw_full %>%
  select(1:6, 46:48) %>%
  rename(
    child_id = 1, first_name = 2, last_name = 3, sex = 4, location = 5, dob = 6,
    years_in_program = 7, current_location = 8, risk_status = 9
  )

cat("Raw rows:", nrow(raw), "| Unique Child IDs:", n_distinct(raw$child_id), "\n\n")

# ------------------------------------------------------------
# STEP 1: Drop exact full-row duplicates
# ------------------------------------------------------------
step1 <- raw %>% distinct()
cat("Step 1 - dropped", nrow(raw) - nrow(step1), "exact duplicate rows. Remaining:", nrow(step1), "\n")

# ------------------------------------------------------------
# STEP 2: Standardize placeholder / invalid sex values
# "Fix" is a literal placeholder, not a valid value -> treat as missing
# ------------------------------------------------------------
step2 <- step1 %>%
  mutate(sex = if_else(sex == "Fix", NA_character_, sex))

n_fix <- sum(step1$sex == "Fix", na.rm = TRUE)
cat("Step 2 - converted", n_fix, "'Fix' placeholder values in sex to NA\n")

# ------------------------------------------------------------
# STEP 3: Standardize nickname parsing
# Some rows split "First (Nickname)" / "LastName" correctly; others put
# the whole "(Nickname)" fragment into last_name by itself, leaving the
# true last name only recoverable from that child's OTHER rows.
# Approach: for each child_id, find the most common non-parenthetical
# last name across their rows and use it to fix rows where last_name
# is ONLY a parenthetical fragment.
# ------------------------------------------------------------
get_canonical_last_name <- function(names_vec) {
  clean <- names_vec[!str_detect(names_vec, "^\\(.*\\)$")]
  if (length(clean) == 0) return(NA_character_)
  names(sort(table(clean), decreasing = TRUE))[1]
}

canonical_names <- step2 %>%
  group_by(child_id) %>%
  summarise(canonical_last_name = get_canonical_last_name(last_name), .groups = "drop")

step3 <- step2 %>%
  left_join(canonical_names, by = "child_id") %>%
  mutate(
    is_bare_parenthetical = str_detect(last_name, "^\\(.*\\)$"),
    nickname = case_when(
      is_bare_parenthetical ~ str_remove_all(last_name, "[()]"),
      str_detect(first_name, "\\(.*\\)") ~ str_extract(first_name, "(?<=\\().*(?=\\))"),
      TRUE ~ NA_character_
    ),
    first_name = str_trim(str_remove(first_name, "\\s*\\(.*\\)")),
    last_name = if_else(is_bare_parenthetical & !is.na(canonical_last_name),
                        canonical_last_name, last_name),
    name_fix_unresolved = is_bare_parenthetical & is.na(canonical_last_name)
  ) %>%
  select(-is_bare_parenthetical, -canonical_last_name)

n_nickname_fixed <- sum(!is.na(step3$nickname))
n_unresolved <- sum(step3$name_fix_unresolved, na.rm = TRUE)
cat("Step 3 - extracted", n_nickname_fixed, "nicknames into their own column;",
    n_unresolved, "rows could not be auto-resolved (no other row for that child to infer last name from)\n")

# ------------------------------------------------------------
# STEP 4: Flag (don't auto-fix) per-child sex conflicts
# A child's sex shouldn't change across rows -- this needs a human call,
# not a silent "most common value wins" fix.
# ------------------------------------------------------------
sex_conflicts <- step3 %>%
  filter(!is.na(sex)) %>%
  group_by(child_id) %>%
  filter(n_distinct(sex) > 1) %>%
  distinct(child_id, sex) %>%
  ungroup()

cat("Step 4 - flagged", n_distinct(sex_conflicts$child_id), "children with conflicting sex values (needs manual review)\n")

# ------------------------------------------------------------
# STEP 5: Flag (preserve, don't collapse) per-child location changes
# Multiple distinct locations per child is expected -- likely real site
# transfers -- so this is documented, not "cleaned away".
# ------------------------------------------------------------
location_changes <- step3 %>%
  filter(!is.na(location)) %>%
  group_by(child_id) %>%
  filter(n_distinct(location) > 1) %>%
  summarise(locations = paste(unique(location), collapse = " -> "), .groups = "drop")

cat("Step 5 - documented", nrow(location_changes), "children with multiple locations across rows (kept as history, not merged)\n\n")

# ------------------------------------------------------------
# OUTPUT
# ------------------------------------------------------------
cleaned <- step3 %>%
  mutate(
    missing_sex = is.na(sex),
    missing_location = is.na(location),
    has_sex_conflict = child_id %in% sex_conflicts$child_id,
    has_multiple_locations = child_id %in% location_changes$child_id
  )

cat("=== Final summary ===\n")
cat("Rows:", nrow(cleaned), "| Unique children:", n_distinct(cleaned$child_id), "\n")
cat("Missing sex:", sum(cleaned$missing_sex), "| Missing location:", sum(cleaned$missing_location), "\n")
cat("Children with sex conflicts:", n_distinct(sex_conflicts$child_id), "\n")
cat("Children with multiple locations:", nrow(location_changes), "\n")
cat("Rows with unresolved nickname/last-name parsing:", n_unresolved, "\n")

write_xlsx(
  list(
    cleaned_data = cleaned,
    sex_conflicts_for_review = sex_conflicts,
    location_history = location_changes
  ),
  path = "Linking_database_CLEANED.xlsx"
)

cat("\nWrote Linking_database_CLEANED.xlsx with 3 tabs:\n")
cat(" - cleaned_data: full cleaned dataset with flag columns\n")
cat(" - sex_conflicts_for_review: children needing a manual sex determination\n")
cat(" - location_history: children who moved sites, for reference\n")
