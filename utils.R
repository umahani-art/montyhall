# ============================================================
# utils.R
# Helper functions for ASU Salary Final Project
# ============================================================

# ------------------------------------------------------------
# 1) Convert Salary column to numeric (creates: salary_num)
# ------------------------------------------------------------
fix_salary <- function(d, salary_var = "Salary") {

  salary_values <- as.character(d[[salary_var]])

  # Remove dollar signs and commas (e.g., "$35,090.00" -> "35090.00")
  salary_values <- gsub("[$,]", "", salary_values)

  # Convert to numeric (suppress warnings for weird values)
  d$salary_num <- suppressWarnings(as.numeric(salary_values))

  return(d)
}


# ------------------------------------------------------------
# 2) Extract first name from full name
# Handles:
#   - "LAST, First Middle"
#   - "First Middle Last"
#   - extra spaces
# ------------------------------------------------------------
get_first_name <- function(full_name) {

  if (is.na(full_name) || !nzchar(full_name)) {
    return(NA_character_)
  }

  name_clean <- trimws(as.character(full_name))

  # If format is "LAST, First ..."
  if (grepl(",", name_clean, fixed = TRUE)) {
    parts <- strsplit(name_clean, ",", fixed = TRUE)[[1]]
    first_part <- if (length(parts) >= 2) trimws(parts[2]) else name_clean
  } else {
    first_part <- name_clean
  }

  # Split by whitespace and take the first token
  tokens <- strsplit(first_part, "\\s+")[[1]]
  if (length(tokens) == 0) return(NA_character_)

  first_name <- tokens[1]

  # Keep only letters, apostrophes, and hyphen
  # Hyphen is placed at the end inside [] to avoid regex "range" errors.
  first_name <- gsub("[^A-Za-z'’-]+", "", first_name)

  if (!nzchar(first_name)) return(NA_character_)

  return(first_name)
}


# ------------------------------------------------------------
# 3) Add gender based on first name (creates: first_name, gender)
# Uses gender prediction package if available.
# ------------------------------------------------------------
add_gender <- function(d, name_var = "Full.Name") {

  # Extract first names
  first_names <- vapply(d[[name_var]], get_first_name, character(1))
  d$first_name <- first_names

  unique_names <- unique(na.omit(first_names))

  if (length(unique_names) == 0) {
    d$gender <- "uncoded"
    return(d)
  }

  # Robust: work with either package 'gender' or 'Gender' (whichever exists)
  gender_fun <- NULL
  if (requireNamespace("gender", quietly = TRUE)) {
    gender_fun <- getExportedValue("gender", "gender")
  } else if (requireNamespace("Gender", quietly = TRUE)) {
    gender_fun <- getExportedValue("Gender", "gender")
  } else {
    # If neither exists, mark all as uncoded (so your report still knits)
    d$gender <- "uncoded"
    return(d)
  }

  gender_data <- gender_fun(unique_names, method = "ssa")

  if (is.null(gender_data) || nrow(gender_data) == 0) {
    d$gender <- "uncoded"
    return(d)
  }

  # Keep one row per name and join back
  gender_clean <- dplyr::as_tibble(gender_data) |>
    dplyr::group_by(name) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::transmute(first_name = name, gender = gender)

  d <- dplyr::left_join(d, gender_clean, by = "first_name")
  d$gender[is.na(d$gender)] <- "uncoded"

  return(d)
}


# ------------------------------------------------------------
# 4) Standardize faculty titles (creates: title)
# ------------------------------------------------------------
add_titles <- function(d, job_var = "Job.Description") {

  job_text <- as.character(d[[job_var]])
  title <- rep("Other", length(job_text))

  title[grepl("\\bAsst\\s+Professor\\b", job_text, ignore.case = TRUE)]  <- "Assistant Professor"
  title[grepl("\\bAssoc\\s+Professor\\b", job_text, ignore.case = TRUE)] <- "Associate Professor"
  title[grepl("\\bProfessor\\b", job_text, ignore.case = TRUE)]          <- "Full Professor"

  d$title <- title
  return(d)
}


# ------------------------------------------------------------
# 5) Convert salaries to full-time (creates: salary_ft)
# ------------------------------------------------------------
add_full_time_salary <- function(d, salary_num_var = "salary_num", fte_var = "FTE") {

  fte <- suppressWarnings(as.numeric(d[[fte_var]]))

  # If FTE is stored like 100, 50, etc. convert to proportion
  fte_prop <- ifelse(fte > 1, fte / 100, fte)

  # Avoid divide by zero
  fte_prop[is.na(fte_prop) | fte_prop <= 0] <- NA_real_

  d$salary_ft <- d[[salary_num_var]] / fte_prop

  return(d)
}
