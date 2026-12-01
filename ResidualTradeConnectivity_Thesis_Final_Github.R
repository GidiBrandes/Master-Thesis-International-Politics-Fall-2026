# Residual trade connectivity and state repression under sanctions, 1995-2023
# GidiBrandes

#-----------------------------------------
# PACKAGES
# FOR OTHER USERS: Run this once if a package is missing:
# install.packages(c("readr", "readxl", "haven", "dplyr", "tidyr",
#                    "countrycode", "Matrix", "fixest", "modelsummary",
#                    "flextable", "officer", "knitr"))

library(readr)
library(readxl)
library(haven)
library(dplyr)
library(tidyr)
library(countrycode)
library(Matrix)
library(fixest)
library(modelsummary)
library(flextable)
library(officer)

options(scipen = 999)
setFixest_notes(FALSE)

#----------------------------------------------------
#IMPORT THE DATASETS 

gsdb <- read_dta("GSDB-R5_Dyadic.dta")
vdem <- read_csv("V-Dem-CY-Full+Others-v16.csv", show_col_types = FALSE)
ucdp <- read_excel("UcdpPrioConflict_v26_1.xlsx")
pts <- read_excel("PTS-2026.xlsx")
country_codes <- read_csv("country_codes_V202601.csv", show_col_types = FALSE)

# BACI has one file per year. We process these files one at a time later.
years <- 1995:2023
baci_files <- paste0("BACI_HS92_Y", years, "_V202601.csv")

if (any(!file.exists(baci_files))) {
  stop(
    "These BACI years are missing: ",
    paste(years[!file.exists(baci_files)], collapse = ", ")
  )
}

dir.create("output", showWarnings = FALSE)

#----------------------------------------------------
#TWOFUNCTIONS 

# Standardize a variable.
z <- function(x) {
  as.numeric((x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE))
}

# Count the number of separate GSDB cases in one target-year.
count_cases <- function(x) {
  x <- paste(x, collapse = ",")
  x <- unlist(strsplit(x, ",", fixed = TRUE))
  length(unique(trimws(x)))
}

#-----------------------------------------
#PREPARE THE SANCTIONS DATA 

# GSDB stores year as a date, convert it to an ordinary year number.
if (inherits(gsdb$year, "Date")) {
  gsdb$year <- as.numeric(format(gsdb$year, "%Y"))
} else {
  gsdb$year <- as.numeric(gsdb$year)
}

# Keep active trade sanctions in the period under study.
gsdb_trade <- gsdb %>%
  filter(
    trade == 1,
    year >= 1995,
    year <= 2023,
    !is.na(sanctioned_state_iso3)
  ) %>%
  mutate(
    target_iso3 = as.character(sanctioned_state_iso3),
    sender_iso3 = as.character(sanctioning_state_iso3)
  )

# Create one row for each sanctioned target-year.
coalitions <- gsdb_trade %>%
  group_by(target_iso3, year) %>%
  summarise(
    senders = list(sort(unique(sender_iso3))),
    coalition_size = n_distinct(sender_iso3),
    simultaneous_cases = count_cases(case_id),
    multilateral = max(sender_mult, na.rm = TRUE),
    arms = max(arms, na.rm = TRUE),
    military = max(military, na.rm = TRUE),
    financial = max(financial, na.rm = TRUE),
    travel = max(travel, na.rm = TRUE),
    other = max(other, na.rm = TRUE),
    obj_policy_change = as.numeric(any(grepl("policy_change", objective))),
    obj_destab_regime = as.numeric(any(grepl("destab_regime", objective))),
    obj_territorial = as.numeric(any(grepl("territorial_conflict", objective))),
    obj_prevent_war = as.numeric(any(grepl("prevent_war", objective))),
    obj_terrorism = as.numeric(any(grepl("terrorism", objective))),
    obj_end_war = as.numeric(any(grepl("end_war", objective))),
    obj_human_rights = as.numeric(any(grepl("human_rights", objective))),
    obj_democracy = as.numeric(any(grepl("democracy", objective))),
    obj_other = as.numeric(any(grepl("other", objective))),
    .groups = "drop"
  ) %>%
  arrange(target_iso3, year) %>%
  group_by(target_iso3) %>%
  mutate(
    new_spell = is.na(lag(year)) | year != lag(year) + 1,
    spell_id = cumsum(new_spell)
  ) %>%
  group_by(target_iso3, spell_id) %>%
  mutate(sanction_duration = row_number()) %>%
  ungroup()

# In GSDB-R5 there is a clear gap: the very large UN-type coalitions have at least 183 senders, while the next-largest coalitions have 81. 
# This study uses 150 as a transparent rule for identifying near-universal formal coalitions.
coalitions <- coalitions %>%
  mutate(universal_coalition = as.numeric(coalition_size >= 150))

print(coalitions)

#-----------------------------------------
# 5. PREPARE V-DEM DATA

vdem_small <- vdem %>%
  select(
    country_text_id, year, v2x_regime, v2x_clphy, v2x_clphy_sd,
    v2x_civlib, v2x_civlib_sd, v2clrspct
  ) %>%
  rename(target_iso3 = country_text_id)

# Outcomes measured in the current year --> higher values mean more repression
vdem_outcomes <- vdem_small %>%
  transmute(
    target_iso3,
    year,
    physical_repression = 1 - v2x_clphy,
    political_admin_repression = 1 - v2x_civlib,
    physical_uncertainty = v2x_clphy_sd,
    political_admin_uncertainty = v2x_civlib_sd
  )

# Regime type and public administration measured in the previous year
vdem_lag <- vdem_small %>%
  transmute(
    target_iso3,
    year = year + 1,
    regime_lag = v2x_regime,
    administration_lag = v2clrspct
  )

#-----------------------------------------
# 6. PREPARE UCDP ARMED CONFLICT DATA

# Some observations contain more than one country code, separated by commas.
conflict <- ucdp %>%
  select(year, gwno_loc) %>%
  mutate(gwno_loc = as.character(gwno_loc)) %>%
  separate_rows(gwno_loc, sep = ",") %>%
  mutate(
    cow_code = as.numeric(trimws(gwno_loc)),
    target_iso3 = countrycode(cow_code, "cown", "iso3c")
  ) %>%
  filter(!is.na(target_iso3)) %>%
  distinct(target_iso3, year) %>%
  mutate(
    armed_conflict_lag = 1,
    year = year + 1
  ) %>%
  select(target_iso3, year, armed_conflict_lag)

#-----------------------------------------
#PREPARE THE POLITICAL TERROR SCALE DATA

pts_small <- pts %>%
  transmute(
    target_iso3 = as.character(WordBank_Code_A),
    year = as.numeric(Year),
    pts_amnesty = as.numeric(PTS_A),
    pts_state_department = as.numeric(PTS_S)
  )

#---------------------------------------------
#PREPARE BACI COUNTRY CODES 

country_codes <- country_codes %>%
  transmute(
    country_code = as.numeric(country_code),
    country_iso3 = as.character(country_iso3)
  )

#---------------------------------------------
#FUNCTION FOR KATZ CONNECTIVITY 

# This is the technical part of the script.
# It calculates how far the target can reach through its non-sanctioning partners. 
# Direct target-sender trade is removed from this score only.

katz_score <- function(trade, target, senders, alpha, direction, annual_scale) {
  
  if (direction == "export") {
    network <- trade %>%
      transmute(from = exporter, to = importer, weight)
  } else {
    network <- trade %>%
      transmute(from = importer, to = exporter, weight)
  }
  
  network <- network %>%
    filter(
      !(from == target & to %in% senders),
      !(to == target & from %in% senders)
    )
  
  nodes <- sort(unique(c(network$from, network$to, target)))
  
  matrix_network <- sparseMatrix(
    i = match(network$from, nodes),
    j = match(network$to, nodes),
    x = network$weight / annual_scale,
    dims = c(length(nodes), length(nodes))
  )
  
  identity_matrix <- Diagonal(length(nodes))
  starting_vector <- rep(1, length(nodes))
  
  centrality <- solve(
    identity_matrix - alpha * matrix_network,
    starting_vector
  )
  
  as.numeric(centrality[match(target, nodes)] - 1)
}

#---------------------------------------------
#FUNCTION FOR TRADE AND ECONOMIC-PATRON MEASURES

trade_measures <- function(trade, target, senders) {
  
  target_exports <- trade %>%
    filter(exporter == target) %>%
    transmute(partner = importer, exports = trade_value)
  
  target_imports <- trade %>%
    filter(importer == target) %>%
    transmute(partner = exporter, imports = trade_value)
  
  bilateral <- full_join(target_exports, target_imports, by = "partner") %>%
    mutate(
      exports = replace_na(exports, 0),
      imports = replace_na(imports, 0),
      total_trade = exports + imports
    )
  
  sender_trade <- bilateral %>%
    filter(partner %in% senders) %>%
    summarise(value = sum(total_trade, na.rm = TRUE)) %>%
    pull(value)
  
  outside <- bilateral %>%
    filter(!partner %in% senders, partner != target)
  
  non_sender_trade <- sum(outside$total_trade, na.rm = TRUE)
  
  if (nrow(outside) == 0 || non_sender_trade == 0) {
    return(tibble(
      non_sender_trade = 0,
      sender_trade = sender_trade,
      largest_partner = NA_character_,
      largest_partner_share = NA_real_,
      hhi = NA_real_,
      effective_partners = NA_real_
    ))
  }
  
  outside <- outside %>%
    mutate(share = total_trade / non_sender_trade) %>%
    arrange(desc(share))
  
  hhi_value <- sum(outside$share^2)
  
  tibble(
    non_sender_trade = non_sender_trade,
    sender_trade = sender_trade,
    largest_partner = outside$partner[1],
    largest_partner_share = outside$share[1],
    hhi = hhi_value,
    effective_partners = 1 / hhi_value
  )
}

#---------------------------------------------
#READ BACI ONE YEAR AT A TIME AND BUILD THE NETWORK MEASURES

network_results <- list()
pre_sanctions_results <- list()

for (this_year in years) {
  
  cat("Processing BACI year", this_year, "\n")
  
  baci <- read_csv(
    paste0("BACI_HS92_Y", this_year, "_V202601.csv"),
    col_select = c(i, j, v),
    col_types = cols(
      i = col_double(),
      j = col_double(),
      v = col_double()
    )
  ) %>%
    filter(!is.na(i), !is.na(j), !is.na(v))
  
  # Add bilateral products together and attach ISO3 country codes.
  trade <- baci %>%
    group_by(i, j) %>%
    summarise(trade_value = sum(v, na.rm = TRUE), .groups = "drop") %>%
    left_join(
      country_codes %>% rename(i = country_code, exporter = country_iso3),
      by = "i"
    ) %>%
    left_join(
      country_codes %>% rename(j = country_code, importer = country_iso3),
      by = "j"
    ) %>%
    filter(
      !is.na(exporter),
      !is.na(importer),
      exporter != importer,
      trade_value > 0
    ) %>%
    select(exporter, importer, trade_value) %>%
    mutate(weight = log1p(trade_value))
  
  # Use the same annual normalization for every target in that year.
  export_scale <- trade %>%
    group_by(exporter) %>%
    summarise(total = sum(weight), .groups = "drop") %>%
    summarise(value = max(total)) %>%
    pull(value)
  
  import_scale <- trade %>%
    group_by(importer) %>%
    summarise(total = sum(weight), .groups = "drop") %>%
    summarise(value = max(total)) %>%
    pull(value)
  
  requests <- coalitions %>%
    filter(year == this_year)
  
  for (row_number in seq_len(nrow(requests))) {
    
    target <- requests$target_iso3[row_number]
    senders <- requests$senders[[row_number]]
    universal <- requests$universal_coalition[row_number]
    
    one_result <- tibble(
      target_iso3 = target,
      year = this_year
    )
    
    if (universal == 1) {
      
      one_result$katz_export_a25 <- NA_real_
      one_result$katz_export_a50 <- NA_real_
      one_result$katz_export_a75 <- NA_real_
      one_result$katz_import_a25 <- NA_real_
      one_result$katz_import_a50 <- NA_real_
      one_result$katz_import_a75 <- NA_real_
      
      direct <- tibble(
        non_sender_trade = NA_real_,
        sender_trade = NA_real_,
        largest_partner = NA_character_,
        largest_partner_share = NA_real_,
        hhi = NA_real_,
        effective_partners = NA_real_
      )
      
    } else {
      
      one_result$katz_export_a25 <- katz_score(
        trade, target, senders, 0.25, "export", export_scale
      )
      one_result$katz_export_a50 <- katz_score(
        trade, target, senders, 0.50, "export", export_scale
      )
      one_result$katz_export_a75 <- katz_score(
        trade, target, senders, 0.75, "export", export_scale
      )
      one_result$katz_import_a25 <- katz_score(
        trade, target, senders, 0.25, "import", import_scale
      )
      one_result$katz_import_a50 <- katz_score(
        trade, target, senders, 0.50, "import", import_scale
      )
      one_result$katz_import_a75 <- katz_score(
        trade, target, senders, 0.75, "import", import_scale
      )
      
      direct <- trade_measures(trade, target, senders)
    }
    
    network_results[[length(network_results) + 1]] <-
      bind_cols(one_result, direct)
  }
  
  # Pre-sanctions connectivity for sanctions beginning in the following year.
  next_year_requests <- coalitions %>%
    filter(
      year == this_year + 1,
      sanction_duration == 1,
      universal_coalition == 0
    )
  
  for (row_number in seq_len(nrow(next_year_requests))) {
    
    target <- next_year_requests$target_iso3[row_number]
    senders <- next_year_requests$senders[[row_number]]
    
    pre_export <- katz_score(
      trade, target, senders, 0.50, "export", export_scale
    )
    pre_import <- katz_score(
      trade, target, senders, 0.50, "import", import_scale
    )
    
    pre_sanctions_results[[length(pre_sanctions_results) + 1]] <- tibble(
      target_iso3 = target,
      spell_id = next_year_requests$spell_id[row_number],
      pre_export = pre_export,
      pre_import = pre_import
    )
  }
  
  # Remove large BACI objects before reading the next year.
  rm(baci, trade)
  gc()
}

#---------------------------------------------
#COMBINE AND STANDARDIZE THE NETWORK RESULTS

network <- bind_rows(network_results) %>%
  mutate(
    import_z_a25 = z(katz_import_a25),
    import_z_a50 = z(katz_import_a50),
    import_z_a75 = z(katz_import_a75),
    export_z_a25 = z(katz_export_a25),
    export_z_a50 = z(katz_export_a50),
    export_z_a75 = z(katz_export_a75),
    connectivity_a25 = z((import_z_a25 + export_z_a25) / 2),
    connectivity_a50 = z((import_z_a50 + export_z_a50) / 2),
    connectivity_a75 = z((import_z_a75 + export_z_a75) / 2),
    log_non_sender_trade = log1p(non_sender_trade),
    log_sender_trade = log1p(sender_trade)
  ) %>%
  arrange(target_iso3, year) %>%
  group_by(target_iso3) %>%
  mutate(
    new_partner_run = is.na(lag(year)) |
      year != lag(year) + 1 |
      replace_na(largest_partner, "NONE") !=
      replace_na(lag(largest_partner), "NONE"),
    partner_run = cumsum(new_partner_run)
  ) %>%
  group_by(target_iso3, partner_run) %>%
  mutate(
    dominant_years = row_number(),
    dominant_durable = as.numeric(dominant_years >= 2),
    dominant_share_ma3 = (
      largest_partner_share +
        lag(largest_partner_share, 1) +
        lag(largest_partner_share, 2)
    ) / 3,
    china_or_russia_largest = as.numeric(largest_partner %in% c("CHN", "RUS"))
  ) %>%
  ungroup()

pre_sanctions <- bind_rows(pre_sanctions_results) %>%
  mutate(
    pre_import_z = z(pre_import),
    pre_export_z = z(pre_export),
    pre_connectivity = z((pre_import_z + pre_export_z) / 2)
  ) %>%
  select(target_iso3, spell_id, pre_connectivity)

write_csv(network, "output/network_measures.csv")

#---------------------------------------------
#BUILD THE FINAL COUNTRY-YEAR PANEL

panel <- coalitions %>%
  left_join(network, by = c("target_iso3", "year")) %>%
  left_join(vdem_outcomes, by = c("target_iso3", "year")) %>%
  left_join(vdem_lag, by = c("target_iso3", "year")) %>%
  left_join(conflict, by = c("target_iso3", "year")) %>%
  left_join(pts_small, by = c("target_iso3", "year")) %>%
  left_join(pre_sanctions, by = c("target_iso3", "spell_id")) %>%
  mutate(armed_conflict_lag = replace_na(armed_conflict_lag, 0)) %>%
  arrange(target_iso3, spell_id, year) %>%
  group_by(target_iso3, spell_id) %>%
  mutate(
    connectivity_a25_lag = lag(connectivity_a25),
    connectivity_lag = lag(connectivity_a50),
    connectivity_a75_lag = lag(connectivity_a75),
    import_connectivity_lag = lag(import_z_a50),
    export_connectivity_lag = lag(export_z_a50),
    log_non_sender_trade_lag = lag(log_non_sender_trade),
    log_sender_trade_lag = lag(log_sender_trade),
    largest_partner_lag = lag(largest_partner),
    largest_partner_share_lag = lag(largest_partner_share),
    hhi_lag = lag(hhi),
    effective_partners_lag = lag(effective_partners),
    dominant_durable_lag = lag(dominant_durable),
    dominant_share_ma3_lag = lag(dominant_share_ma3)
  ) %>%
  ungroup()

# Save sample counts before excluding observations.
sample_1 <- nrow(panel)
sample_2 <- nrow(filter(panel, regime_lag %in% c(0, 1)))
sample_3 <- nrow(filter(panel, regime_lag %in% c(0, 1), universal_coalition == 0))

# Keep authoritarian targets, non-universal coalitions, and ongoing spells.
panel <- panel %>%
  filter(
    regime_lag %in% c(0, 1),
    universal_coalition == 0,
    sanction_duration > 1
  )

sample_4 <- nrow(panel)

# Use one common sample for the two V-Dem outcomes.
analysis_data <- panel %>%
  drop_na(
    physical_repression,
    political_admin_repression,
    connectivity_lag,
    regime_lag,
    coalition_size,
    sanction_duration
  ) %>%
  mutate(
    physical_z = z(physical_repression),
    political_admin_z = z(political_admin_repression),
    repertoire_balance = physical_z - political_admin_z
  )

sample_5 <- nrow(analysis_data)

write_csv(analysis_data, "output/final_analysis_panel.csv")

cat("Final sample:", nrow(analysis_data), "country-years\n")
cat("Number of targets:", n_distinct(analysis_data$target_iso3), "\n")

#---------------------------------------------
#FUNCTIONS FOR WORD TABLES

save_table <- function(table, file_name, caption) {
  
  print(table)
  write_csv(table, paste0("output/", file_name, ".csv"))
  
  # A pipe-formatted Markdown copy is convenient for GitHub.
  markdown_table <- knitr::kable(
    table,
    format = "pipe",
    caption = caption
  )
  writeLines(markdown_table, paste0("output/", file_name, ".md"))
  
  word_table <- flextable(table) %>%
    theme_booktabs() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    autofit() %>%
    set_caption(caption = caption)
  
  save_as_docx(word_table, path = paste0("output/", file_name, ".docx"))
}

stars <- c("+" = 0.10, "*" = 0.05, "**" = 0.01, "***" = 0.001)

goodness_of_fit <- data.frame(
  raw = c("nobs", "r.squared", "within.r.squared"),
  clean = c("Observations", "R-squared", "Within R-squared"),
  fmt = c(0, 3, 3)
)

coefficient_names <- c(
  connectivity_lag = "Residual connectivity (lagged)",
  connectivity_a25_lag = "Connectivity, alpha = .25 (lagged)",
  connectivity_a75_lag = "Connectivity, alpha = .75 (lagged)",
  import_connectivity_lag = "Import connectivity (lagged)",
  export_connectivity_lag = "Export connectivity (lagged)",
  pre_connectivity = "Pre-sanctions connectivity",
  log_non_sender_trade_lag = "Non-sender trade, logged (lagged)",
  log_sender_trade_lag = "Sender trade, logged (lagged)",
  armed_conflict_lag = "Armed conflict (lagged)",
  `factor(regime_lag)1` = "Electoral autocracy (lagged)",
  coalition_size = "Sender-coalition size",
  sanction_duration = "Sanctions duration",
  simultaneous_cases = "Simultaneous sanctions cases",
  multilateral = "Multilateral sanctions",
  arms = "Arms sanctions",
  military = "Military sanctions",
  financial = "Financial sanctions",
  travel = "Travel sanctions",
  other = "Other sanctions",
  obj_policy_change = "Objective: policy change",
  obj_destab_regime = "Objective: destabilize regime",
  obj_territorial = "Objective: territorial conflict",
  obj_prevent_war = "Objective: prevent war",
  obj_terrorism = "Objective: terrorism",
  obj_end_war = "Objective: end war",
  obj_human_rights = "Objective: human rights",
  obj_democracy = "Objective: democracy",
  obj_other = "Objective: other",
  largest_partner_share_lag = "Largest-partner share (lagged)",
  hhi_lag = "Trade concentration, HHI (lagged)",
  dominant_durable_lag = "Durable dominant partner (lagged)",
  administration_lag = "Public-administration functioning (lagged)",
  `connectivity_lag:administration_lag` = "Connectivity x administration"
)

save_models <- function(models, file_name, caption) {
  
  print(etable(models, headers = names(models), se.below = TRUE))
  
  csv_table <- modelsummary(
    models,
    output = "data.frame",
    coef_map = coefficient_names,
    stars = stars,
    gof_map = goodness_of_fit,
    fmt = 3
  )
  
  write_csv(csv_table, paste0("output/", file_name, ".csv"))
  
  markdown_table <- knitr::kable(
    csv_table,
    format = "pipe",
    caption = caption
  )
  writeLines(markdown_table, paste0("output/", file_name, ".md"))
  
  word_table <- modelsummary(
    models,
    output = "flextable",
    coef_map = coefficient_names,
    stars = stars,
    gof_map = goodness_of_fit,
    fmt = 3
  ) %>%
    theme_booktabs() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 9, part = "all") %>%
    autofit() %>%
    set_caption(caption = caption) %>%
    add_footer_lines(
      values = paste0(
        "Note. Country and year fixed effects are included. ",
        "Standard errors are clustered by target. ",
        "+ p < .10, * p < .05, ** p < .01, *** p < .001."
      )
    )
  
  save_as_docx(word_table, path = paste0("output/", file_name, ".docx"))
}

#---------------------------------------------
#SAMPLE AND DESCRIPTIVE TABLES

sample_table <- tibble(
  Step = c(
    "Active trade-sanction target-years",
    "Lagged closed or electoral autocracy",
    "Non-universal formal coalition",
    "Ongoing sanctions spell",
    "Common complete estimation sample"
  ),
  N = c(sample_1, sample_2, sample_3, sample_4, sample_5)
)

save_table(
  sample_table,
  "Appendix_A1_sample_construction",
  "Appendix Table A1. Sample construction"
)

descriptive_variables <- c(
  "physical_repression",
  "political_admin_repression",
  "connectivity_lag",
  "import_connectivity_lag",
  "export_connectivity_lag",
  "log_non_sender_trade_lag",
  "log_sender_trade_lag",
  "largest_partner_share_lag",
  "hhi_lag",
  "administration_lag",
  "armed_conflict_lag",
  "coalition_size",
  "sanction_duration"
)

descriptive_table <- lapply(descriptive_variables, function(variable) {
  
  x <- analysis_data[[variable]]
  country_average <- ave(
    x,
    analysis_data$target_iso3,
    FUN = function(value) mean(value, na.rm = TRUE)
  )
  within_value <- x - country_average
  
  tibble(
    Variable = variable,
    N = sum(!is.na(x)),
    Mean = round(mean(x, na.rm = TRUE), 3),
    SD = round(sd(x, na.rm = TRUE), 3),
    Within_SD = round(sd(within_value, na.rm = TRUE), 3),
    Minimum = round(min(x, na.rm = TRUE), 3),
    Maximum = round(max(x, na.rm = TRUE), 3)
  )
}) %>%
  bind_rows()

save_table(
  descriptive_table,
  "Appendix_A2_descriptive_statistics",
  "Appendix Table A2. Descriptive statistics"
)

physical_within <- analysis_data$physical_repression -
  ave(
    analysis_data$physical_repression,
    analysis_data$target_iso3,
    FUN = mean
  )

political_within <- analysis_data$political_admin_repression -
  ave(
    analysis_data$political_admin_repression,
    analysis_data$target_iso3,
    FUN = mean
  )

measurement_table <- tibble(
  Statistic = c(
    "Correlation between V-Dem outcomes",
    "Overall SD: physical repression",
    "Within-country SD: physical repression",
    "Mean uncertainty: physical repression",
    "Overall SD: political-administrative repression",
    "Within-country SD: political-administrative repression",
    "Mean uncertainty: political-administrative repression"
  ),
  Value = round(c(
    cor(
      analysis_data$physical_repression,
      analysis_data$political_admin_repression
    ),
    sd(analysis_data$physical_repression),
    sd(physical_within),
    mean(analysis_data$physical_uncertainty, na.rm = TRUE),
    sd(analysis_data$political_admin_repression),
    sd(political_within),
    mean(analysis_data$political_admin_uncertainty, na.rm = TRUE)
  ), 3)
)

save_table(
  measurement_table,
  "Table_1_measurement",
  "Table 1. Measurement assessment of the repression outcomes"
)

network_validation <- analysis_data %>%
  select(
    connectivity_a25_lag,
    connectivity_lag,
    connectivity_a75_lag,
    import_connectivity_lag,
    export_connectivity_lag,
    log_non_sender_trade_lag
  ) %>%
  cor(use = "pairwise.complete.obs") %>%
  round(3) %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Measure")

save_table(
  network_validation,
  "Appendix_A3_network_correlations",
  "Appendix Table A3. Correlations among connectivity measures and trade volume"
)

# Record partner identity only after economic dominance has been calculated.
largest_partner_table <- analysis_data %>%
  filter(!is.na(largest_partner_lag)) %>%
  group_by(largest_partner_lag) %>%
  summarise(
    Target_years = n(),
    Mean_trade_share = mean(largest_partner_share_lag, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Target_years)) %>%
  slice_head(n = 10) %>%
  mutate(Mean_trade_share = round(Mean_trade_share, 3))

save_table(
  largest_partner_table,
  "Appendix_A4_dominant_partners",
  "Appendix Table A4. Most frequent dominant non-sanctioning trade partners"
)

#---------------------------------------------
#MODEL FORMULAS

domestic_controls <- paste(
  "armed_conflict_lag + factor(regime_lag) + coalition_size +",
  "sanction_duration + simultaneous_cases + multilateral"
)

sanctions_controls <- paste(
  "arms + military + financial + travel + other +",
  "obj_policy_change + obj_destab_regime + obj_territorial +",
  "obj_prevent_war + obj_terrorism + obj_end_war +",
  "obj_human_rights + obj_democracy + obj_other"
)

all_controls <- paste(domestic_controls, sanctions_controls, sep = " + ")
trade_controls <- "log_non_sender_trade_lag + log_sender_trade_lag"


# 17. MAIN PHYSICAL-REPRESSION MODELS ---------------------------------------

model_1 <- feols(
  physical_repression ~ connectivity_lag | target_iso3 + year,
  data = analysis_data,
  cluster = ~target_iso3
)

model_2 <- feols(
  as.formula(paste(
    "physical_repression ~ connectivity_lag +",
    all_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

model_3 <- feols(
  as.formula(paste(
    "physical_repression ~ connectivity_lag +",
    trade_controls, "+", all_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

main_models <- list(
  "Baseline" = model_1,
  "Sanctions and domestic controls" = model_2,
  "Trade-volume comparison" = model_3
)

save_models(
  main_models,
  "Table_2_main_models",
  "Table 2. Residual trade connectivity and physical repression"
)

#---------------------------------------------
#SECONDARY REPRESSION OUTCOMES

model_political <- feols(
  as.formula(paste(
    "political_admin_repression ~ connectivity_lag +",
    trade_controls, "+", all_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

model_balance <- feols(
  as.formula(paste(
    "repertoire_balance ~ connectivity_lag +",
    trade_controls, "+", all_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

outcome_models <- list(
  "Physical repression" = model_3,
  "Political-administrative repression" = model_political,
  "Supplementary repertoire balance" = model_balance
)

save_models(
  outcome_models,
  "Table_3_outcomes",
  "Table 3. Separate repression outcomes and supplementary repertoire balance"
)

#---------------------------------------------
#NETWORK-MEASURE CHECKS

model_a25 <- feols(
  as.formula(paste(
    "physical_repression ~ connectivity_a25_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

model_a75 <- feols(
  as.formula(paste(
    "physical_repression ~ connectivity_a75_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

model_import <- feols(
  as.formula(paste(
    "physical_repression ~ import_connectivity_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

model_export <- feols(
  as.formula(paste(
    "physical_repression ~ export_connectivity_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

model_pre <- feols(
  as.formula(paste(
    "physical_repression ~ pre_connectivity +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

network_models <- list(
  "Katz alpha .25" = model_a25,
  "Katz alpha .50" = model_3,
  "Katz alpha .75" = model_a75,
  "Import connectivity" = model_import,
  "Export connectivity" = model_export,
  "Pre-sanctions connectivity" = model_pre
)

# Extract the focal coefficient from one fixed-effects model.
network_result <- function(model, variable, specification) {
  
  result <- coeftable(model)[variable, ]
  estimate <- unname(result[1])
  standard_error <- unname(result[2])
  p_value <- unname(result[4])
  
  significance <- case_when(
    p_value < 0.001 ~ "***",
    p_value < 0.01  ~ "**",
    p_value < 0.05  ~ "*",
    p_value < 0.10  ~ "+",
    TRUE            ~ ""
  )
  
  tibble(
    Specification = specification,
    Coefficient = paste0(sprintf("%.3f", estimate), significance),
    SE = sprintf("%.3f", standard_error),
    N = nobs(model)
  )
}

# Compact validation table used in the thesis results section.
network_validation_results <- bind_rows(
  network_result(
    model_a25,
    "connectivity_a25_lag",
    "Katz connectivity, alpha = .25"
  ),
  network_result(
    model_3,
    "connectivity_lag",
    "Katz connectivity, alpha = .50"
  ),
  network_result(
    model_a75,
    "connectivity_a75_lag",
    "Katz connectivity, alpha = .75"
  ),
  network_result(
    model_import,
    "import_connectivity_lag",
    "Import connectivity"
  ),
  network_result(
    model_export,
    "export_connectivity_lag",
    "Export connectivity"
  ),
  network_result(
    model_pre,
    "pre_connectivity",
    "Pre-sanctions connectivity"
  )
)

save_table(
  network_validation_results,
  "Table_4_network_validation_checks",
  "Table 4. Network-measure and temporal validation checks"
)

# Add the model note to the GitHub Markdown version.
cat(
  paste0(
    "\n\n*Note.* Each row reports the focal coefficient from a separate model. ",
    "All models include country and year fixed effects and target-clustered ",
    "standard errors. + p < .10, * p < .05, ** p < .01, *** p < .001.\n"
  ),
  file = "output/Table_4_network_validation_checks.md",
  append = TRUE
)

# Retain the complete regression output as a supplementary table.
save_models(
  network_models,
  "Appendix_A5_full_network_models",
  "Appendix Table A5. Full network-measure checks"
)

#---------------------------------------------
#ECONOMIC-PATRONAGE CHECKS

patron_data <- analysis_data %>%
  drop_na(
    largest_partner_share_lag,
    hhi_lag,
    dominant_durable_lag
  )

model_patron <- feols(
  as.formula(paste(
    "physical_repression ~ connectivity_lag +",
    "largest_partner_share_lag + hhi_lag + dominant_durable_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = patron_data,
  cluster = ~target_iso3
)

concentration_cutoff <- quantile(patron_data$hhi_lag, 0.90, na.rm = TRUE)

less_concentrated <- patron_data %>%
  filter(hhi_lag < concentration_cutoff)

model_less_concentrated <- feols(
  as.formula(paste(
    "physical_repression ~ connectivity_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = less_concentrated,
  cluster = ~target_iso3
)

patron_models <- list(
  "Main comparison" = model_3,
  "Economic-patron indicators" = model_patron,
  "Highest concentration removed" = model_less_concentrated
)

save_models(
  patron_models,
  "Table_5_patronage",
  "Table 5. Network reach and economic patronage"
)

#---------------------------------------------
#SECONDARY PUBLIC-ADMINISTRATION ANALYSIS

model_administration <- feols(
  as.formula(paste(
    "political_admin_repression ~ connectivity_lag * administration_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

save_models(
  list("Public-administration interaction" = model_administration),
  "Appendix_A6_administration",
  "Appendix Table A6. Secondary public-administration analysis"
)

# Calculate the connectivity effect at low, median, and high administration.
administration_values <- quantile(
  analysis_data$administration_lag,
  c(0.25, 0.50, 0.75),
  na.rm = TRUE
)

coefficients <- coef(model_administration)
variance_matrix <- vcov(model_administration)

marginal_effects <- lapply(seq_along(administration_values), function(i) {
  
  administration <- administration_values[i]
  
  effect <- coefficients["connectivity_lag"] +
    coefficients["connectivity_lag:administration_lag"] * administration
  
  effect_variance <-
    variance_matrix["connectivity_lag", "connectivity_lag"] +
    administration^2 *
    variance_matrix[
      "connectivity_lag:administration_lag",
      "connectivity_lag:administration_lag"
    ] +
    2 * administration *
    variance_matrix[
      "connectivity_lag",
      "connectivity_lag:administration_lag"
    ]
  
  standard_error <- sqrt(effect_variance)
  
  tibble(
    Administration = c("Low", "Median", "High")[i],
    Value = round(administration, 3),
    Effect = round(effect, 3),
    SE = round(standard_error, 3),
    CI_low = round(effect - 1.96 * standard_error, 3),
    CI_high = round(effect + 1.96 * standard_error, 3)
  )
}) %>%
  bind_rows()

save_table(
  marginal_effects,
  "Appendix_A7_marginal_effects",
  "Appendix Table A7. Connectivity across public-administration functioning"
)

#---------------------------------------------
#POLITICAL TERROR SCALE CHECK

model_pts_amnesty <- feols(
  as.formula(paste(
    "pts_amnesty ~ connectivity_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

model_pts_state <- feols(
  as.formula(paste(
    "pts_state_department ~ connectivity_lag +",
    trade_controls, "+", domestic_controls,
    "| target_iso3 + year"
  )),
  data = analysis_data,
  cluster = ~target_iso3
)

pts_models <- list(
  "V-Dem physical repression" = model_3,
  "PTS Amnesty" = model_pts_amnesty,
  "PTS State Department" = model_pts_state
)

save_models(
  pts_models,
  "Table_6_pts",
  "Table 6. Alternative measures of physical repression"
)

#---------------------------------------------
#SIMPLE HYPOTHESIS SUMMARY

main_result <- coeftable(model_3)["connectivity_lag", ]
main_estimate <- main_result[1]
main_se <- main_result[2]
main_p <- main_result[4]

if (main_p >= 0.05) {
  conclusion <- "Neither directional hypothesis receives statistical support"
} else if (main_estimate > 0) {
  conclusion <- "The result supports H1: coercive capacity"
} else {
  conclusion <- "The result supports H2: fiscal flexibility"
}

hypothesis_table <- tibble(
  Estimate = round(main_estimate, 3),
  SE = round(main_se, 3),
  p = round(main_p, 3),
  Interpretation = conclusion
)

save_table(
  hypothesis_table,
  "Appendix_A8_hypothesis_summary",
  "Appendix Table A8. Summary of the competing hypothesis test"
)

cat("\nAnalysis finished. Open the output folder for the tables.\n")
