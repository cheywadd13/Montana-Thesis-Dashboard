# Montana Demographics Dashboard — full replacement app.R
# Updated: Mar 29, 2026
# Run: shiny::runApp()

library(shiny)
library(bslib)
library(tidycensus)
library(tidyverse)
library(janitor)
library(broom)
library(scales)
library(viridisLite)
library(tigris)
library(sf)
library(readr)
library(ggrepel)
library(grid)
library(rsconnect)

library(dplyr)

# ADD THIS BLOCK RIGHT HERE
select <- dplyr::select
filter <- dplyr::filter
mutate <- dplyr::mutate
arrange <- dplyr::arrange


options(tigris_use_cache = TRUE)

# ---------------------------
# Helper functions
# ---------------------------
county_clean_mt <- function(x) {
  x <- sub(",\\s*Montana\\s*$", "", x)
  x <- trimws(x)
  if (!grepl("County$", x, ignore.case = TRUE)) {
    x <- paste0(x, " County")
  }
  x
}

pct_moe_ratio <- function(num, den, num_moe, den_moe) {
  100 * tidycensus::moe_ratio(num, den, num_moe, den_moe)
}

fmt_p <- function(p) {
  if (is.null(p) || length(p) == 0) return("NA")
  p <- as.numeric(p)[1]
  if (is.na(p)) return("NA")
  if (p < 0.001) return("<0.001")
  sprintf("%.3f", p)
}

moe_to_se <- function(moe) moe / 1.96

z_test_diff_moe <- function(est_2019, moe_2019, est_2021, moe_2021) {
  se1 <- moe_to_se(moe_2019)
  se2 <- moe_to_se(moe_2021)
  se_diff <- sqrt(se1^2 + se2^2)
  z <- (est_2021 - est_2019) / se_diff
  p <- 2 * pnorm(-abs(z))
  tibble(
    diff = est_2021 - est_2019,
    se_diff = se_diff,
    z = z,
    p_value = p,
    diff_ci_low_95  = (est_2021 - est_2019) - 1.96 * se_diff,
    diff_ci_high_95 = (est_2021 - est_2019) + 1.96 * se_diff
  )
}

theme_story <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 12, color = "gray30"),
      axis.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      strip.text = element_text(face = "bold")
    )
}

label_map <- c(
  median_income = "Median Household Income",
  median_age = "Median Age",
  pct_female = "% Female",
  pct_bachelor_plus = "% Bachelor's Degree or Higher"
)

cohen_f2 <- function(model) {
  r2 <- summary(model)$r.squared
  if (is.na(r2) || r2 >= 1) return(NA_real_)
  r2 / (1 - r2)
}

add_event_markers <- function(p) {
  p +
    geom_vline(xintercept = 2019, linetype = "dashed", linewidth = 0.7) +
    geom_vline(xintercept = 2021, linetype = "dashed", linewidth = 0.7)
}

safe_get_acs <- purrr::possibly(tidycensus::get_acs, otherwise = NULL)

# ----------------------------
# Years + ACS variables
# ----------------------------
years_all <- setdiff(2009:2023, 2020)
years_opening <- 2010:2023

vars <- c(
  median_income = "B19013_001",
  median_age    = "B01002_001",
  male          = "B01001_002",
  female        = "B01001_026",
  edu_total     = "B15003_001",
  edu_bach      = "B15003_022",
  edu_grad      = "B15003_023",
  edu_prof      = "B15003_024",
  edu_doc       = "B15003_025"
)
# mt_county_raw <- fetch_mt_county_timeseries(years_all)
# county_results <- derive_county_indicators_mt(mt_county_raw)
# mt_by_county <- county_results$mt_by_county
derive_county_simple <- function(df) {
  
  df_wide <- df %>%
    dplyr::select(GEOID, NAME, variable, estimate, moe, year) %>%
    pivot_wider(
      names_from = variable,
      values_from = c(estimate, moe)
    ) %>%
    janitor::clean_names()
  
  df_wide %>%
    mutate(
      median_income = estimate_median_income,
      median_income_moe = moe_median_income,
      
      median_age = estimate_median_age,
      median_age_moe = moe_median_age,
      
      total_pop = estimate_male + estimate_female,
      
      # ---------------------------
      # FEMALE %
      # ---------------------------
      pct_female = 100 * estimate_female / pmax(total_pop, 1),
      
      pct_female_moe = 100 * tidycensus::moe_ratio(
        estimate_female,
        total_pop,
        moe_female,
        tidycensus::moe_sum(moe_male, moe_female)
      ),
      
      # ---------------------------
      # BACHELOR+
      # ---------------------------
      bach_total = estimate_edu_bach + estimate_edu_grad + estimate_edu_prof + estimate_edu_doc,
      
      bach_total_moe = tidycensus::moe_sum(
        moe_edu_bach,
        tidycensus::moe_sum(
          moe_edu_grad,
          tidycensus::moe_sum(moe_edu_prof, moe_edu_doc)
        )
      ),
      
      pct_bachelor_plus = 100 * bach_total / pmax(estimate_edu_total, 1),
      
      pct_bachelor_plus_moe = 100 * tidycensus::moe_ratio(
        bach_total,
        pmax(estimate_edu_total, 1),
        bach_total_moe,
        moe_edu_total
      )
    )%>%
    dplyr::select(
      name, year,
      median_income, median_income_moe,
      median_age, median_age_moe,
      pct_female, pct_female_moe,
      pct_bachelor_plus,
      pct_bachelor_plus_moe
    )
}

# ----------------------------
# Opening-tab helpers (B07003)
# ----------------------------
z_test_diff <- function(est1, moe1, est2, moe2) {
  se1 <- moe_to_se(moe1)
  se2 <- moe_to_se(moe2)
  se_diff <- sqrt(se1^2 + se2^2)
  z <- (est2 - est1) / se_diff
  p <- 2 * pnorm(-abs(z))
  
  tibble(
    diff = est2 - est1,
    se_diff = se_diff,
    z = z,
    p_value = p,
    diff_ci_low  = (est2 - est1) - 1.96 * se_diff,
    diff_ci_high = (est2 - est1) + 1.96 * se_diff
  )
}




get_mt_out_of_state <- function(years) {
  map_dfr(years, function(yr) {
    
    raw <- safe_get_acs(
      geography = "state",
      state = "MT",
      year = yr,
      survey = "acs1",
      variables = c(
        total      = "B07003_001",
        diff_state = "B07003_007"
      )
    )
    
    if (is.null(raw) || nrow(raw) == 0) return(tibble())
    
    raw %>%
      dplyr::select(variable, estimate, moe) %>%
      mutate(across(c(estimate, moe), as.numeric)) %>%
      pivot_wider(names_from = variable, values_from = c(estimate, moe)) %>%
      mutate(
        year = yr,
        out_state_n       = estimate_diff_state,
        out_state_n_moe   = moe_diff_state,
        total_n           = estimate_total,
        total_n_moe       = moe_total,
        out_state_pct     = 100 * out_state_n / total_n,
        out_state_pct_moe = 100 * moe_ratio(out_state_n, total_n, out_state_n_moe, total_n_moe)
      ) %>%
      dplyr::select(year, out_state_n, out_state_n_moe, out_state_pct, out_state_pct_moe, total_n, total_n_moe)
  })
}

get_county_outside_county <- function(county_name, years) {
  county_name <- county_clean_mt(county_name)
  
  map_dfr(years, function(yr) {
    
    raw <- safe_get_acs(
      geography = "county",
      state = "MT",
      county = county_name,
      year = yr,
      survey = "acs1",
      variables = c(
        total       = "B07003_001",
        diff_county = "B07003_006",
        diff_state  = "B07003_007"
      )
    )
    
    if (is.null(raw) || nrow(raw) == 0) return(tibble())
    
    raw %>%
      dplyr::select(NAME, variable, estimate, moe) %>%
      mutate(across(c(estimate, moe), as.numeric)) %>%
      pivot_wider(names_from = variable, values_from = c(estimate, moe)) %>%
      mutate(
        year = yr,
        county = county_name,
        outside_n       = estimate_diff_county + estimate_diff_state,
        outside_n_moe   = moe_sum(moe_diff_county, moe_diff_state),
        total_n         = estimate_total,
        total_n_moe     = moe_total,
        outside_pct     = 100 * outside_n / total_n,
        outside_pct_moe = 100 * moe_ratio(outside_n, total_n, outside_n_moe, total_n_moe)
      ) %>%
      dplyr::select(year, county, outside_n, outside_n_moe, outside_pct, outside_pct_moe, total_n, total_n_moe, NAME)
  })
}


plot_time_series_with_test <- function(df, y, y_moe, title, subtitle, ylab,
                                       year_a = 2019, year_b = 2021, vline_year = 2020,
                                       mt_p = NULL, us_p = NULL, diff_p = NULL)  {
  
  y_sym     <- if (is.character(y)) rlang::sym(y) else rlang::ensym(y)
  y_moe_sym <- if (is.character(y_moe)) rlang::sym(y_moe) else rlang::ensym(y_moe)
  
  y_name     <- rlang::as_string(y_sym)
  y_moe_name <- rlang::as_string(y_moe_sym)
  
  df <- df %>% dplyr::filter(!is.na(.data[[y_name]]), !is.na(.data[[y_moe_name]]))
  
  a <- df %>% dplyr::filter(year == year_a) %>% dplyr::slice(1)
  b <- df %>% dplyr::filter(year == year_b) %>% dplyr::slice(1)
  
  if (nrow(a) == 0 || nrow(b) == 0) {
    p <- ggplot(df, aes(x = year, y = .data[[y_name]])) +
      geom_vline(xintercept = vline_year, linetype = "dashed") +
      geom_line(linewidth = 1.1) +
      geom_point(size = 2) +
      geom_errorbar(
        aes(
          ymin = .data[[y_name]] - .data[[y_moe_name]],
          ymax = .data[[y_name]] + .data[[y_moe_name]]
        ),
        width = 0.15, alpha = 0.7
      ) +
      labs(
        title = title,
        subtitle = paste0(subtitle, " (NOTE: missing 2019 or 2021, so no p-value shown)"),
        x = "Year", y = ylab
      ) +
      theme_minimal(base_size = 12)
    
    if (grepl("pct", y_name)) {
      p <- p + scale_y_continuous(labels = function(x) sprintf("%.1f%%", x))
    } else {
      p <- p + scale_y_continuous(labels = scales::label_number())
    }
    
    return(p)
  }
  
  test <- z_test_diff(a[[y_name]], a[[y_moe_name]], b[[y_name]], b[[y_moe_name]])
  
  base_label <- sprintf(
    "%d vs %d: Δ=%.3f (95%% CI [%.3f, %.3f]), p=%.3g",
    year_a, year_b, test$diff, test$diff_ci_low, test$diff_ci_high, test$p_value
  )
  
  extra_label <- ""
  if (!is.null(mt_p) && !is.null(us_p) && !is.null(diff_p)) {
    extra_label <- paste0(
      "\nMT p=", fmt_p(mt_p),
      " | US p=", fmt_p(us_p),
      " | Diff p=", fmt_p(diff_p)
    )
  }
  
  label <- paste0(base_label, extra_label)
  
  df_hi <- df %>% dplyr::filter(year %in% c(year_a, year_b))
  
  p <- ggplot(df, aes(x = year, y = .data[[y_name]])) +
    geom_vline(xintercept = vline_year, linetype = "dashed") +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2) +
    geom_errorbar(
      aes(
        ymin = .data[[y_name]] - .data[[y_moe_name]],
        ymax = .data[[y_name]] + .data[[y_moe_name]]
      ),
      width = 0.15, alpha = 0.7
    ) +
    geom_point(data = df_hi, color = "red", size = 4) +
    geom_segment(
      data = tibble::tibble(
        x = year_a, xend = year_b,
        y = a[[y_name]], yend = b[[y_name]]
      ),
      aes(x = x, xend = xend, y = y, yend = yend),
      inherit.aes = FALSE,
      color = "red", linewidth = 1
    ) +
    annotate(
      "text",
      x = min(df$year, na.rm = TRUE) + 1,
      y = max(df[[y_name]], na.rm = TRUE),
      hjust = 0, vjust = 1,
      label = label, size = 3.5
    ) +
    labs(title = title, subtitle = subtitle, x = "Year", y = ylab) +
    theme_minimal(base_size = 12)
  
  if (grepl("pct", y_name)) {
    p <- p + scale_y_continuous(labels = function(x) sprintf("%.1f%%", x))
  } else {
    p <- p + scale_y_continuous(labels = scales::label_number())
  }
  
  p

}

# ----------------------------
# Migration / mobility vars (ACS table B07001)
# ----------------------------
mig_vars <- c(
  total_pop_1plus = "B07001_001",
  same_house      = "B07001_002",
  moved_total     = "B07001_017",
  moved_same_cty  = "B07001_018",
  moved_diff_cty  = "B07001_019",
  moved_diff_st   = "B07001_020",
  moved_abroad    = "B07001_021"
)

get_mt_migration <- function(y) {
  get_acs(
    geography = "state",
    state = "MT",
    variables = mig_vars,
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(
      names_from = variable,
      values_from = c(estimate, moe),
      values_fn = sum,
      values_fill = 0
    ) %>%
    mutate(
      year = y,
      region = "Montana",
      
      total_pop_1plus = estimate_total_pop_1plus,
      total_pop_1plus_moe = moe_total_pop_1plus,
      
      moved_total = estimate_moved_total,
      moved_total_moe = moe_moved_total,
      
      moved_same_cty = estimate_moved_same_cty,
      moved_same_cty_moe = moe_moved_same_cty,
      
      moved_diff_cty = estimate_moved_diff_cty,
      moved_diff_cty_moe = moe_moved_diff_cty,
      
      moved_diff_st = estimate_moved_diff_st,
      moved_diff_st_moe = moe_moved_diff_st,
      
      moved_abroad = estimate_moved_abroad,
      moved_abroad_moe = moe_moved_abroad,
      
      pct_moved = 100 * moved_total / pmax(total_pop_1plus, 1),
      pct_moved_same_cty = 100 * moved_same_cty / pmax(total_pop_1plus, 1),
      pct_moved_diff_cty = 100 * moved_diff_cty / pmax(total_pop_1plus, 1),
      pct_moved_diff_st  = 100 * moved_diff_st  / pmax(total_pop_1plus, 1),
      pct_moved_abroad   = 100 * moved_abroad   / pmax(total_pop_1plus, 1),
      
      pct_moved_moe = pct_moe_ratio(moved_total, total_pop_1plus, moved_total_moe, total_pop_1plus_moe),
      pct_moved_same_cty_moe = pct_moe_ratio(moved_same_cty, total_pop_1plus, moved_same_cty_moe, total_pop_1plus_moe),
      pct_moved_diff_cty_moe = pct_moe_ratio(moved_diff_cty, total_pop_1plus, moved_diff_cty_moe, total_pop_1plus_moe),
      pct_moved_diff_st_moe  = pct_moe_ratio(moved_diff_st,  total_pop_1plus, moved_diff_st_moe,  total_pop_1plus_moe),
      pct_moved_abroad_moe   = pct_moe_ratio(moved_abroad,   total_pop_1plus, moved_abroad_moe,   total_pop_1plus_moe)
    ) %>%
    select(year, region,
           pct_moved, pct_moved_moe,
           pct_moved_same_cty, pct_moved_same_cty_moe,
           pct_moved_diff_cty, pct_moved_diff_cty_moe,
           pct_moved_diff_st,  pct_moved_diff_st_moe,
           pct_moved_abroad,   pct_moved_abroad_moe)
}

get_us_migration <- function(y) {
  get_acs(
    geography = "us",
    variables = mig_vars,
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(names_from = variable, values_from = c(estimate, moe), values_fn = sum, values_fill = 0) %>%
    transmute(
      year = y,
      region = "United States",
      
      total_pop_1plus = estimate_total_pop_1plus,
      total_pop_1plus_moe = moe_total_pop_1plus,
      
      moved_total = estimate_moved_total,
      moved_total_moe = moe_moved_total,
      
      moved_same_cty = estimate_moved_same_cty,
      moved_same_cty_moe = moe_moved_same_cty,
      
      moved_diff_cty = estimate_moved_diff_cty,
      moved_diff_cty_moe = moe_moved_diff_cty,
      
      moved_diff_st = estimate_moved_diff_st,
      moved_diff_st_moe = moe_moved_diff_st,
      
      moved_abroad = estimate_moved_abroad,
      moved_abroad_moe = moe_moved_abroad,
      
      pct_moved = 100 * moved_total / pmax(total_pop_1plus, 1),
      pct_moved_same_cty = 100 * moved_same_cty / pmax(total_pop_1plus, 1),
      pct_moved_diff_cty = 100 * moved_diff_cty / pmax(total_pop_1plus, 1),
      pct_moved_diff_st  = 100 * moved_diff_st  / pmax(total_pop_1plus, 1),
      pct_moved_abroad   = 100 * moved_abroad   / pmax(total_pop_1plus, 1),
      
      pct_moved_moe = pct_moe_ratio(moved_total, total_pop_1plus, moved_total_moe, total_pop_1plus_moe),
      pct_moved_same_cty_moe = pct_moe_ratio(moved_same_cty, total_pop_1plus, moved_same_cty_moe, total_pop_1plus_moe),
      pct_moved_diff_cty_moe = pct_moe_ratio(moved_diff_cty, total_pop_1plus, moved_diff_cty_moe, total_pop_1plus_moe),
      pct_moved_diff_st_moe  = pct_moe_ratio(moved_diff_st,  total_pop_1plus, moved_diff_st_moe,  total_pop_1plus_moe),
      pct_moved_abroad_moe   = pct_moe_ratio(moved_abroad,   total_pop_1plus, moved_abroad_moe,   total_pop_1plus_moe)
    ) %>%
    select(year, region,
           pct_moved, pct_moved_moe,
           pct_moved_same_cty, pct_moved_same_cty_moe,
           pct_moved_diff_cty, pct_moved_diff_cty_moe,
           pct_moved_diff_st,  pct_moved_diff_st_moe,
           pct_moved_abroad,   pct_moved_abroad_moe)
}


# ----------------------------
# County demographics pull + derived
# ----------------------------
fetch_mt_county_timeseries <- function(years) {
  purrr::map_df(years, function(y) {
    tidycensus::get_acs(
      geography = "county",
      state = "MT",
      variables = vars,
      year = y,
      survey = "acs1",
      cache_table = TRUE
    ) %>% mutate(year = y)
  })
}

derive_county_indicators_mt <- function(mt_county_data) {
  
  mt_wide <- mt_county_data %>%
    
    dplyr::select(GEOID, NAME, variable, estimate, moe, year) %>%
    
    mutate(estimate = as.numeric(estimate)) %>%
    
    pivot_wider(
      names_from = variable,
      values_from = c(estimate, moe),
      values_fn = list(estimate = sum, moe = sum)
    ) %>%
    janitor::clean_names() 
    
    mutate(
      male = estimate_male,
      moe_male = moe_male,
      female = estimate_female,
      moe_female = moe_female,
      
      edu_total = estimate_edu_total,
      moe_edu_total = moe_edu_total,
      
      edu_bach = estimate_edu_bach,
      moe_edu_bach = moe_edu_bach,
      
      edu_grad = estimate_edu_grad,
      moe_edu_grad = moe_edu_grad,
      
      edu_prof = estimate_edu_prof,
      moe_edu_prof = moe_edu_prof,
      
      edu_doc = estimate_edu_doc,
      moe_edu_doc = moe_edu_doc,
      
      median_income = estimate_median_income,
      median_income_moe = moe_median_income,
      
      median_age = estimate_median_age,
      median_age_moe = moe_median_age
    )
  # ---------------------------
  # COUNTY INDICATORS
  # ---------------------------
  mt_by_county <- mt_wide %>%
    mutate(
      total_pop = male + female,
      
      pct_female = 100 * female / pmax(total_pop, 1),
      
      pct_female_moe = 100 * tidycensus::moe_ratio(
        female,
        pmax(total_pop, 1),
        moe_female,
        tidycensus::moe_sum(moe_male, moe_female)
      ),
      
      bach_total = edu_bach + edu_grad + edu_prof + edu_doc,
      
      bach_total_moe = tidycensus::moe_sum(
        moe_edu_bach,
        tidycensus::moe_sum(
          moe_edu_grad,
          tidycensus::moe_sum(moe_edu_prof, moe_edu_doc)
        )
      ),
      
      pct_bachelor_plus = 100 * bach_total / pmax(edu_total, 1),
      
      pct_bachelor_plus_moe = 100 * tidycensus::moe_ratio(
        bach_total,
        pmax(edu_total, 1),
        bach_total_moe,
        moe_edu_total
      )
    ) %>%
    
    dplyr::select(
      geoid, name, year,
      
      median_income, median_income_moe,
      median_age, median_age_moe,
      
      pct_female, pct_female_moe,
      pct_bachelor_plus, pct_bachelor_plus_moe,
      
      total_pop
    ) %>%
    
    arrange(name, year)
  
  # ---------------------------
  # STATE SUMMARY
  # ---------------------------
  mt_state_summary <- mt_by_county %>%
    group_by(year) %>%
    summarise(
      mean_income = mean(median_income, na.rm = TRUE),
      mean_median_age = mean(median_age, na.rm = TRUE),
      mean_pct_female = mean(pct_female, na.rm = TRUE),
      mean_pct_bachelor_plus = mean(pct_bachelor_plus, na.rm = TRUE),
      .groups = "drop"
    )
  
  # ✅ RETURN EVERYTHING
  list(
    mt_by_county = mt_by_county,
    mt_state_summary = mt_state_summary
  )
}
# ----------------------------
# State-level MT/US with MOE columns
# ----------------------------
get_mt_state_direct <- function(y) {
  
  mt_core <- get_acs(
    geography = "state",
    state = "MT",
    variables = c(median_income = "B19013_001", median_age = "B01002_001"),
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(names_from = variable, values_from = c(estimate, moe), values_fn = sum) %>%
    transmute(
      median_income = estimate_median_income,
      median_income_moe = moe_median_income,
      median_age = estimate_median_age,
      median_age_moe = moe_median_age
    )
  
  mt_gender <- get_acs(
    geography = "state",
    state = "MT",
    variables = c(male = "B01001_002", female = "B01001_026"),
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(names_from = variable, values_from = c(estimate, moe), values_fn = sum) %>%
    transmute(
      male = estimate_male,
      male_moe = moe_male,
      female = estimate_female,
      female_moe = moe_female,
      total_sex = male + female,
      total_sex_moe = tidycensus::moe_sum(male_moe, female_moe),
      pct_female = 100 * female / pmax(total_sex, 1),
      pct_female_moe = 100 * tidycensus::moe_ratio(female, total_sex, female_moe, total_sex_moe)
    ) %>%
    select(pct_female, pct_female_moe)
  
  mt_edu <- get_acs(
    geography = "state",
    state = "MT",
    variables = c(
      edu_total = "B15003_001",
      edu_bach  = "B15003_022",
      edu_grad  = "B15003_023",
      edu_prof  = "B15003_024",
      edu_doc   = "B15003_025"
    ),
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(names_from = variable, values_from = c(estimate, moe), values_fn = sum) %>%
    transmute(
      edu_total = estimate_edu_total,
      edu_total_moe = moe_edu_total,
      bach_plus = estimate_edu_bach + estimate_edu_grad + estimate_edu_prof + estimate_edu_doc,
      bach_plus_moe = tidycensus::moe_sum(
        moe_edu_bach,
        tidycensus::moe_sum(moe_edu_grad, tidycensus::moe_sum(moe_edu_prof, moe_edu_doc))
      ),
      pct_bachelor_plus = 100 * bach_plus / pmax(edu_total, 1),
      pct_bachelor_plus_moe = 100 * tidycensus::moe_ratio(bach_plus, edu_total, bach_plus_moe, edu_total_moe)
    ) %>%
    select(pct_bachelor_plus, pct_bachelor_plus_moe)
  
  bind_cols(tibble(year = y), mt_core, mt_gender, mt_edu) %>% mutate(region = "Montana")
}

get_us_direct <- function(y) {
  
  us_core <- get_acs(
    geography = "us",
    variables = c(median_income = "B19013_001", median_age = "B01002_001"),
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(names_from = variable, values_from = c(estimate, moe), values_fn = sum) %>%
    transmute(
      median_income = estimate_median_income,
      median_income_moe = moe_median_income,
      median_age = estimate_median_age,
      median_age_moe = moe_median_age
    )
  
  us_gender <- get_acs(
    geography = "us",
    variables = c(male = "B01001_002", female = "B01001_026"),
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(names_from = variable, values_from = c(estimate, moe), values_fn = sum) %>%
    transmute(
      male = estimate_male,
      male_moe = moe_male,
      female = estimate_female,
      female_moe = moe_female,
      total_sex = male + female,
      total_sex_moe = tidycensus::moe_sum(male_moe, female_moe),
      pct_female = 100 * female / pmax(total_sex, 1),
      pct_female_moe = 100 * tidycensus::moe_ratio(female, total_sex, female_moe, total_sex_moe)
    ) %>%
    select(pct_female, pct_female_moe)
  
  us_edu <- get_acs(
    geography = "us",
    variables = c(
      edu_total = "B15003_001",
      edu_bach  = "B15003_022",
      edu_grad  = "B15003_023",
      edu_prof  = "B15003_024",
      edu_doc   = "B15003_025"
    ),
    year = y,
    survey = "acs1"
  ) %>%
    select(variable, estimate, moe) %>%
    mutate(across(c(estimate, moe), as.numeric)) %>%
    pivot_wider(names_from = variable, values_from = c(estimate, moe), values_fn = sum) %>%
    transmute(
      edu_total = estimate_edu_total,
      edu_total_moe = moe_edu_total,
      bach_plus = estimate_edu_bach + estimate_edu_grad + estimate_edu_prof + estimate_edu_doc,
      bach_plus_moe = tidycensus::moe_sum(
        moe_edu_bach,
        tidycensus::moe_sum(moe_edu_grad, tidycensus::moe_sum(moe_edu_prof, moe_edu_doc))
      ),
      pct_bachelor_plus = 100 * bach_plus / pmax(edu_total, 1),
      pct_bachelor_plus_moe = 100 * tidycensus::moe_ratio(bach_plus, edu_total, bach_plus_moe, edu_total_moe)
    ) %>%
    select(pct_bachelor_plus, pct_bachelor_plus_moe)
  
  bind_cols(tibble(year = y), us_core, us_gender, us_edu) %>% mutate(region = "United States")
}



# ----------------------------
# FRED population helpers
# ----------------------------
mt_url <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id=MTPOP"
us_url <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id=POPTOTUSA647NWDB"

fred_pop_series <- function(url, value_col, region, multiply_by = 1) {
  df <- readr::read_csv(url, show_col_types = FALSE)
  date_col <- names(df)[1]
  df %>%
    mutate(
      year = as.integer(substr(.data[[date_col]], 1, 4)),
      population = .data[[value_col]] * multiply_by,
      region = region
    ) %>%
    select(year, population, region) %>%
    filter(!is.na(year), !is.na(population))
}


# ----------------------------
# Caching
# ----------------------------
app_dir <- getwd()
cache_dir <- file.path(app_dir, "cache")
if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)

cache_county_rds   <- file.path(cache_dir, "mt_county_acs1_2009_2023_no2020.rds")
cache_state_rds    <- file.path(cache_dir, "mt_us_state_acs1_2009_2023_no2020_with_moe.rds")
cache_mig_rds      <- file.path(cache_dir, "mt_us_migration_b07001_acs1_2009_2023_no2020.rds")
cache_shape_rds    <- file.path(cache_dir, "mt_counties_shape_cb2021.rds")

#helpers

fmt_est_moe <- function(est, moe, metric_name) {
  est <- as.numeric(est)[1]
  moe <- as.numeric(moe)[1]
  
  if (is.na(est)) return("NA")
  
  if (metric_name == "median_income") {
    return(paste0(scales::dollar(est), " (± ", scales::dollar(moe), ")"))
  }
  
  paste0(sprintf("%.2f", est), " (± ", sprintf("%.2f", moe), ")")
}

get_gap_label_df <- function(df, metrics_tbl) {
  purrr::map_dfr(seq_len(nrow(metrics_tbl)), function(i) {
    metric_key <- metrics_tbl$metric[i]
    metric_lab <- metrics_tbl$label[i]
    moe_key <- metrics_tbl$moe_col[i]
    
    d_metric <- df %>%
      select(year, region, value = all_of(metric_key), moe = all_of(moe_key)) %>%
      filter(!is.na(value), !is.na(moe))
    
    if (nrow(d_metric) == 0) return(tibble())
    
    us_19 <- d_metric %>% filter(region == "United States", year == 2019) %>% slice(1)
    us_21 <- d_metric %>% filter(region == "United States", year == 2021) %>% slice(1)
    mt_19 <- d_metric %>% filter(region == "Montana", year == 2019) %>% slice(1)
    mt_21 <- d_metric %>% filter(region == "Montana", year == 2021) %>% slice(1)
    
    us_p <- NA_real_
    mt_p <- NA_real_
    
    if (nrow(us_19) > 0 && nrow(us_21) > 0 &&
        !is.na(us_19$value) && !is.na(us_21$value) &&
        !is.na(us_19$moe) && !is.na(us_21$moe)) {
      us_p <- z_test_diff_moe(us_19$value, us_19$moe, us_21$value, us_21$moe)$p_value
    }
    
    if (nrow(mt_19) > 0 && nrow(mt_21) > 0 &&
        !is.na(mt_19$value) && !is.na(mt_21$value) &&
        !is.na(mt_19$moe) && !is.na(mt_21$moe)) {
      mt_p <- z_test_diff_moe(mt_19$value, mt_19$moe, mt_21$value, mt_21$moe)$p_value
    }
    
    y_top <- max(d_metric$value, na.rm = TRUE)
    x_left <- min(d_metric$year, na.rm = TRUE) + 0.15
    
    tibble(
      variable = metric_lab,
      x = x_left,
      y = y_top,
      label = paste0(
        "2019 vs 2021 p-values\n",
        "US: ", fmt_p(us_p), "\n",
        "Montana: ", fmt_p(mt_p)
      )
    )
  })
}
# ----------------------------
# UI
# ----------------------------
ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  div(
    style = "padding: 16px 0 4px 0;",
    h2("An Analysis of Migration and Demographic Trends in Montana"),
    p(
      style = "color:#3b3b3b;",
      "   "
    )
  ),
    
    navset_card_tab(
      id = "main_tab",
      
      # ---------------------------------------------------
      # 1️⃣ Event analysis: COVID / Yellowstone period
      # ---------------------------------------------------
      nav_panel(
        "Montana 2019 vs 2021 Comparison",
        card_header(
          tagList(
            
            h3("2019 vs 2021: Short-Term Changes in Montana"),
            
            p(
              style = "margin:0; color:#3b3b3b; font-size:15px;",
              "This section examines how migration and demographic patterns changed between 2019 (pre-COVID) and 2021 (post-disruption). 
       The goal is to determine whether Montana experienced statistically meaningful shifts during this period."
            ),
            
            p(
              style = "margin:6px 0 0 0; color:#6b6b6b; font-size:14px;",
              strong("How to interpret: "),
              "Highlighted years (2019 and 2021) show the key comparison. P-values indicate whether observed changes are statistically significant."
            )
            
          )
        ),
          card_body(
            tagList(
            
            h5("Select Data and Geography"),
            p(
              style = "font-size:13px; color:#6b6b6b;",
              "Choose whether to view migration or demographic patterns, and select the geographic area of interest."
            ),
            
            br()
          ),
            
            fluidRow(
              column(
                6,
                selectInput(
                  "opening_type",
                  "Data type",
                  choices = c("Migration", "Demographics"),
                  selected = "Migration"
                )
              ),
              column(
                6,
                selectInput(
                  "opening_geo",
                  "Geography",
                  choices = c(
                    "Montana" = "mt",
                    "Gallatin County" = "gall",
                    "Yellowstone County" = "yell"
                  ),
                  selected = "mt"
                )
              )
            ),
            br(),
          h5("Visualization"),
          
            conditionalPanel(
              condition = "input.opening_type == 'Demographics'",
              
              selectInput(
                "opening_demo_var",
                "Demographic variable",
                choices = c(
                  "Median Income" = "median_income",
                  "Median Age" = "median_age",
                  "% Female" = "pct_female",
                  "% Bachelor's Degree+" = "pct_bachelor_plus"
                ),
                selected = "median_income"
              )
            ),
            # -------------------------------
            # MONTANA (Migration)
            # -------------------------------
            conditionalPanel(
              condition = "input.opening_type == 'Migration' && input.opening_geo == 'mt'",
              
              fluidRow(
                column(6, plotOutput("opening_mt_pct", height = 380)),
                column(6, plotOutput("opening_mt_n", height = 380))
              )
            ),
            
            # -------------------------------
            # GALLATIN
            # -------------------------------
            conditionalPanel(
              condition = "input.opening_type == 'Migration' && input.opening_geo == 'gall'",
              
              fluidRow(
                column(6, plotOutput("opening_gall_pct", height = 380)),
                column(6, plotOutput("opening_gall_n", height = 380))
              )
            ),
            
            # -------------------------------
            # YELLOWSTONE
            # -------------------------------
            conditionalPanel(
              condition = "input.opening_type == 'Migration' && input.opening_geo == 'yell'",
              
              fluidRow(
                column(6, plotOutput("opening_yell_pct", height = 380)),
                column(6, plotOutput("opening_yell_n", height = 380))
              )
            ),
            
            br(),

            # -------------------------------
            # DEMOGRAPHICS (Montana only)
            # -------------------------------
            conditionalPanel(
              condition = "input.opening_type == 'Demographics'",
              
              fluidRow(
                column(12, plotOutput("opening_demo_plot", height = 420))
              )
            ),
            br(),
            h5("Key Takeaway"),
            htmlOutput("opening_fourplot_writeup")
          )
        )
      ,
      
      # ---------------------------------------------------
      # ⃣2 Montana vs US trends
      # ---------------------------------------------------
      nav_panel(
        "Montana vs United States: 2019 vs 2021 comparison",
        card(
          card_header(
            tagList(
              h4("Montana vs United States comparison (2019 vs 2021)"),
              p(
                style = "margin:0;color:#3b3b3b;",
                "This section examines how migration and demographic patterns in Montana compare to those in the United States between 2019 and 2021, focusing on whether these differences are statistically meaningful."
              )
            )
          ),
          
          card_body(
            
            # ----------------------------------
            # CONTROLS
            # ----------------------------------
            fluidRow(
              column(
                6,
                selectInput(
                  "mtus_type",
                  "Data type",
                  choices = c("Migration", "Demographics"),
                  selected = "Demographics"
                )
              ),
              
              column(
                6,
                uiOutput("mtus_var_ui")
              )
            ),
            
            br(),
            
            # ----------------------------------
            # MAIN PLOT
            # ----------------------------------
            plotOutput("mtus_plot", height = 400),
            
            br(),
            
            # ----------------------------------
            # TABLE + BAR CHART FIRST
            # ----------------------------------
            uiOutput("mtus_bottom_ui"),
            
            br(),
            
            # ----------------------------------
            # KEY TAKEAWAYS LAST
            # ----------------------------------
            h5("Key Takeaways"),
            htmlOutput("mtus_writeup")
          )
        )
      ),
 
      # ---------------------------------------------------
      # 3️⃣ Montana vs US long-run trends
      # ---------------------------------------------------
      nav_panel(
        "Montana vs United States (Long-run)",
        card(
          card_header(
            tagList(
              h4("Montana vs United States long-run trends"),
              p(
                style = "margin:0;color:#3b3b3b;",
                "This tab compares long-run trends (2009–2023) for Montana and the United States, focusing on slope differences rather than short-term shocks. Migration measures represent the share of current residents who lived elsewhere one year ago (inflows, not outflows)."
              )
            )
          ),
          
          card_body(
            
            # ----------------------------------
            # CONTROLS (ONLY ONE DROPDOWN)
            # ----------------------------------
            fluidRow(
              column(
                12,
                selectInput(
                  "mtus_long_type",
                  "Data type",
                  choices = c("Migration", "Demographics"),
                  selected = "Demographics"
                )
              )
            ),
            
            br(),
            
            # ----------------------------------
            # MULTI-PLOT GRID
            # ----------------------------------
            uiOutput("mtus_long_multi_ui"),
            
            br(),
            
            h5("Key Takeaways"),
            uiOutput("mtus_long_takeaway")
            
            
          )
        )
      ),
    
 
      
      # ---------------------------------------------------
      # ⃣4 Long-run population trends
      # ---------------------------------------------------
      nav_panel(
        "Population (FRED)",
        card(
          card_header(
            tagList(
              h4("How Montana’s Population Has Changed Over Time"),
              p(
                style="margin:0;color:#3b3b3b;",
                "This section shows how Montana’s population has grown compared to the United States since 1976. Use the dropdown to explore total population, growth over time, or Montana’s share of the U.S. population."
              )
            )
          ),
          card_body(
            
            selectInput(
              "pop_view",
              "View",
              choices = c(
                "Percent change from 1976" = "pct",
                "Standardized Population Growth" = "level",
                "Montana share of US" = "share"
              ),
              selected = "pct"
            ),
            
            br(),
            
            
            plotOutput("fred_pop_plot", height = 500),
            
            br(),
            
            h5("Key Takeaways"),
            uiOutput("fred_takeaway")
            
          )
        )
      )


    )   # closes navset_card_tab
    
  )   # closes layout_sidebar
  
  # closes fluidPage

z_test_diff_in_diff <- function(mt19, mt19_moe, mt21, mt21_moe,
                                us19, us19_moe, us21, us21_moe) {
  
  # Convert MOE → SE
  se_mt19 <- mt19_moe / 1.96
  se_mt21 <- mt21_moe / 1.96
  se_us19 <- us19_moe / 1.96
  se_us21 <- us21_moe / 1.96
  
  # Differences
  diff_mt <- mt21 - mt19
  diff_us <- us21 - us19
  diff_diff <- diff_mt - diff_us
  
  # Combined SE
  se_total <- sqrt(se_mt19^2 + se_mt21^2 + se_us19^2 + se_us21^2)
  
  # Safety check
  if (length(se_total) != 1 || any(is.na(se_total)) || se_total == 0) {
    return(tibble(diff = NA_real_, p_value = NA_real_))
  }
  
  # Z-test
  z <- diff_diff / se_total
  
  # ✅ FIXED p-value
  p <- 2 * pnorm(-abs(z))
  
  tibble(
    diff = diff_diff,
    p_value = p
  )
}
# ----------------------------
# Server
# ----------------------------
server <- function(input, output, session) {
  
 
  
  # 🔥 ADD THIS RIGHT HERE
  get_2019_2021_tests <- function(df, var, moe) {
    us_19 <- df %>% dplyr::filter(region == "United States", year == 2019) %>% dplyr::slice(1)
    us_21 <- df %>% dplyr::filter(region == "United States", year == 2021) %>% dplyr::slice(1)
    mt_19 <- df %>% dplyr::filter(region == "Montana", year == 2019) %>% dplyr::slice(1)
    mt_21 <- df %>% dplyr::filter(region == "Montana", year == 2021) %>% dplyr::slice(1)
    
    mt19_val <- as.numeric(mt_19[[var]])[1]
    mt21_val <- as.numeric(mt_21[[var]])[1]
    us19_val <- as.numeric(us_19[[var]])[1]
    us21_val <- as.numeric(us_21[[var]])[1]
    
    mt19_moe <- as.numeric(mt_19[[moe]])[1]
    mt21_moe <- as.numeric(mt_21[[moe]])[1]
    us19_moe <- as.numeric(us_19[[moe]])[1]
    us21_moe <- as.numeric(us_21[[moe]])[1]
    
    mt_p <- z_test_diff_moe(mt19_val, mt19_moe, mt21_val, mt21_moe)$p_value
    us_p <- z_test_diff_moe(us19_val, us19_moe, us21_val, us21_moe)$p_value
    diff_p <- z_test_diff_in_diff(
      mt19_val, mt19_moe,
      mt21_val, mt21_moe,
      us19_val, us19_moe,
      us21_val, us21_moe
    )$p_value
    
    list(mt = mt_p, us = us_p, diff = diff_p)
  }
  
  output$mtus_writeup <- renderUI({
    
    HTML("
 (Montana vs United States, 2019–2021):<br><br>

• Montana experienced a larger increase in overall mobility than the United States, with % moved (any) rising by +2.88 pp compared to +0.89 pp nationally (p = 0.002).<br><br>

• Migration from abroad increased in Montana but remained flat nationally, indicating a distinct shift toward international inflows in Montana (p < 0.001).<br><br>

• Movement within the state (different county) increased more in Montana than in the U.S., suggesting stronger internal migration patterns (p = 0.036).<br><br>

• Median household income increased significantly in both regions, but Montana’s growth exceeded the national trend by about $2,100 (p = 0.029).<br><br>

• Demographic changes were more mixed, with Montana’s median age decreasing slightly while the U.S. increased, representing a significant divergence between the two (p = 0.002).
")
    
  })
  
  #has_key <- reactive(nzchar(Sys.getenv("CENSUS_API_KEY")))
  data_bundle <- reactiveVal(NULL)
  
  observeEvent(TRUE, {
    
    
    withProgress(message = "Loading dashboard data…", value = 0, {
      
      incProgress(0.3, detail = "Loading county data…")
      
      if (file.exists(cache_shape_rds)) {
        mt_counties_sf <- readRDS(cache_shape_rds)
      } else {
        stop("Missing cache_shape_rds")
      }
      
      if (file.exists(cache_county_rds)) {
        county_raw <- readRDS(cache_county_rds)
      } else {
        stop("Missing cache_county_rds")
      }
      
      county_derived <- derive_county_simple(county_raw)
      
      incProgress(0.6, detail = "Loading MT vs US data…")
      
      if (file.exists(cache_state_rds)) {
        mt_us <- readRDS(cache_state_rds)
      } else {
        stop("Missing cache_state_rds")
      }
      
      if (file.exists(cache_mig_rds)) {
        mt_us_mig <- readRDS(cache_mig_rds)
      } else {
        stop("Missing cache_mig_rds")
      }
      
      incProgress(0.8, detail = "Finalizing…")
      
      mt_us <- mt_us %>%
        left_join(mt_us_mig, by = c("region", "year"))
      
      data_bundle(list(
        mt_counties_sf = mt_counties_sf,
        mt_by_county = county_derived,
        mt_state_summary = NULL,
        mt_us = mt_us
      ))
      
      county_names <- sort(unique(county_derived$name))
      updateSelectizeInput(
        session, "counties",
        choices = county_names,
        selected = c("Gallatin County, Montana", "Yellowstone County, Montana"),
        server = TRUE
      )
      
      incProgress(1)
    })
  }, once = TRUE)
  
  # ----------------------------
  # Opening-tab reactives
  # ----------------------------
  opening_mt_mob <- reactive({
    get_mt_out_of_state(years_opening)
  })
  
  opening_gall <- reactive({
    get_county_outside_county("Gallatin County", years_opening)
  })
  
  opening_yell <- reactive({
    get_county_outside_county("Yellowstone County", years_opening)
  })
  
  # ----------------------------
  # Filters (removed year window)
  # ----------------------------
  mt_by_county_f <- reactive({
    req(data_bundle())
    data_bundle()$mt_by_county
  })
  
  mt_state_sum_f <- reactive({
    req(data_bundle())
    data_bundle()$mt_state_summary
  })
  
  mt_us_f <- reactive({
    req(data_bundle())
    data_bundle()$mt_us
  })
  
  mt_us_mig_f <- reactive({
    req(data_bundle())
    data_bundle()$mt_us_mig
  })
  
  # ----------------------------
  # Opening tab plots
  # ----------------------------
  output$opening_demo_plot <- renderPlot({
    
    req(data_bundle()$mt_by_county)
    
    var <- input$opening_demo_var
    
    label <- switch(
      var,
      "median_income" = "Median Household Income",
      "median_age" = "Median Age",
      "pct_female" = "% Female",
      "pct_bachelor_plus" = "% Bachelor's Degree or Higher"
    )
    
    # ---------------------------
    # MONTANA (keep original function)
    # ---------------------------
    if (input$opening_geo == "mt") {
      
      df <- data_bundle()$mt_us %>%
        dplyr::filter(region == "Montana")
      
      moe <- paste0(var, "_moe")
      
      plot_time_series_with_test(
        df,
        y = var,
        y_moe = moe,
        title = paste("Montana:", label),
        subtitle = "2019 vs 2021 comparison (MOE-adjusted)",
        ylab = label
      )
      
    } else {
      
      # ---------------------------
      # COUNTY ONLY (simple + safe)
      # ---------------------------
      county_name <- ifelse(
        input$opening_geo == "gall",
        "Gallatin County, Montana",
        "Yellowstone County, Montana"
      )
      
      df <- data_bundle()$mt_by_county %>%
        dplyr::filter(name == county_name)
      moe <- paste0(var, "_moe")
      
      test <- z_test_diff(
        est1 = df %>% filter(year == 2019) %>% pull(.data[[var]]),
        moe1 = df %>% filter(year == 2019) %>% pull(.data[[moe]]),
        est2 = df %>% filter(year == 2021) %>% pull(.data[[var]]),
        moe2 = df %>% filter(year == 2021) %>% pull(.data[[moe]])
      )
      
      ggplot(df, aes(x = year, y = .data[[var]])) +
        
        # main line
        geom_line(color = "black", linewidth = 1.2) +
        geom_point(color = "black", size = 2) +
        
        # vertical dashed line at 2020 (match Montana)
        geom_vline(xintercept = 2020, linetype = "dashed", color = "black") +
        
        # highlight 2019 and 2021 points
        geom_point(
          data = df %>% dplyr::filter(year %in% c(2019, 2021)),
          aes(x = year, y = .data[[var]]),
          color = "red",
          size = 3
        ) +
        geom_errorbar(
          aes(
            ymin = .data[[var]] - .data[[moe]],
            ymax = .data[[var]] + .data[[moe]]
          ),
          width = 0.2,
          alpha = 0.5
        ) +
        
        # red segment connecting 2019 → 2021
        geom_line(
          data = df %>% dplyr::filter(year %in% c(2019, 2021)),
          aes(x = year, y = .data[[var]]),
          color = "red",
          linewidth = 1.2
        ) +
        
        labs(
          title = paste(county_name, ":", label),
          subtitle = "2019 vs 2021 comparison",
          x = "Year",
          y = label
        ) + 
        annotate(
          "text",
          x = 2014,
          y = max(df[[var]], na.rm = TRUE),
          label = paste0(
            "Δ = ", round(test$diff, 2),
            "\n p = ", round(test$p_value, 3)
          ),
          hjust = 0
        ) +
        
        theme_minimal(base_size = 14)
    }
  })
  
  output$opening_mt_pct <- renderPlot({
    mt_mob <- opening_mt_mob()
    
    plot_time_series_with_test(
      mt_mob,
      y = "out_state_pct",
      y_moe = "out_state_pct_moe",
      title = "Montana: Percentage who lived in a different state 1 year ago",
      subtitle = "ACS 1-year; error bars are 95% MOE; dashed line marks 2020",
      ylab = "Percent"
    )
  })
  
  output$opening_mt_n <- renderPlot({
    
    # ----------------------------
    # DATA FOR PLOTTING (Montana only)
    # ----------------------------
    mt_mob <- opening_mt_mob()
    
    if (is.null(mt_mob) || nrow(mt_mob) == 0 || !"out_state_n" %in% names(mt_mob)) {
      return(
        ggplot() +
          annotate("text", x = 0, y = 0, label = "Data not available (API issue). Try rerunning.", size = 5) +
          theme_void()
      )
    }
    
    # ----------------------------
    # DATA FOR MT vs US COMPARISON
    # ----------------------------
    df_us <- data_bundle()$mt_us %>%
      dplyr::filter(region %in% c("Montana", "United States"))
    print(names(df_us))
    
    mt <- df_us %>% dplyr::filter(region == "Montana")
    us <- df_us %>% dplyr::filter(region == "United States")
    
    mt19 <- mt %>% dplyr::filter(year == 2019)
    mt21 <- mt %>% dplyr::filter(year == 2021)
    us19 <- us %>% dplyr::filter(year == 2019)
    us21 <- us %>% dplyr::filter(year == 2021)
    
    mt_test <- z_test_diff_moe(
      mt19$pct_moved_diff_st, mt19$pct_moved_diff_st_moe,
      mt21$pct_moved_diff_st, mt21$pct_moved_diff_st_moe
    )
    
    us_test <- z_test_diff_moe(
      us19$pct_moved_diff_st, us19$pct_moved_diff_st_moe,
      us21$pct_moved_diff_st, us21$pct_moved_diff_st_moe
    )
    
    dd_test <- z_test_diff_in_diff(
      mt19$pct_moved_diff_st, mt19$pct_moved_diff_st_moe,
      mt21$pct_moved_diff_st, mt21$pct_moved_diff_st_moe,
      us19$pct_moved_diff_st, us19$pct_moved_diff_st_moe,
      us21$pct_moved_diff_st, us21$pct_moved_diff_st_moe
    )
    # ----------------------------
    # PLOT
    # ----------------------------
    plot_time_series_with_test(
      mt_mob,
      y = "out_state_n",
      y_moe = "out_state_n_moe",
      title = "Montana: Number who lived in a different state 1 year ago",
      subtitle = "ACS 1-year; error bars are 95% MOE; dashed line marks 2020",
      ylab = "People",
      

    )
  })  
  output$opening_gall_pct <- renderPlot({
    gall <- opening_gall()
    
    plot_time_series_with_test(
      gall,
      y = "outside_pct",
      y_moe = "outside_pct_moe",
      title = "Gallatin County: Share who lived outside the county 1 year ago",
      subtitle = "Outside county = different county (MT) + different state; 95% MOE; 2020 dashed",
      ylab = "Percent"
    )
  })
  
  output$opening_gall_n <- renderPlot({
    gall <- opening_gall()
    
    plot_time_series_with_test(
      gall,
      y = "outside_n",
      y_moe = "outside_n_moe",
      title = "Gallatin County: Number who lived outside the county 1 year ago",
      subtitle = "Outside county = different county (MT) + different state; 95% MOE",
      ylab = "People"
    )
  })
  
  output$opening_yell_pct <- renderPlot({
    yell <- opening_yell()
    
    plot_time_series_with_test(
      yell,
      y = "outside_pct",
      y_moe = "outside_pct_moe",
      title = "Yellowstone County: Share who lived outside the county 1 year ago",
      subtitle = "Outside county = different county (MT) + different state; 95% MOE; 2020 dashed",
      ylab = "Percent"
    )
  })
  
  output$opening_yell_n <- renderPlot({
    yell <- opening_yell()
    
    plot_time_series_with_test(
      yell,
      y = "outside_n",
      y_moe = "outside_n_moe",
      title = "Yellowstone County: Number who lived outside the county 1 year ago",
      subtitle = "Outside county = different county (MT) + different state; 95% MOE",
      ylab = "People"
    )
  })
  
  output$opening_fourplot_writeup <- renderUI({
    mt_mob <- opening_mt_mob()
    gall   <- opening_gall()
    yell   <- opening_yell()
    
    mt_pct_test <- z_test_diff(
      est1 = mt_mob %>% filter(year == 2019) %>% pull(out_state_pct) %>% .[1],
      moe1 = mt_mob %>% filter(year == 2019) %>% pull(out_state_pct_moe) %>% .[1],
      est2 = mt_mob %>% filter(year == 2021) %>% pull(out_state_pct) %>% .[1],
      moe2 = mt_mob %>% filter(year == 2021) %>% pull(out_state_pct_moe) %>% .[1]
    )
    
    gall_test <- z_test_diff(
      est1 = gall %>% filter(year == 2019) %>% pull(outside_pct) %>% .[1],
      moe1 = gall %>% filter(year == 2019) %>% pull(outside_pct_moe) %>% .[1],
      est2 = gall %>% filter(year == 2021) %>% pull(outside_pct) %>% .[1],
      moe2 = gall %>% filter(year == 2021) %>% pull(outside_pct_moe) %>% .[1]
    )
    
    yell_test <- z_test_diff(
      est1 = yell %>% filter(year == 2019) %>% pull(outside_pct) %>% .[1],
      moe1 = yell %>% filter(year == 2019) %>% pull(outside_pct_moe) %>% .[1],
      est2 = yell %>% filter(year == 2021) %>% pull(outside_pct) %>% .[1],
      moe2 = yell %>% filter(year == 2021) %>% pull(outside_pct_moe) %>% .[1]
    )
    
    HTML("
Key Takeaways (2019–2021):<br><br>

• Migration from different states decreased in Montana, indicating reduced interstate movement during this period.<br><br>

• County patterns differ, with Gallatin County showing a meaningful increase in movement while Yellowstone County remains relatively stable.<br><br>

• Median household income increased significantly across Montana and at the county level, reflecting strong economic growth.<br><br>

• Differences between count and percentage measures suggest that some changes are driven by population growth rather than shifts in migration behavior alone.
")
    
  })
  

  
  # ----------------------------
  # Big Picture KPI cards (Montana only)
  # ----------------------------
  output$kpis <- renderUI({
    df <- mt_state_sum_f()
    req(nrow(df) > 1)
    
    v <- input$focus_var
    metric_label <- label_map[[v]]
    
    state_col <- switch(
      v,
      median_income = "mean_income",
      median_age = "mean_median_age",
      pct_female = "mean_pct_female",
      pct_bachelor_plus = "mean_pct_bachelor_plus"
    )
    
    start_val <- df[[state_col]][1]
    end_val   <- df[[state_col]][nrow(df)]
    start_year <- df$year[1]
    end_year   <- df$year[nrow(df)]
    pct <- ifelse(!is.na(start_val) && start_val != 0, (end_val / start_val - 1) * 100, NA_real_)
    
    fmt <- function(x) {
      if (v == "median_income") dollar(x)
      else if (v %in% c("pct_female", "pct_bachelor_plus")) percent(x / 100)
      else comma(x)
    }
    
    layout_column_wrap(
      width = 1/3,
      card(card_body(h4(metric_label), h6("Start of window"), h3(fmt(start_val)),
                     p(style="margin:0;color:#3b3b3b;", start_year))),
      card(card_body(h4(metric_label), h6("End of window"), h3(fmt(end_val)),
                     p(style="margin:0;color:#3b3b3b;", end_year))),
      card(card_body(h4(metric_label), h6("Change"),
                     h3(ifelse(is.na(pct), "—", paste0(round(pct, 1), "%"))),
                     p(style="margin:0;color:#3b3b3b;", "Context cue (not causal).")))
    )
  })
  
  output$mt_facets <- renderPlot({
    df <- mt_state_sum_f()
    req(nrow(df) > 1)
    
    plot_df <- df %>%
      transmute(
        year,
        median_income = mean_income,
        median_age = mean_median_age,
        pct_female = mean_pct_female,
        pct_bachelor_plus = mean_pct_bachelor_plus
      ) %>%
      pivot_longer(-year, names_to = "variable", values_to = "value")
    
    if (input$view_mode == "single") {
      plot_df <- plot_df %>% filter(variable == input$focus_var)
    }
    
    plot_df <- plot_df %>% mutate(variable_lab = recode(variable, !!!label_map))
    
    p <- ggplot(plot_df, aes(x = year, y = value)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      labs(
        title = if (input$view_mode == "single") paste0("Montana: ", label_map[[input$focus_var]]) else "Montana Statewide Pattern (County-averaged indicators)",
        subtitle = if (input$view_mode == "single") "Story mode: one metric at a time for clarity." else "All metrics at once for scanning patterns.",
        x = "Year", y = NULL
      ) +
      theme_story()
    
    if (input$view_mode == "all") {
      p <- p + facet_wrap(~ variable_lab, scales = "free_y", ncol = 2)
    }
    if (isTRUE(input$show_smooth)) {
      p <- p + geom_smooth(method = "lm", se = TRUE, linetype = "dashed", color = "black")
    }
    p
  }, res = 110)
  


  # ----------------------------
  # MT vs US plot (demographics facets)
  # ----------------------------
  output$mt_vs_us_all <- renderPlot({
    df <- mt_us_f()
    req(nrow(df) > 5)
    
    metrics_tbl <- tibble::tribble(
      ~metric,             ~label,                         ~moe_col,
      "median_income",     "Median Household Income",      "median_income_moe",
      "median_age",        "Median Age",                   "median_age_moe",
      "pct_female",        "% Female",                     "pct_female_moe",
      "pct_bachelor_plus", "% Bachelor's Degree or Higher","pct_bachelor_plus_moe"
    )
    
    mt_us_long <- df %>%
      select(
        year, region,
        median_income, median_age, pct_female, pct_bachelor_plus
      ) %>%
      pivot_longer(
        cols = -c(year, region),
        names_to = "metric",
        values_to = "value"
      ) %>%
      mutate(variable = recode(metric, !!!setNames(metrics_tbl$label, metrics_tbl$metric)))
    
    ann_df <- get_gap_label_df(df, metrics_tbl)
    
    p <- ggplot(mt_us_long, aes(x = year, y = value)) +
      geom_line(aes(color = region, group = region), linewidth = 1.2) +
      geom_point(aes(color = region), size = 2) +
      geom_vline(xintercept = c(2019, 2021), linetype = "dashed", linewidth = 0.7) +
      facet_wrap(~ variable, scales = "free_y", ncol = 2) +
      labs(
        title = "Montana vs United States: Demographic Trends",
        subtitle = "Each facet includes MOE-aware p-values for the 2019 vs 2021 comparison.",
        x = "Year", y = NULL, color = "Region", fill = "Region"
      ) +
      theme_story() +
      geom_label(
        data = ann_df,
        aes(x = x, y = y, label = label),
        inherit.aes = FALSE,
        hjust = 0,
        vjust = 1,
        size = 3.0,
        alpha = 0.9,
        label.size = 0.2
      )
    
    if (isTRUE(input$show_smooth_mtus_all)) {
      p <- p + geom_smooth(
        aes(group = region, color = region, fill = region),
        method = "lm",
        se = TRUE,
        linetype = "dashed",
        alpha = 0.18
      )
    }
    
    if (isTRUE(input$show_event_lines_mtus)) {
      p <- add_event_markers(p)
    }
    
    p
  }, res = 110)
  
  # ----------------------------
  # Trend tests table
  # ----------------------------
  output$mtus_all_pvals <- renderTable({
    df <- mt_us_f()
    req(nrow(df) > 5)
    
    long <- df %>%
      select(year, region, median_income, median_age, pct_female, pct_bachelor_plus) %>%
      pivot_longer(cols = -c(year, region), names_to = "variable", values_to = "value") %>%
      filter(!is.na(value))
    
    out <- long %>%
      group_by(variable) %>%
      group_modify(~{
        d <- .x
        mt <- d %>% filter(region == "Montana")
        us <- d %>% filter(region == "United States")
        
        mt_p <- if (nrow(mt) >= 2) tidy(lm(value ~ year, data = mt)) %>% filter(term == "year") %>% pull(p.value) else NA_real_
        us_p <- if (nrow(us) >= 2) tidy(lm(value ~ year, data = us)) %>% filter(term == "year") %>% pull(p.value) else NA_real_
        
        m_int <- lm(value ~ year * region, data = d)
        int_p <- tidy(m_int) %>%
          filter(stringr::str_detect(term, "year:region")) %>%
          slice(1) %>%
          pull(p.value)
        
        tibble(
          mt_slope_p = mt_p,
          us_slope_p = us_p,
          interaction_p = int_p,
          f2 = cohen_f2(m_int)
        )
      }) %>%
      ungroup() %>%
      mutate(
        variable = recode(variable, !!!label_map),
        mt_slope_p = signif(mt_slope_p, 3),
        us_slope_p = signif(us_slope_p, 3),
        interaction_p = signif(interaction_p, 3),
        f2 = round(f2, 3)
      ) %>%
      arrange(variable)
    
    out
  })
  
  # ----------------------------
  # COVID gap MOE-aware tests
  # ----------------------------
  output$covid_gap_moe_tests <- renderTable({
    df <- mt_us_f()
    req(nrow(df) > 0)
    
    df_2y <- df %>%
      filter(year %in% c(2019, 2021))
    
    validate(
      need(all(c(2019, 2021) %in% df_2y$year),
           "Need both 2019 and 2021 in the current year window.")
    )
    
    metrics <- tribble(
      ~metric,             ~label,                         ~moe_col,
      "median_age",        "Median Age",                   "median_age_moe",
      "pct_female",        "% Female",                     "pct_female_moe",
      "median_income",     "Median Household Income",      "median_income_moe",
      "pct_bachelor_plus", "% Bachelor's Degree or Higher","pct_bachelor_plus_moe"
    )
    
    # ----------------------------
    # STEP 1: Compute MT + US changes (your existing logic)
    # ----------------------------
    out <- df_2y %>%
      select(
        year, region,
        median_age, median_age_moe,
        pct_female, pct_female_moe,
        median_income, median_income_moe,
        pct_bachelor_plus, pct_bachelor_plus_moe
      ) %>%
      group_by(region) %>%
      group_modify(~{
        d <- .x
        
        map_dfr(1:nrow(metrics), function(i) {
          m <- metrics[i, ]
          
          d19 <- d %>% filter(year == 2019) %>% slice(1)
          d21 <- d %>% filter(year == 2021) %>% slice(1)
          
          est19 <- d19[[m$metric]]
          moe19 <- d19[[m$moe_col]]
          est21 <- d21[[m$metric]]
          moe21 <- d21[[m$moe_col]]
          
          test <- z_test_diff_moe(est19, moe19, est21, moe21)
          
          tibble(
            region = d$region[1],
            metric = m$label,
            metric_key = m$metric,
            est_2019 = est19,
            moe_2019 = moe19,
            est_2021 = est21,
            moe_2021 = moe21,
            diff_2021_minus_2019 = test$diff,
            p_value = test$p_value
          )
        })
      }) %>%
      ungroup()
    
    # ----------------------------
    # STEP 2: Compute diff-in-diff (MT vs US)
    # ----------------------------
    diff_vs_us <- out %>%
      mutate(region = ifelse(region == "United States", "US", region)) %>%
      select(region, metric, metric_key,
             est_2019, moe_2019, est_2021, moe_2021) %>%
      pivot_wider(
        names_from = region,
        values_from = c(est_2019, moe_2019, est_2021, moe_2021),
        names_sep = "_"
      ) %>%
      mutate(
        diff_vs_us = (est_2021_Montana - est_2019_Montana) -
          (est_2021_US - est_2019_US),
        
        diff_vs_us_p = pmap_dbl(
          list(
            est_2019_Montana, moe_2019_Montana,
            est_2021_Montana, moe_2021_Montana,
            est_2019_US, moe_2019_US,
            est_2021_US, moe_2021_US
          ),
          ~ z_test_diff_in_diff(..1, ..2, ..3, ..4, ..5, ..6, ..7, ..8)$p_value
        )
      ) %>%
      select(metric, metric_key, diff_vs_us, diff_vs_us_p)
    
    # ----------------------------
    # STEP 3: Merge + format table
    # ----------------------------
    out %>%
      left_join(diff_vs_us, by = c("metric", "metric_key")) %>%
      mutate(
        `2019 estimate (MOE)` = pmap_chr(
          list(est_2019, moe_2019, metric_key),
          \(e, m, k) fmt_est_moe(e, m, k)
        ),
        
        `2021 estimate (MOE)` = pmap_chr(
          list(est_2021, moe_2021, metric_key),
          \(e, m, k) fmt_est_moe(e, m, k)
        ),
        
        `2021 - 2019` = ifelse(
          metric_key %in% c("pct_female", "pct_bachelor_plus"),
          sprintf("%+.2f pp", diff_2021_minus_2019),
          ifelse(metric_key == "median_income",
                 scales::dollar(diff_2021_minus_2019),
                 sprintf("%+.2f", diff_2021_minus_2019))
        ),
        
        # ✅ FIX STARTS HERE
        `Diff vs US` = ifelse(
          region == "United States",
          "",
          ifelse(
            metric_key %in% c("pct_female", "pct_bachelor_plus"),
            sprintf("%+.2f pp", diff_vs_us),
            ifelse(metric_key == "median_income",
                   scales::dollar(diff_vs_us),
                   sprintf("%+.2f", diff_vs_us))
          )
        ),
        
        `Diff vs US (p)` = ifelse(
          region == "United States",
          "",
          signif(diff_vs_us_p, 3)
        ),
        # ✅ FIX ENDS HERE
        
        p_value = signif(p_value, 3)
      ) %>%
      select(
        region, metric,
        `2019 estimate (MOE)`,
        `2021 estimate (MOE)`,
        `2021 - 2019`,
        p_value,
        `Diff vs US`,
        `Diff vs US (p)`
      ) %>%
      arrange(metric, region) 
  })
  
  mtus_tests <- reactive({
    
    df <- data_bundle()$mt_us %>%
      dplyr::filter(year %in% c(2019, 2021))
    
    metrics <- tribble(
      ~metric_key,            ~metric_lab,
      "pct_moved",            "% Moved (any)",
      "pct_moved_same_cty",   "% Moved within same county",
      "pct_moved_diff_cty",   "% Moved from different county (same state)",
      "pct_moved_diff_st",    "% Moved from different state",
      "pct_moved_abroad",     "% Moved from abroad"
    )
    
    purrr::map_dfr(1:nrow(metrics), function(i) {
      
      mk <- metrics$metric_key[i]
      ml <- metrics$metric_lab[i]
      moe <- paste0(mk, "_moe")
      
      us_19 <- df %>% dplyr::filter(region=="United States", year==2019) %>% dplyr::slice(1)
      us_21 <- df %>% dplyr::filter(region=="United States", year==2021) %>% dplyr::slice(1)
      mt_19 <- df %>% dplyr::filter(region=="Montana", year==2019) %>% dplyr::slice(1)
      mt_21 <- df %>% dplyr::filter(region=="Montana", year==2021) %>% dplyr::slice(1)
      
      # SAME extraction as plot
      # Convert everything to proportions (fixes unit mismatch)
      mt19_val <- as.numeric(mt_19[[mk]])[1] / 100
      mt21_val <- as.numeric(mt_21[[mk]])[1] / 100
      us19_val <- as.numeric(us_19[[mk]])[1] / 100
      us21_val <- as.numeric(us_21[[mk]])[1] / 100
      
      mt19_moe <- as.numeric(mt_19[[moe]])[1] / 100
      mt21_moe <- as.numeric(mt_21[[moe]])[1] / 100
      us19_moe <- as.numeric(us_19[[moe]])[1] / 100
      us21_moe <- as.numeric(us_21[[moe]])[1] / 100

      
      # SAME TESTS AS PLOT
      mt_gap_p <- z_test_diff_moe(mt19_val, mt19_moe, mt21_val, mt21_moe)$p_value
      us_gap_p <- z_test_diff_moe(us19_val, us19_moe, us21_val, us21_moe)$p_value
      
      diff_gap <- z_test_diff_in_diff(
        mt19_val, mt19_moe,
        mt21_val, mt21_moe,
        us19_val, us19_moe,
        us21_val, us21_moe
      )
      
      tibble(
        metric = ml,
        mt_p = mt_gap_p,
        us_p = us_gap_p,
        diff_p = diff_gap$p_value,
        diff_val = diff_gap$diff
      )
    })
  })
  
  # ----------------------------
  # Mobility gap table + plots
  # ----------------------------
  output$mobility_gap_table <- renderTable({
    
    req(data_bundle())
  
  df <- data_bundle()$mt_us %>%
    dplyr::filter(year %in% c(2019, 2021))
  
  metrics <- tibble::tribble(
    ~metric_key,            ~metric_lab,
    "pct_moved",            "% Moved (any)",
    "pct_moved_abroad",     "% Moved from abroad",
    "pct_moved_diff_cty",   "% Moved from different county (same state)",
    "pct_moved_diff_st",    "% Moved from different state",
    "pct_moved_same_cty",   "% Moved within same county"
  )
  
  results <- purrr::map_dfr(1:nrow(metrics), function(i) {
    
    mk <- metrics$metric_key[i]
    ml <- metrics$metric_lab[i]
    moe_k <- paste0(mk, "_moe")
    
    # ----------------------------
    # Extract values
    # ----------------------------
    mt_19 <- df %>% dplyr::filter(region=="Montana", year==2019) %>% dplyr::slice(1)
    mt_21 <- df %>% dplyr::filter(region=="Montana", year==2021) %>% dplyr::slice(1)
    us_19 <- df %>% dplyr::filter(region=="United States", year==2019) %>% dplyr::slice(1)
    us_21 <- df %>% dplyr::filter(region=="United States", year==2021) %>% dplyr::slice(1)
    
    mt19_val <- as.numeric(mt_19[[mk]])[1]
    mt21_val <- as.numeric(mt_21[[mk]])[1]
    us19_val <- as.numeric(us_19[[mk]])[1]
    us21_val <- as.numeric(us_21[[mk]])[1]
    
    mt19_moe <- as.numeric(mt_19[[moe_k]])[1]
    mt21_moe <- as.numeric(mt_21[[moe_k]])[1]
    us19_moe <- as.numeric(us_19[[moe_k]])[1]
    us21_moe <- as.numeric(us_21[[moe_k]])[1]
    
    # ----------------------------
    # 🔥 FIX SCALE (CRITICAL)
    # ----------------------------
    mt19_val <- mt19_val / 100
    mt21_val <- mt21_val / 100
    us19_val <- us19_val / 100
    us21_val <- us21_val / 100
    
    mt19_moe <- mt19_moe / 100
    mt21_moe <- mt21_moe / 100
    us19_moe <- us19_moe / 100
    us21_moe <- us21_moe / 100
    
    # ----------------------------
    # Compute SEs
    # ----------------------------
    se_mt19 <- mt19_moe / 1.96
    se_mt21 <- mt21_moe / 1.96
    se_us19 <- us19_moe / 1.96
    se_us21 <- us21_moe / 1.96
    
    # ----------------------------
    # Differences
    # ----------------------------
    diff_mt <- mt21_val - mt19_val
    diff_us <- us21_val - us19_val
    diff_diff <- diff_mt - diff_us
    
    # ----------------------------
    # Standard errors
    # ----------------------------
    se_mt <- sqrt(se_mt19^2 + se_mt21^2)
    se_us <- sqrt(se_us19^2 + se_us21^2)
    se_diff <- sqrt(se_mt19^2 + se_mt21^2 + se_us19^2 + se_us21^2)
    
    # ----------------------------
    # Z tests
    # ----------------------------
    z_mt <- diff_mt / se_mt
    z_us <- diff_us / se_us
    z_diff <- diff_diff / se_diff
    
    p_mt <- 2 * (1 - pnorm(abs(z_mt)))
    p_us <- 2 * (1 - pnorm(abs(z_us)))
    p_diff <- 2 * (1 - pnorm(abs(z_diff)))
    
    # ----------------------------
    # Return rows WITH MOE
    # ----------------------------
    dplyr::bind_rows(
      tibble::tibble(
        region = "Montana",
        metric = ml,
        est_2019 = mt19_val * 100,
        moe_2019 = mt19_moe * 100,
        est_2021 = mt21_val * 100,
        moe_2021 = mt21_moe * 100,
        diff_pp = diff_mt * 100,
        p_value = p_mt,
        diff_vs_us = diff_diff * 100,
        diff_vs_us_p = p_diff
      ),
      tibble::tibble(
        region = "United States",
        metric = ml,
        est_2019 = us19_val * 100,
        moe_2019 = us19_moe * 100,
        est_2021 = us21_val * 100,
        moe_2021 = us21_moe * 100,
        diff_pp = diff_us * 100,
        p_value = p_us,
        diff_vs_us = NA,
        diff_vs_us_p = NA
      )
    )
  })

  
  # ----------------------------
  # FORMAT OUTPUT (FINAL TABLE)
  # ----------------------------
  results %>%
    dplyr::mutate(
      `2019 estimate (MOE)` = sprintf("%.2f (± %.2f)", est_2019, moe_2019),
      `2021 estimate (MOE)` = sprintf("%.2f (± %.2f)", est_2021, moe_2021),
      `2021 - 2019` = sprintf("%+.2f pp", diff_pp),
      p_value = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value)),
      `Diff vs US` = ifelse(is.na(diff_vs_us), "", sprintf("%+.2f pp", diff_vs_us)),
      `Diff vs US (p)` = ifelse(is.na(diff_vs_us_p), "", sprintf("%.3f", diff_vs_us_p))
    ) %>%
    dplyr::select(
      region,
      metric,
      `2019 estimate (MOE)`,
      `2021 estimate (MOE)`,
      `2021 - 2019`,
      p_value,
      `Diff vs US`,
      `Diff vs US (p)`
    ) %>%
    dplyr::arrange(metric, region)  
})
  
  output$mobility_gap_2019_2021 <- renderPlot({
    req(data_bundle())
    
    df <- data_bundle()$mt_us %>%
      dplyr::filter(year %in% c(2019, 2021))
    
    metrics <- tibble::tribble(
      ~metric_key,            ~metric_lab,
      "pct_moved",            "% Moved (any)",
      "pct_moved_abroad",     "% Moved from abroad",
      "pct_moved_diff_cty",   "% Moved from different county (same state)",
      "pct_moved_diff_st",    "% Moved from different state",
      "pct_moved_same_cty",   "% Moved within same county"
    )
    
    plot_data <- purrr::map_dfr(1:nrow(metrics), function(i) {
      
      mk <- metrics$metric_key[i]
      ml <- metrics$metric_lab[i]
      moe_k <- paste0(mk, "_moe")
      
      # ----------------------------
      # Extract rows
      # ----------------------------
      mt_19 <- df %>% dplyr::filter(region=="Montana", year==2019) %>% dplyr::slice(1)
      mt_21 <- df %>% dplyr::filter(region=="Montana", year==2021) %>% dplyr::slice(1)
      us_19 <- df %>% dplyr::filter(region=="United States", year==2019) %>% dplyr::slice(1)
      us_21 <- df %>% dplyr::filter(region=="United States", year==2021) %>% dplyr::slice(1)
      
      # ----------------------------
      # Extract values
      # ----------------------------
      mt19_val <- as.numeric(mt_19[[mk]])[1]
      mt21_val <- as.numeric(mt_21[[mk]])[1]
      us19_val <- as.numeric(us_19[[mk]])[1]
      us21_val <- as.numeric(us_21[[mk]])[1]
      
      mt19_moe <- as.numeric(mt_19[[moe_k]])[1]
      mt21_moe <- as.numeric(mt_21[[moe_k]])[1]
      us19_moe <- as.numeric(us_19[[moe_k]])[1]
      us21_moe <- as.numeric(us_21[[moe_k]])[1]
      
      # ----------------------------
      # 🔥 FIX MOE SCALE (same as table)
      # ----------------------------
      mt19_moe <- mt19_moe * 100
      mt21_moe <- mt21_moe * 100
      us19_moe <- us19_moe * 100
      us21_moe <- us21_moe * 100
      
      # ----------------------------
      # Build rows
      # ----------------------------
      tibble::tibble(
        region = rep(c("Montana", "Montana", "United States", "United States"), each = 1),
        year   = rep(c(2019, 2021, 2019, 2021), each = 1),
        value  = c(mt19_val, mt21_val, us19_val, us21_val),
        moe    = c(mt19_moe, mt21_moe, us19_moe, us21_moe),
        metric = ml
      )
    })
    
    # ----------------------------
    # PLOT
    # ----------------------------
    ggplot(plot_data, aes(
      x = interaction(region, year),
      y = value,
      fill = factor(year)
    )) +
      
      geom_col(width = 0.6) +
      
      geom_errorbar(
        aes(
          ymin = pmax(value - moe, 0),
          ymax = value + moe
        ),
        width = 0.15
      ) +
      
      geom_text(
        aes(label = sprintf("%.2f%%", value)),
        vjust = -0.3,
        size = 3.2,
        show.legend = FALSE
      ) +
      
      facet_wrap(~ metric, scales = "free_y", ncol = 3) +
      
      scale_x_discrete(labels = c(
        "Montana.2019" = "MT 2019",
        "Montana.2021" = "MT 2021",
        "United States.2019" = "US 2019",
        "United States.2021" = "US 2021"
      )) +
      
      labs(
        title = "Mobility change: 2019 vs 2021",
        subtitle = "MT vs US comparison with MOE-adjusted error bars",
        x = NULL,
        y = "Percent of population age 1+",
        fill = "Year"
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.12))
      ) +
      
      coord_cartesian(clip = "off") +
      
      theme_minimal(base_size = 14) +
      
      theme(
        legend.position = "top",
        axis.text.x = element_text(face = "bold"),
        plot.margin = margin(10, 10, 30, 10)
      )
  }, res = 110)
  
  
  output$mobility_longrun_plot <- renderPlot({
    df <- data_bundle()$mt_us
    req(nrow(df) > 5)
    
    metrics <- c(
      pct_moved            = "% Moved (any)",
      pct_moved_same_cty   = "% Moved within same county",
      pct_moved_diff_cty   = "% Moved from different county (same state)",
      pct_moved_diff_st    = "% Moved from different state",
      pct_moved_abroad     = "% Moved from abroad"
    )
    
    long <- df %>%
      select(year, region, all_of(names(metrics))) %>%
      pivot_longer(cols = -c(year, region), names_to = "metric_key", values_to = "value") %>%
      mutate(metric = recode(metric_key, !!!metrics)) %>%
      filter(!is.na(value))
    
    p <- ggplot(long, aes(x = year, y = value, color = region)) +
      geom_line(linewidth = 1.15) +
      geom_point(size = 2) +
      geom_vline(xintercept = c(2019, 2021), linetype = "dashed", linewidth = 0.7) +
      facet_wrap(~ metric, scales = "free_y", ncol = 2) +
      labs(
        title = "Mobility patterns over time (2009–2023)",
        subtitle = "ACS B07001. Percentages use population age 1+ as denominator. Dashed lines mark 2019 and 2021.",
        x = "Year",
        y = "Percent of population age 1+",
        color = "Region",
        fill = "Region"
      ) +
      theme_story()
    
    if (isTRUE(input$show_smooth_mobility)) {
      p <- p + geom_smooth(
        aes(fill = region),
        method = "lm",
        se = TRUE,
        linetype = "dashed",
        alpha = 0.18
      )
    }
    
    p
  }, res = 110)
  
  # ----------------------------
  # Counties vs Montana
  # ----------------------------
  output$county_compare <- renderPlot({
    req(data_bundle())
    sel <- input$counties
    req(length(sel) > 0)
    
    county_long <- mt_by_county_f() %>%
      filter(name %in% sel) %>%
      select(name, year, median_income, median_age, pct_female, pct_bachelor_plus, total_pop) %>%
      pivot_longer(cols = -c(name, year), names_to = "variable", values_to = "value")
    
    mt_ref <- mt_by_county_f() %>%
      group_by(year) %>%
      summarise(
        median_income = mean(median_income, na.rm = TRUE),
        median_age = mean(median_age, na.rm = TRUE),
        pct_female = mean(pct_female, na.rm = TRUE),
        pct_bachelor_plus = mean(pct_bachelor_plus, na.rm = TRUE),
        total_pop = sum(total_pop, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(name = "Montana (reference)") %>%
      pivot_longer(cols = -c(name, year), names_to = "variable", values_to = "value")
    
    compare_df <- bind_rows(county_long, mt_ref) %>%
      mutate(variable = recode(variable, !!!label_map))
    
    p <- ggplot(compare_df, aes(x = year, y = value, color = name, group = name)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      facet_wrap(~ variable, scales = "free_y", ncol = 2) +
      labs(
        title = "Selected Counties vs Montana (Reference)",
        subtitle = "Which places lead or diverge from the statewide pattern?",
        x = "Year", y = NULL, color = "Region"
      ) +
      theme_story()
    
    if (isTRUE(input$show_smooth_county)) {
      p <- p + geom_smooth(method = "lm", se = TRUE, linetype = "dashed", alpha = 0.15)
    }
    p
  }, res = 110)
  
  output$county_table <- renderTable({
    req(data_bundle())
    sel <- input$counties
    req(length(sel) > 0)
    
    mt_by_county_f() %>%
      filter(name %in% sel) %>%
      group_by(name) %>%
      summarise(
        years = paste0(min(year), "–", max(year)),
        income_latest = median_income[which.max(year)],
        age_latest = median_age[which.max(year)],
        bach_latest = pct_bachelor_plus[which.max(year)],
        pop_latest = total_pop[which.max(year)],
        .groups = "drop"
      ) %>%
      mutate(
        income_latest = dollar(income_latest),
        age_latest = round(age_latest, 1),
        bach_latest = percent(bach_latest / 100),
        pop_latest = comma(pop_latest)
      )
  })
  
  # ----------------------------
  # FRED population tab
  # ----------------------------
  fred_pop_data <- reactive({
    
    print(getwd())
    print(list.files("cache"))
    
    path <- file.path("cache", "fred_pop.rds")
    
    fred <- readRDS(path)
    
    mt_pop <- fred$mt %>%
      dplyr::rename(year = observation_date,
                    population = MTPOP) %>%
      dplyr::mutate(
        region = "Montana",
        population = population * 1000   # keep your scaling
      )
    
    us_pop <- fred$us %>%
      dplyr::rename(year = observation_date,
                    population = POPTOTUSA647NWDB) %>%
      dplyr::mutate(
        region = "United States"
      )
    
    state_longrun <- bind_rows(mt_pop, us_pop) %>%
      arrange(region, year)
    
    # ------------------------------
    # Align years (same range)
    # ------------------------------
    common_years <- state_longrun %>%
      group_by(year) %>%
      summarise(n_regions = n_distinct(region), .groups = "drop") %>%
      filter(n_regions == 2) %>%
      pull(year)
    
    pop_common <- state_longrun %>%
      filter(year %in% common_years, year >= 1960) %>%
      arrange(region, year)
    
    # ------------------------------
    # Panel A: % change
    # ------------------------------
    base_year <- min(pop_common$year, na.rm = TRUE)
    
    pop_pct <- pop_common %>%
      group_by(region) %>%
      mutate(
        base_pop = population[year == base_year][1],
        pct_change = 100 * (population / base_pop - 1)
      ) %>%
      ungroup()
    
    # ------------------------------
    # Panel B: share
    # ------------------------------
    pop_share <- pop_common %>%
      select(year, region, population) %>%
      pivot_wider(names_from = region, values_from = population) %>%
      mutate(mt_share_pct = 100 * Montana / `United States`)
    
    # ------------------------------
    # Panel C: standardized (THIS WAS MISSING / BROKEN)
    # ------------------------------
    pop_scaled <- pop_common %>%
      group_by(region) %>%
      mutate(
        pop_scaled = (population - mean(population, na.rm = TRUE)) /
          sd(population, na.rm = TRUE)
      ) %>%
      ungroup()
    
    list(
      state_longrun = state_longrun,
      pop_common = pop_common,
      base_year = base_year,
      pop_pct = pop_pct,
      pop_share = pop_share,
      pop_scaled = pop_scaled
    )
  })
  
  
  
  output$fred_pop_plot_A <- renderPlot({
    d <- fred_pop_data()
    pop_pct <- d$pop_pct
    req(nrow(pop_pct) > 5)
    
    highlight_years <- c(2019, 2021)
    hi_A <- pop_pct %>%
      filter(year %in% highlight_years) %>%
      mutate(lbl = paste0(year, ": ", sprintf("%+.1f%%", pct_change)))
    
    ggplot(pop_pct, aes(year, pct_change, color = region)) +
      geom_hline(yintercept = 0, linewidth = 0.4) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      geom_point(data = hi_A, inherit.aes = FALSE,
                 aes(year, pct_change), color = "red", size = 3) +
      geom_text(data = hi_A, inherit.aes = FALSE,
                aes(year, pct_change, label = lbl),
                color = "red", vjust = -0.8, size = 3.2) +
      scale_y_continuous(labels = function(x) paste0(sprintf("%+.0f", x), "%")) +
      labs(
        title = "A) Population growth (comparable scale)",
        subtitle = "Percent change since a common base year",
        x = "Year",
        y = paste0("% change since ", d$base_year),
        color = "Region",
        caption = d$caption_A
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "top",
        plot.caption = element_text(color = "gray35")
      )
  }, res = 110)
  
  output$fred_pop_plot_B <- renderPlot({
    d <- fred_pop_data()
    pop_share <- d$pop_share
    req(nrow(pop_share) > 5)
    
    highlight_years <- c(2019, 2021)
    hi_B <- pop_share %>%
      filter(year %in% highlight_years) %>%
      mutate(lbl = paste0(year, ": ", sprintf("%.3f%%", mt_share_pct)))
    
    ggplot(pop_share, aes(year, mt_share_pct)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      geom_smooth(method = "lm", se = TRUE, linetype = "dashed") +
      geom_point(data = hi_B, inherit.aes = FALSE,
                 aes(year, mt_share_pct), color = "red", size = 3) +
      geom_text(data = hi_B, inherit.aes = FALSE,
                aes(year, mt_share_pct, label = lbl),
                color = "red", vjust = -0.8, size = 3.2) +
      scale_y_continuous(labels = function(x) sprintf("%.3f%%", x)) +
      labs(
        title = "B) Montana as a share of the U.S.",
        subtitle = "MT / US × 100 (answers: is MT becoming a bigger slice of the country?)",
        x = "Year",
        y = "Montana share of U.S. population (%)",
        caption = d$caption_B
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold"),
        plot.caption = element_text(color = "gray35")
      )
  }, res = 110)
  
  output$fred_pop_plot_C <- renderPlot({
    
    d <- fred_pop_data()
    pop_scaled <- d$pop_scaled
    
    req(nrow(pop_scaled) > 5)
    
    highlight_years <- c(2019, 2021)
    
    hi_C <- pop_scaled %>%
      filter(year %in% highlight_years) %>%
      mutate(lbl = paste0(year))
    
    ggplot(pop_scaled, aes(year, pop_scaled, color = region)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      
      geom_point(data = hi_C, aes(year, pop_scaled), color = "red", size = 3) +
      geom_text(
        data = hi_C,
        aes(year, pop_scaled, label = lbl),
        color = "red",
        vjust = -0.8,
        size = 3.2
      ) +
      
      geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.4) +
      
      scale_y_continuous(labels = function(x) sprintf("%.1f SD", x)) +
      
      labs(
        title = "C) Standardized Population Totals (Comparable Growth)",
        subtitle = "Each series scaled by its own standard deviation (z-score). Same time range (1976–present).",
        x = "Year",
        y = "Standardized population (z-score)",
        color = "Region"
      ) +
      
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "top"
      )
  })
  
  
  output$fred_pop_table <- renderTable({
    d <- fred_pop_data()
    df <- d$state_longrun
    req(nrow(df) > 0)
    
    df %>%
      arrange(desc(year), region) %>%
      mutate(population = scales::comma(population)) %>%
      head(20)
  })
  
  # ----------------------------
  # Transparency tables
  # ----------------------------
  output$by_county_sample <- renderTable({
    req(data_bundle())
    mt_by_county_f() %>%
      arrange(desc(year)) %>%
      select(name, year, median_income, median_age, pct_female, pct_bachelor_plus, total_pop) %>%
      head(25)
  })
  
  output$mtus_demo_plot <- renderPlot({
    
    req(data_bundle())
    
    var <- input$mtus_var
    moe <- paste0(var, "_moe")
    
    label <- switch(
      var,
      "median_income" = "Median Household Income",
      "median_age" = "Median Age",
      "pct_female" = "% Female",
      "pct_bachelor_plus" = "% Bachelor's Degree or Higher"
    )
    
    df <- data_bundle()$mt_us
    
    ggplot(df, aes(x = year, y = .data[[var]], color = region)) +
      
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      
      geom_errorbar(
        aes(
          ymin = .data[[var]] - .data[[moe]],
          ymax = .data[[var]] + .data[[moe]]
        ),
        width = 0.2,
        alpha = 0.5
      ) +
      
      # Highlight 2019 & 2021
      geom_point(
        data = df %>% filter(year %in% c(2019, 2021)),
        size = 4
      ) +
      
      geom_vline(xintercept = c(2019, 2021), linetype = "dashed") +
      
      labs(
        title = paste("Montana vs United States:", label),
        subtitle = "2019 vs 2021 comparison (MOE-adjusted)",
        x = "Year",
        y = label,
        color = "Region"
      ) +
      
      theme_minimal(base_size = 14)
  })
  
  output$mtus_mig_plot <- renderPlot({
    
    req(data_bundle())
    
    var <- input$mtus_var
    moe <- paste0(var, "_moe")
    
    label <- switch(
      var,
      "pct_moved" = "% Moved (any)",
      "pct_moved_same_cty" = "% Moved within same county",
      "pct_moved_diff_cty" = "% Moved from different county",
      "pct_moved_diff_st" = "% Moved from different state",
      "pct_moved_abroad" = "% Moved from abroad"
    )
    
    df <- data_bundle()$mt_us
    
    ggplot(df, aes(x = year, y = .data[[var]], color = region)) +
      
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      
      geom_errorbar(
        aes(
          ymin = .data[[var]] - .data[[moe]],
          ymax = .data[[var]] + .data[[moe]]
        ),
        width = 0.2,
        alpha = 0.5
      ) +
      
      geom_point(
        data = df %>% filter(year %in% c(2019, 2021)),
        size = 4
      ) +
      
      geom_vline(xintercept = c(2019, 2021), linetype = "dashed") +
      
      labs(
        title = paste("Montana vs United States:", label),
        subtitle = "2019 vs 2021 comparison (MOE-adjusted)",
        x = "Year",
        y = label,
        color = "Region"
      ) +
      
      theme_minimal(base_size = 14)
  })
  
  
  output$mtus_var_ui <- renderUI({
    
    if (input$mtus_type == "Demographics") {
      
      selectInput(
        "mtus_var",
        "Demographic variable",
        choices = c(
          "Median Income" = "median_income",
          "Median Age" = "median_age",
          "% Female" = "pct_female",
          "% Bachelor's Degree+" = "pct_bachelor_plus"
        ),
        selected = "median_income"
      )
      
    } else {
      
      selectInput(
        "mtus_var",
        "Migration variable",
        choices = c(
          "% Moved (any)" = "pct_moved",
          "% Moved same county" = "pct_moved_same_cty",
          "% Moved diff county" = "pct_moved_diff_cty",
          "% Moved diff state" = "pct_moved_diff_st",
          "% Moved abroad" = "pct_moved_abroad"
        ),
        selected = "pct_moved"
      )
    }
  })
  
  output$mtus_plot <- renderPlot({
    req(data_bundle(), input$mtus_var)
    
    df <- data_bundle()$mt_us
    var <- input$mtus_var
    moe <- paste0(var, "_moe")
    
    # ----------------------------
    # Extract rows
    # ----------------------------
    us_19 <- df %>% dplyr::filter(region == "United States", year == 2019) %>% dplyr::slice(1)
    us_21 <- df %>% dplyr::filter(region == "United States", year == 2021) %>% dplyr::slice(1)
    mt_19 <- df %>% dplyr::filter(region == "Montana", year == 2019) %>% dplyr::slice(1)
    mt_21 <- df %>% dplyr::filter(region == "Montana", year == 2021) %>% dplyr::slice(1)
    
    # ----------------------------
    # Extract values
    # ----------------------------
    mt19_val <- as.numeric(mt_19[[var]])[1]
    mt21_val <- as.numeric(mt_21[[var]])[1]
    us19_val <- as.numeric(us_19[[var]])[1]
    us21_val <- as.numeric(us_21[[var]])[1]
    
    mt19_moe <- as.numeric(mt_19[[moe]])[1]
    mt21_moe <- as.numeric(mt_21[[moe]])[1]
    us19_moe <- as.numeric(us_19[[moe]])[1]
    us21_moe <- as.numeric(us_21[[moe]])[1]
    
    # ----------------------------
    # 🔥 FIX SCALE (CRITICAL)
    # ----------------------------
    mt19_val <- mt19_val / 100
    mt21_val <- mt21_val / 100
    us19_val <- us19_val / 100
    us21_val <- us21_val / 100
    
    mt19_moe <- mt19_moe / 100
    mt21_moe <- mt21_moe / 100
    us19_moe <- us19_moe / 100
    us21_moe <- us21_moe / 100
    
    # ----------------------------
    # Compute SE
    # ----------------------------
    se_mt19 <- mt19_moe / 1.96
    se_mt21 <- mt21_moe / 1.96
    se_us19 <- us19_moe / 1.96
    se_us21 <- us21_moe / 1.96
    
    # ----------------------------
    # Differences
    # ----------------------------
    diff_mt <- mt21_val - mt19_val
    diff_us <- us21_val - us19_val
    diff_diff <- diff_mt - diff_us
    
    # ----------------------------
    # Standard errors
    # ----------------------------
    se_mt <- sqrt(se_mt19^2 + se_mt21^2)
    se_us <- sqrt(se_us19^2 + se_us21^2)
    se_diff <- sqrt(se_mt19^2 + se_mt21^2 + se_us19^2 + se_us21^2)
    
    # ----------------------------
    # Z tests
    # ----------------------------
    z_mt <- diff_mt / se_mt
    z_us <- diff_us / se_us
    z_diff <- diff_diff / se_diff
    
    mt_gap_p <- 2 * (1 - pnorm(abs(z_mt)))
    us_gap_p <- 2 * (1 - pnorm(abs(z_us)))
    diff_gap_p <- 2 * (1 - pnorm(abs(z_diff)))
    
    # ----------------------------
    # Convert BACK to % for plotting
    # ----------------------------
    df_plot <- df %>%
      dplyr::mutate(
        value = .data[[var]],
        moe_val = .data[[moe]] * 100   # 🔥 FIX error bars
      )
    
    # ----------------------------
    # Plot
    # ----------------------------
    p <- ggplot(df_plot, aes(x = year, y = value, color = region)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
 
      
      geom_errorbar(
        aes(
          ymin = value - moe_val,
          ymax = value + moe_val
        ),
        width = 0.2,
        alpha = 0.5
      ) +
      geom_vline(xintercept = c(2019, 2021), linetype = "dashed") +
      scale_y_continuous(
        limits = c(
          min(df_plot$value, na.rm = TRUE) - 2,
          max(df_plot$value, na.rm = TRUE) + 2
        ),
        expand = expansion(mult = c(0, 0.05))
      ) +
      
      labs(
        title = paste("Montana vs United States:", var),
        x = "Year",
        y = "Percent",
        color = "Region"
      ) +
      theme_minimal(base_size = 14)
    
    # ----------------------------
    # Labels
    # ----------------------------
    label_text <- paste0(
      "2019 vs 2021 p-values\n",
      "Montana: ", ifelse(mt_gap_p < 0.001, "<0.001", sprintf("%.3f", mt_gap_p)),
      "\nUS: ", ifelse(us_gap_p < 0.001, "<0.001", sprintf("%.3f", us_gap_p)),
      "\nDiff (MT vs US): ", ifelse(diff_gap_p < 0.001, "<0.001", sprintf("%.3f", diff_gap_p))
    )
    
    p + annotate(
      "label",
      x = 2020,
      y = max(df_plot$value, na.rm = TRUE),
      hjust = 0.5,
      vjust = 1,
      label = label_text,
      size = 4,
      fill = "white"
    )
  }) 
  
  output$mtus_bottom_ui <- renderUI({
    
    req(input$mtus_type)
    
    if (input$mtus_type == "Demographics") {
      
      tagList(
        h5("2019 vs 2021 test (MOE-aware)"),
        tableOutput("covid_gap_moe_tests")
      )
      
    } else {
      
      tagList(
        h5("2019 vs 2021 test (MOE-aware)"),
        tableOutput("mobility_gap_table")
      )
      
    }
  })
  
  output$mtus_long_var_ui <- renderUI({
    
    if (input$mtus_long_type == "Demographics") {
      
      selectInput(
        "mtus_long_var",
        "Demographic variable",
        choices = c(
          "Median Income" = "median_income",
          "Median Age" = "median_age",
          "% Female" = "pct_female",
          "% Bachelor's Degree+" = "pct_bachelor_plus"
        ),
        selected = "median_income"
      )
      
    } else {
      
      selectInput(
        "mtus_long_var",
        "Migration variable",
        choices = c(
          "% Moved (any)" = "pct_moved",
          "% Moved same county" = "pct_moved_same_cty",
          "% Moved diff county" = "pct_moved_diff_cty",
          "% Moved diff state" = "pct_moved_diff_st",
          "% Moved abroad" = "pct_moved_abroad"
        ),
        selected = "pct_moved"
      )
    }
  })
  
  output$mtus_long_plot <- renderPlot({
    
    req(data_bundle(), input$mtus_long_var)
    
    df <- data_bundle()$mt_us
    var <- input$mtus_long_var
    
    # Labels
    label <- switch(
      var,
      "median_income" = "Median Household Income",
      "median_age" = "Median Age",
      "pct_female" = "% Female",
      "pct_bachelor_plus" = "% Bachelor's Degree or Higher",
      "pct_moved" = "% Moved (any)",
      "pct_moved_same_cty" = "% Moved same county",
      "pct_moved_diff_cty" = "% Moved diff county",
      "pct_moved_diff_st" = "% Moved diff state",
      "pct_moved_abroad" = "% Moved abroad"
    )
    
    # -----------------------------
    # QUICK slope estimates (FAST)
    # -----------------------------
    slopes <- df %>%
      group_by(region) %>%
      summarise(
        slope = coef(lm(.data[[var]] ~ year))[2],
        .groups = "drop"
      )
    
    slope_mt <- slopes %>% filter(region == "Montana") %>% pull(slope)
    slope_us <- slopes %>% filter(region == "United States") %>% pull(slope)
    
    # -----------------------------
    # Plot
    # -----------------------------
    ggplot(df, aes(x = year, y = .data[[var]], color = region)) +
      
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      
      # Fast fitted lines
      geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
      
      labs(
        title = paste("Long-run trends:", label),
        subtitle = paste0(
          "MT slope: ", sprintf("%.3f", slope_mt),
          " | US slope: ", sprintf("%.3f", slope_us)
        ),
        x = "Year",
        y = label,
        color = "Region"
      ) +
      
      theme_minimal(base_size = 14)
  })
  
  output$mtus_long_var_ui <- renderUI({
    
    req(input$mtus_long_type)
    
    if (input$mtus_long_type == "Demographics") {
      
      selectInput(
        "mtus_long_var",
        "Demographic variable",
        choices = c(
          "Median Income" = "median_income",
          "Median Age" = "median_age",
          "% Female" = "pct_female",
          "% Bachelor's Degree+" = "pct_bachelor_plus"
        )
      )
      
    } else {
      
      selectInput(
        "mtus_long_var",
        "Migration variable",
        choices = c(
          "% Moved (any)" = "pct_moved",
          "% Moved same county" = "pct_moved_same_cty",
          "% Moved diff county" = "pct_moved_diff_cty",
          "% Moved diff state" = "pct_moved_diff_st",
          "% Moved abroad" = "pct_moved_abroad"
        )
      )
      
    }
  })  
  
  output$mtus_long_multi_ui <- renderUI({
    
    req(input$mtus_long_type)
    
    if (input$mtus_long_type == "Demographics") {
      
      fluidRow(
        column(6, plotOutput("mtus_long_plot_median_income", height = 280)),
        column(6, plotOutput("mtus_long_plot_median_age", height = 280)),
        
        column(6, plotOutput("mtus_long_plot_pct_female", height = 280)),
        column(6, plotOutput("mtus_long_plot_pct_bachelor_plus", height = 280))
      )
      
    } else {
      
      fluidRow(
        column(6, plotOutput("mtus_long_plot_pct_moved", height = 280)),
        column(6, plotOutput("mtus_long_plot_pct_moved_same_cty", height = 280)),
        
        column(6, plotOutput("mtus_long_plot_pct_moved_diff_cty", height = 280)),
        column(6, plotOutput("mtus_long_plot_pct_moved_diff_st", height = 280)),
        
        column(6, plotOutput("mtus_long_plot_pct_moved_abroad", height = 280))
      )
      
    }
  })
  
  vars_all <- c(
    "median_income", "median_age", "pct_female", "pct_bachelor_plus",
    "pct_moved", "pct_moved_same_cty", "pct_moved_diff_cty",
    "pct_moved_diff_st", "pct_moved_abroad"
  )
  
  for (v in vars_all) {
    local({
      var <- v
      
      output[[paste0("mtus_long_plot_", var)]] <- renderPlot({
        
        req(data_bundle())
        
        df <- data_bundle()$mt_us
        
        # 🔥 FIX: make sure region column exists
        if (!"region" %in% names(df)) {
          stop("Column 'region' not found in data_bundle()$mt_us")
        }
        
        label <- switch(
          var,
          "median_income" = "Median Household Income",
          "median_age" = "Median Age",
          "pct_female" = "% Female",
          "pct_bachelor_plus" = "% Bachelor's Degree or Higher",
          "pct_moved" = "% Moved (any)",
          "pct_moved_same_cty" = "% Moved same county",
          "pct_moved_diff_cty" = "% Moved diff county",
          "pct_moved_diff_st" = "% Moved diff state",
          "pct_moved_abroad" = "% Moved abroad"
        )
        
        # 🔥 FIX: use .data[[var]] safely without tidyselect warning
        df_plot <- df %>%
          dplyr::select(year, region, value = !!rlang::sym(var)) %>%
          dplyr::filter(!is.na(value))
        
        df_plot$region <- factor(
          df_plot$region,
          levels = c("United States", "Montana")
        )
        
        # -------------------------------
        # MODEL (SAFE VERSION)
        # -------------------------------
        model <- lm(value ~ year * region, data = df_plot)
        
        coefs <- summary(model)$coefficients
        
        # 🔥 SAFE extraction (no crashing)
        slope_us <- coefs["year", "Estimate"]
        p_us     <- coefs["year", "Pr(>|t|)"]
        
        # Check if interaction exists
        interaction_name <- grep("year:region", rownames(coefs), value = TRUE)
        
        if (length(interaction_name) == 1) {
          
          slope_mt <- slope_us + coefs[interaction_name, "Estimate"]
          p_diff   <- coefs[interaction_name, "Pr(>|t|)"]
          
        } else {
          
          slope_mt <- NA
          p_diff   <- NA
          
        }
        
        # -------------------------------
        # CLEAN SUBTITLE
        # -------------------------------
        subtitle_text <- paste0(
          "MT: ", sprintf("%.3f", slope_mt),
          " | US: ", sprintf("%.3f", slope_us),
          " | Diff p=", signif(p_diff, 3)
        )
        
        # -------------------------------
        # PLOT
        # -------------------------------
 
        p <- ggplot(df_plot, aes(x = year, y = value, color = region)) +
          geom_line(linewidth = 1.1) +
          geom_point(size = 1.8) +
          geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
          labs(
            title = label,
            x = "Year",
            y = NULL,
            color = "Region"
          ) +
          theme_minimal(base_size = 14)+ 
        scale_color_manual(
          values = c(
            "Montana" = "#F8766D",
            "United States" = "#00BFC4"
          )
        )
        
        # -------------------------------
        # ANNOTATION (MATCH TAB 2)
        # -------------------------------
        label_text <- paste0(
          "Slope comparison\n",
          "MT: ", sprintf("%.3f", slope_mt),
          "\nUS: ", sprintf("%.3f", slope_us),
          "\nDiff: ", sprintf("%.3f", slope_mt - slope_us),
          " (p = ", signif(p_diff, 3), ")"
        )
        
        p + annotate(
          "label",
          x = min(df_plot$year) + 0.5,
          y = max(df_plot$value, na.rm = TRUE) * 0.98,
          hjust = 0,
          vjust = 1,
          label = label_text,
          size = 4,
          fill = "white"
        )        
      })
      
    })
  }
  
  output$fred_pop_plot <- renderPlot({
    
    req(input$pop_view)
    
    if (input$pop_view == "pct") {
      
      # RUN your original A plot
      d <- fred_pop_data()
      pop_pct <- d$pop_pct
      req(nrow(pop_pct) > 5)
      
      highlight_years <- c(2019, 2021)
      hi_A <- pop_pct %>%
        dplyr::filter(year %in% highlight_years) %>%
        dplyr::mutate(lbl = paste0(year, ": ", sprintf("%+.1f%%", pct_change)))
      
      ggplot(pop_pct, aes(year, pct_change, color = region)) +
        geom_hline(yintercept = 0, linewidth = 0.4) +
        geom_line(linewidth = 1.2) +
        geom_point(size = 2) +
        geom_point(data = hi_A, aes(year, pct_change), color = "red", size = 3) +
        geom_text(data = hi_A, aes(year, pct_change, label = lbl),
                  color = "red", vjust = -0.8, size = 3.2) +
        scale_y_continuous(labels = function(x) paste0(sprintf("%+.0f", x), "%")) +
        labs(
          title = "Population Growth Over Time",
          subtitle = paste0("Percent change since ", d$base_year),
          x = "Year",
          y = paste0("% change since ", d$base_year),
          color = "Region"
        ) +
        theme_minimal(base_size = 13) +
        theme(plot.title = element_text(face = "bold"), legend.position = "top")
      
    } else if (input$pop_view == "share") {
      
      # RUN your original B plot
      d <- fred_pop_data()
      pop_share <- d$pop_share
      req(nrow(pop_share) > 5)
      
      highlight_years <- c(2019, 2021)
      hi_B <- pop_share %>%
        dplyr::filter(year %in% highlight_years) %>%
        dplyr::mutate(lbl = paste0(year, ": ", sprintf("%.3f%%", mt_share_pct)))
      
      ggplot(pop_share, aes(year, mt_share_pct)) +
        geom_line(linewidth = 1.2) +
        geom_point(size = 2) +
        geom_smooth(method = "lm", se = TRUE, linetype = "dashed") +
        geom_point(data = hi_B, aes(year, mt_share_pct), color = "red", size = 3) +
        geom_text(data = hi_B, aes(year, mt_share_pct, label = lbl),
                  color = "red", vjust = -0.8, size = 3.2) +
        scale_y_continuous(labels = function(x) sprintf("%.3f%%", x)) +
        labs(
          title = "Montana’s Share of the U.S.",
          subtitle = "Is Montana becoming a larger part of the country?",
          x = "Year",
          y = "Share (%)"
        ) +
        theme_minimal(base_size = 13) +
        theme(plot.title = element_text(face = "bold"))
      
    } else {
      
      # RUN your original C plot
      d <- fred_pop_data()
      pop_scaled <- d$pop_scaled
      req(nrow(pop_scaled) > 5)
      
      highlight_years <- c(2019, 2021)
      hi_C <- pop_scaled %>%
        dplyr::filter(year %in% highlight_years)
      
      ggplot(pop_scaled, aes(year, pop_scaled, color = region)) +
        geom_line(linewidth = 1.2) +
        geom_point(size = 2) +
        geom_point(data = hi_C, aes(year, pop_scaled), color = "red", size = 3) +
        geom_text(data = hi_C, aes(year, pop_scaled, label = year),
                  color = "red", vjust = -0.8, size = 3.2) +
        geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.4) +
        scale_y_continuous(labels = function(x) sprintf("%.1f SD", x)) +
        labs(
          title = "Standardized Population Growth",
          subtitle = "Comparable long-run growth patterns",
          x = "Year",
          y = "Standardized (z-score)",
          color = "Region"
        ) +
        theme_minimal(base_size = 13) +
        theme(plot.title = element_text(face = "bold"), legend.position = "top")
    }
    
  })
  
  output$fred_takeaway <- renderUI({
    
    d <- fred_pop_data()
    
    # -------------------------
    # Compute long-run growth
    # -------------------------
    mt_start <- d$pop_common %>%
      dplyr::filter(region == "Montana") %>%
      dplyr::arrange(year) %>%
      dplyr::slice_head(n = 1) %>%
      dplyr::pull(population)
    
    mt_end <- d$pop_common %>%
      dplyr::filter(region == "Montana") %>%
      dplyr::arrange(year) %>%
      dplyr::slice_tail(n = 1) %>%
      dplyr::pull(population)
    
    us_start <- d$pop_common %>%
      dplyr::filter(region == "United States") %>%
      dplyr::arrange(year) %>%
      dplyr::slice_head(n = 1) %>%
      dplyr::pull(population)
    
    us_end <- d$pop_common %>%
      dplyr::filter(region == "United States") %>%
      dplyr::arrange(year) %>%
      dplyr::slice_tail(n = 1) %>%
      dplyr::pull(population)
    
    mt_growth <- 100 * (mt_end / mt_start - 1)
    us_growth <- 100 * (us_end / us_start - 1)
    
    HTML(paste0(
      "(FRED Population Trends):<br><br>

• Since 1976, Montana’s population has grown by ", sprintf("%.0f", mt_growth), "% compared to ", sprintf("%.0f", us_growth), "% for the United States.<br><br>

• Both Montana and the United States show steady long-run growth, but the United States grows at a slightly faster overall rate.<br><br>

• Montana’s growth accelerates in more recent years, indicating a modest shift relative to earlier decades.<br><br>

• Montana’s share of the U.S. population declines over much of the period before stabilizing and increasing slightly after 2020.
"
    ))
  })  
  output$mtus_long_takeaway <- renderUI({
    
    HTML("
 (Long-Run Trends):<br><br>

• Over the long run, most migration and demographic trends in Montana closely track those of the United States, with no statistically meaningful differences in growth rates.<br><br>

• The main exception is movement from different counties, where Montana shows a positive trend while the United States declines, indicating stronger internal migration within Montana over time (p = 0.001).<br><br>

• Median age trends also differ significantly, with Montana increasing at a slower rate than the United States, suggesting a relatively younger population trend over time (p < 0.001).<br><br>

• All other differences, including overall mobility, income growth, and education levels, are not statistically significant, indicating broadly similar long-run patterns between Montana and national trends.
")
    
  })
  
  
  output$mt_us_sample <- renderTable({
    req(data_bundle())
    mt_us_f() %>%
      arrange(desc(year), region) %>%
      head(5)
  })
  }

shinyApp(ui, server)