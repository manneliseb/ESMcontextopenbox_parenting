# Libraries:
library(here) # for relative paths within project
library(tidyverse) # also loads lubridate
library(plyr) # for joining dataframes
library(gtsummary) # for summary tables by group
library(flextable) # to export to word
library(ggdist) # for raindrop plots
library(patchwork) # for combined plot below
library(ggforce)


# 1) Importing Data ----------------------------------------------------------

# ( 2 below both generated from 01_wranglingdata.R)
ESM_ID_key <- readr::read_csv2(here::here(
  "Data",
  "Processed",
  "ESM_ID_key.csv"
)) %>%
  # renaming to prepare for join later
  dplyr::rename(formr = ID) %>%
  dplyr::rename(ID = ID.2) %>%
  dplyr::mutate(ID = as.factor(ID))

demo_clean_joined <- readr::read_csv2(here::here(
  "Data",
  "Processed",
  "Demo_all.csv"
)) %>%
  # renaming & making factor to prepare for join later
  dplyr::rename(ID = ID.2) %>%
  dplyr::mutate(ID = as.factor(ID))


data_combined <- readRDS(
  file = here::here("Data", "Processed", "data_combined.Rda")
)

# Getting all relevant info per participant (for my own referencing and for later aggregation)

# First aggregating info per participant from full data

ESM_quant_bypn <- data_combined %>%
  dplyr::select(
    # Removing unnecessary columns
    -c(Codes, Process, Setting, People)
  ) %>%

  # grouping by participant to aggregate
  dplyr::group_by(ID) %>%

  # Summarizing quant variables
  dplyr::summarize(
    # Means of all ESM quant variables
    Exh_mean = mean(ESM_exhaustion),
    Dist_mean = mean(ESM_distance_rev),
    FedUp_mean = mean(ESM_fedup),
    KidsDiff_mean = mean(ESM_kids),
    BxtoKidsPos_mean = mean(ESM_bxtokids_pos),
    BxtoKidsNeg_mean = mean(ESM_bxtokids_neg),
    PartnerSupport_mean = mean(ESM_partnersupport),
    PartnerConflict_mean = mean(ESM_partnerconflict),
    SocialSupport_mean = mean(ESM_socialsupport),
    Resources_mean = mean(ESM_resources_Rev),
    TimeWithKids_mean = mean(ESM_timewithkids),
    HoursSlept_mean = mean(ESM_hours_slept),
  )


# Getting general ESM info (compliance, context boxes filled, etc)

ESM_gen_bypn <- data_combined %>%

  # Binary variable for if participant added context in open box or not
  dplyr::mutate(
    Context_added = case_when(
      Codes == "NULL" ~ 0,
      Codes != "NULL" ~ 1
    )
  ) %>%

  # Variable summing # of times context was added
  dplyr::group_by(ID) %>%
  dplyr::mutate(ContextBoxesFilled = sum(Context_added)) %>%

  # Getting overall ESM compliance info
  dplyr::mutate(
    TotalQuantAnswers = n(),
    Compliance = TotalQuantAnswers / (56)
  ) %>%

  # Getting one row per participant
  dplyr::group_by(ID) %>%
  dplyr::slice(1) %>%
  dplyr::select(ID, ContextBoxesFilled, TotalQuantAnswers, Compliance)

# Getting kids' age info (mean & SD) all together in one columns for all kids
demo_clean_joined <- demo_clean_joined %>%
  #dplyr::select(ID, contains("age_")) %>%
  dplyr::rowwise() %>%
  dplyr::mutate(
    kids_age_mean = mean(c_across(age_eldestkid:age_onlykid), na.rm = TRUE),
    kids_age_sd = ifelse(
      num_kids_house > 1,
      sd(c_across(age_eldestkid:age_onlykid), na.rm = TRUE),
      0
    ),
    .after = age_onlykid
  ) %>%
  dplyr::ungroup() %>%
  mutate(num_kids_house = as.numeric(num_kids_house))


# Combining all this info together
demo_all <- list(
  # Demographic data (removing duplicated columns)
  demo_clean_joined %>% select(-c(couple_code, group, )),
  # Correct ID columns (removing duplicated columns)
  ESM_ID_key %>% select(-c(`desc(group)`, first_day)),
  # Info on qualitative ESM boxes
  ESM_gen_bypn,
  # Info on quantitative ESM responses
  ESM_quant_bypn
) %>%
  reduce(inner_join, by = "ID") %>%
  # Removing participants where don't have all info (those who did not fill in any Qual boxes)
  dplyr::filter(!is.na(age))

# Info can check alongside quotes
participant_info <- demo_all %>%
  dplyr::select(
    ID,
    group,
    couple_code,
    gender,
    age,
    num_kids_house,
    age_eldestkid,
    age_youngestkid,
    age_onlykid,
    spouse_gender,
    years_w_spouse,
    psych_treatment,
    psych_treatment_length,
    PBA_total,
    GAD,
    BR2,
    BDI,
    Compliance,
    Exh_mean,
    Dist_mean,
    TimeWithKids_mean,
    HoursSlept_mean
  )

# General demographic info want to report
demo_main <- demo_all %>%
  dplyr::select(
    -c(
      num_kids,
      age_eldestkid,
      age_kid2,
      age_kid3,
      age_youngestkid,
      spouse_gender,
      job_change,
      age_onlykid,
      job_change_expl,
      psych_treatment_length,
      formr,
      first_day
    )
  )


# Main demographic info into one dataframe
demo_table1data <- demo_main %>%
  dplyr::select(
    # MAB - can reorder these
    group,
    age,
    num_kids_house, # Figure out how to make this appear as average (MAB)
    kids_age_mean,
    years_w_spouse, # Remove unknown MAB
    years_of_study,
    PBA_total,
    GAD,
    BR2,
    BDI,
    ContextBoxesFilled,
    Compliance
  )

# Generating first table with mean & SD (can't put multiple separate columns that aren't group via gt_summary)
tbl_1a <- tbl_summary(
  demo_table1data,
  by = group,
  type = list(num_kids_house ~ "continuous"),
  statistic = all_continuous() ~ "{mean} ({sd})",
  digits = list(
    all_continuous() ~ 1,
    Compliance ~ c(2, 2) # getting 3 digits after . for compliance
  ),
  missing = "no"
)

# Generating second table with range
tbl_1b <-
  tbl_summary(
    demo_table1data,
    by = group,
    type = list(num_kids_house ~ "continuous"),
    statistic = all_continuous() ~ "{min}–{max}",
    digits = list(
      all_continuous() ~ 1,
      Compliance ~ c(2, 2) # getting 3 digits after . for compliance
    ),
    missing = "no"
  )

# Merging these two together
tbl_1 <-
  tbl_merge(
    tbls = list(tbl_1a, tbl_1b)
  )

# Save table as Word doc
as_flex_table(tbl_1) |>
  flextable::save_as_docx(path = here::here("Tables", "Table_numdemo.docx"))

# With other demographic (here, categorical) variables
table_other <- demo_main %>%
  dplyr::select(group, occupation, income, psych_treatment) %>%
  tbl_summary(
    by = group,
    statistic = list(
      # all_continuous() ~ "{mean} ({sd})", # add range MAB
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = all_continuous() ~ 1
  )

# Save table as Word doc
as_flex_table(table_other) |>
  flextable::save_as_docx(path = here::here("Tables", "Table_catdemo.docx"))

# WITH ESM variables
table_ESM <- demo_main %>%
  dplyr::select(
    group,
    ContextBoxesFilled,
    Compliance,
    Exh_mean,
    Dist_mean,
    FedUp_mean,
    KidsDiff_mean,
    BxtoKidsPos_mean,
    BxtoKidsNeg_mean,
    PartnerSupport_mean,
    PartnerConflict_mean,
    SocialSupport_mean,
    Resources_mean,
    TimeWithKids_mean,
    HoursSlept_mean
  ) %>%
  tbl_summary(
    by = group,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})" #, # add range MAB
    ),
    digits = all_continuous() ~ 1
  )


# Save table as Word doc
as_flex_table(table_ESM) |>
  flextable::save_as_docx(path = here::here("Tables", "Table_ESM.docx"))


# General study info ----------------------------------------------------------

# INFO on how many context boxes filled:
sum(demo_all$ContextBoxesFilled)
# 648

mean(demo_all$ContextBoxesFilled)
# 9.818182

median(demo_all$ContextBoxesFilled)
# 5

length(unique(demo_all$ID))


### GENERATING GROUP COMPARISONS
demo_all_groups <- demo_all %>%
  mutate(
    PBA_cutoff = case_when(
      PBA_total < 52.7 ~ "Low",
      PBA_total > 86.3 ~ "High",
      .default = "At risk"
    ),
    PBA_cutoff = factor(PBA_cutoff, levels = c("Low", "At risk", "High"))
  ) %>% # MAB - check later no NAs !!
  mutate(
    kid_under_2 = if_else(
      coalesce(if_any(starts_with("age"), ~ .x < 2), FALSE),
      "Kid(s) under 2",
      "Older kid(s)"
    )
  )


# ---- SETTINGS -------------------------------------------------------------

# Desired order of the GROUPING levels, per scheme (top to bottom on the plot).
# The strings must match the values in the data exactly (case, spaces).
level_orders <- list(
  PBA_cutoff = c("Low", "At risk", "High"), # <- EDIT ME if needed
  group = NULL, # NULL = alphabetical order
  kid_under_2 = NULL # NULL = alphabetical order
)


# X-axis lower limit per outcome. Default for all variables is c(0, NA).
# Only listing here the variables that need to extend below zero (e.g., BR2)
# or want the x-axis to go to a certain number (e.g., ESM variables on a 0-100 scale)
x_limits <- list(
  BR2 = c(-150, 150),
  Exh_mean = c(0, 100),
  Dist_mean = c(0, 100),
  FedUp_mean = c(0, 100)
)

# Vertical cutoff lines (x-intercepts) per outcome. NULL = no line. For clinical variables
cutoff_lines <- list(
  BDI = c(20, 29), # BDI-II:  moderate / severe
  GAD = c(10, 15) # GAD-7:  moderate / severe
)

# Hiding points that are 'extreme' per graph to lessen chances of identification
hide_points_above <- list(FedUp_mean = 70, TimeWithKids_mean = 15) # variables not listed keep all points


# ---- Data prep -------------------------------------------------------------
prep_raincloud <- function(
  data,
  outcome,
  group_labels,
  level_orders = NULL
) {
  group_vars <- names(group_labels)

  d <- data %>%
    # ID is carried along so rows_to_drop also applies to the Full sample panel
    select(all_of(c(group_vars, outcome, "ID"))) %>%
    pivot_longer(
      all_of(group_vars),
      names_to = "scheme",
      values_to = "level"
    ) %>%
    bind_rows(
      data %>%
        select(all_of(c(outcome, "ID"))) %>%
        mutate(scheme = "Full sample", level = "All participants")
    ) %>%
    mutate(
      scheme = factor(scheme, levels = c("Full sample", group_vars)),
      level = as.character(level) # start clean: pivot_longer coerced to character
    )

  # Re-apply the intended order of the GROUPING levels, AFTER all reshaping
  if (!is.null(level_orders)) {
    # Safety check: warn about values not covered by the supplied orders
    for (v in group_vars) {
      supplied <- level_orders[[v]]
      if (is.null(supplied)) {
        next
      }
      off <- setdiff(unique(na.omit(d$level[d$scheme == v])), supplied)
      if (length(off) > 0) {
        warning(
          "In scheme '",
          v,
          "', values not listed in level_orders: ",
          paste(off, collapse = ", "),
          " — they will be placed at the end of the axis. Check spelling/spacing."
        )
      }
    }

    # Combined level vector: "All participants" first, then each scheme's
    # levels in the user's order; unlisted levels keep data order at the end.
    supplied <- unique(unlist(level_orders[group_vars]))
    remaining <- setdiff(
      unique(d$level[d$scheme != "Full sample"]),
      supplied
    )
    d <- d %>%
      mutate(
        level = factor(
          level,
          levels = c("All participants", supplied, remaining)
        )
      )
  } else {
    d <- d %>% mutate(level = factor(level))
  }

  d
}

# ---- Plot function ----------------------------------------------------------
plot_raincloud <- function(
  data,
  outcome,
  outcome_labels,
  group_labels,
  level_orders = NULL,
  hide_points_above,
  rows_to_drop = NULL,
  x_limits = c(0, NA),
  cutoffs = NULL,
  pt_alpha = 0.40,
  pt_size = 1.2
) {
  d <- prep_raincloud(
    data,
    outcome,
    group_labels,
    level_orders
  )

  p <- ggplot(d, aes(x = .data[[outcome]], y = fct_rev(level), fill = level)) +
    stat_halfeye(
      adjust = 0.6,
      width = 0.7,
      justification = -0.1,
      .width = 0,
      point_colour = NA,
      alpha = 0.7
    ) +
    geom_boxplot(
      fill = NA,
      width = 0.15,
      outlier.shape = NA,
      linewidth = 0.7,
      position = position_nudge(y = 0.1)
    ) +
    geom_jitter(
      # Hiding extreme points per graph, specified thresholds above
      data = function(x) {
        thresh <- hide_points_above[[outcome]]
        if (is.null(thresh)) {
          return(x)
        } # no threshold for this variable
        x[is.na(x[[outcome]]) | x[[outcome]] <= thresh, ]
      },
      aes(color = level),
      alpha = pt_alpha,
      size = pt_size,
      position = position_jitter(width = 0.03, height = 0.1)
    ) +
    scale_fill_discrete(guide = "none") +
    scale_color_discrete(guide = "none") +
    labs(title = outcome_labels[[outcome]], x = NULL, y = NULL) +
    theme(plot.title = element_text(face = "bold", size = 13))

  # Vertical cutoff lines, if specified for this outcome
  if (!is.null(cutoffs)) {
    p <- p +
      geom_vline(
        xintercept = cutoffs,
        linetype = "dashed",
        linewidth = 0.5,
        colour = "grey30"
      )
  }

  # Facet by grouping scheme
  p <- p +
    ggforce::facet_col(
      facets = vars(scheme),
      scales = "free_y",
      space = "free"
    )

  # X-axis limits (default c(0, NA); per-variable overrides via x_limits)
  p <- p + scale_x_continuous(limits = x_limits)

  p
}

# ---- Labels -----------------------------------------------------
outcomes_labels <- c(
  PBA_total = "PBA total score",
  BR2 = "Parenting resources (BR2)",
  BDI = "Depression (BDI)",
  GAD = "Anxiety (GAD)",
  Exh_mean = "Emotional Exhaustion (mean)",
  Dist_mean = "Emotional Distance (mean)",
  FedUp_mean = "Feeling fed up (mean)",
  TimeWithKids_mean = "Time with kids (mean)"
)

group_labels <- c(
  "PBA_cutoff" = "PBA cutoff",
  "group" = "Study sample",
  "kid_under_2" = "Child age"
)

outcome_vars <- names(outcomes_labels)

# ---- Combined figure: per group & per variable ------------------------------
plots_groups <- map(
  outcome_vars,
  ~ plot_raincloud(
    demo_all_groups,
    .x,
    outcomes_labels,
    group_labels,
    level_orders = level_orders,
    hide_points_above = hide_points_above,
    rows_to_drop = rows_to_drop,
    x_limits = if (!is.null(x_limits[[.x]])) x_limits[[.x]] else c(0, NA),
    cutoffs = cutoff_lines[[.x]]
  )
) %>%
  set_names(outcome_vars)


combined_groups <- wrap_plots(plots_groups, ncol = 2)

ggsave(
  here::here("Figures", "rainclouds_combined.png"),
  combined_groups,
  width = 10,
  height = 16,
  units = "in",
  dpi = 300
)
