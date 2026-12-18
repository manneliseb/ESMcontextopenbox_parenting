# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 1) Libraries & Importing Data ----------------------------------------------------------
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

library(tidyverse)
library(irrCAC)

data_IRA <- readr::read_csv(here::here(
  "Data",
  "Raw",
  "Text open box fills copy (v2)-Intrarater_ToDownload.csv"
))

# As "NAs" are also coding choices, replacing in dataset with "(No Code Chosen)"
data_IRA <- data_IRA %>% replace(is.na(.), "(No code chosen)")


# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Functions ------------------------------------------------------------------
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Sources & info:
# Weighting: https://cran.r-project.org/web/packages/irrCAC/vignettes/weighting.html
# General approach (Krippendorf's alpha & MASI) : https://stats.stackexchange.com/questions/407453/krippendorffs-alpha-in-r-for-multi-label-annotation
# Code adapted from here: https://gdmcdonald.github.io/multi-label-inter-rater-agreement/Multi-Label_Agreement.html

# MASI similarity (weights for intra-reliability agreement metric, Krippendorf's Alpha)
masi <- function(x, y, sep = ",") {
  # Define the labels for each rater
  lab_x <- str_split(x, sep)[[1]]
  lab_y <- str_split(y, sep)[[1]]

  intersection <- intersect(lab_x, lab_y)
  union_set <- union(lab_x, lab_y)

  # MASI distance formula
  jaccard <- length(intersection) / length(union_set)
  monotonicity <- length(intersection) / min(length(lab_x), length(lab_y))

  # MASI combines Jaccard with monotonicity
  masi <- jaccard * monotonicity

  return(masi) # Return as MASI similarity (so can go correctly into weight matrix later)
}


# Creating weight matrix with MASI distances
MASI_similarity_matrix <- function(df, sep = ",") {
  labels_all_combos <- sort(unique(unlist(df))) # alphabetical sorted list of all strings of labels

  num_label_combos <- length(labels_all_combos) # number of combinations above

  masi_sim_mat <- matrix(
    nrow = num_label_combos,
    ncol = num_label_combos,
    dimnames = list(labels_all_combos, labels_all_combos)
  )

  for (i in 1:num_label_combos) {
    for (j in 1:num_label_combos) {
      masi_sim_mat[i, j] <- masi(
        x = labels_all_combos[i],
        y = labels_all_combos[j],
        sep = sep
      )
    }
  }

  return(masi_sim_mat)
}


# Also getting row/text-level agreement (Jaccard similarity)
calculate_multilabel_agreement <- function(
  rater1_col,
  rater2_col,
  separator = ","
) {
  # Function to process a single row
  calculate_row_agreement <- function(labels1, labels2) {
    # Split labels and clean whitespace
    set1 <- trimws(unlist(strsplit(labels1, separator)))
    set2 <- trimws(unlist(strsplit(labels2, separator)))

    # Remove empty strings
    set1 <- set1[set1 != ""]
    set2 <- set2[set2 != ""]

    # Calculate intersection and union
    intersection <- length(intersect(set1, set2))
    union_size <- length(union(set1, set2))

    # Calculate agreement (Jaccard similarity)
    if (union_size == 0) {
      return(1.0) # Both empty = perfect agreement
    } else {
      return(intersection / union_size)
    }
  }

  # Apply to each row
  agreements <- mapply(calculate_row_agreement, rater1_col, rater2_col)

  return(agreements)
}

# Putting it all together

comparing_codes <- function(df, col1, col2) {
  # Selecting relevant columns (orig & IRA codes, for tone content codes)
  data <- df %>% select(col1, col2)

  # Getting weights (MASI)
  weights <- MASI_similarity_matrix(data)

  # Calculating Krippendorf's Kappa
  k_alpha <- irrCAC::krippen.alpha.raw(
    data,
    weights = weights,
    categ.labels = rownames(weights)
  )

  # Getting Jaccard Similarity indices per row/text (& adding straight to main dataset)
  j_sim <- calculate_multilabel_agreement(data[[col1]], data[[col2]])

  return(list(
    k_alpha = k_alpha$est,
    j_sim_mean = mean(j_sim, na.rm = T),
    rows_j_sim = j_sim
  ))
}

# Getting for each type of benchmark (Altman, Fleiss, ...) just the cumulative
# probability & interpretation string, to put in the later results table
# (for more info: #
# https://cran.csiro.au/web/packages/irrCAC/vignettes/benchmarking.html)

benchmarks <- function(coeff, se) {
  # Altman
  altman <- altman.bf(coeff, se)

  # Need to reorder factor levels according to actual order
  altman$Altman <- factor(
    altman$Altman,
    levels = c("Poor", "Fair", "Moderate", "Good", "Very Good")
  )

  # Getting cumulative probability from table
  CumProb_Altman <- altman %>%
    mutate(CumProb = as.numeric(CumProb)) %>%
    filter(CumProb > 0.95) %>%
    slice_max(as.integer(Altman)) %>%
    pull(CumProb)

  # Getting benchmark / interpretation from table
  Benchmark_Altman <- altman %>%
    mutate(CumProb = as.numeric(CumProb)) %>%
    filter(CumProb > 0.95) %>%
    slice_max(as.integer(Altman)) %>%
    pull(Altman) %>%
    as.character

  # LANDIS ---
  landis <- landis.koch.bf(coeff, se)

  # Need to reorder factor levels according to actual order
  landis$`Landis-Koch` <- factor(
    landis$`Landis-Koch`,
    levels = c(
      "Poor",
      "Slight",
      "Fair",
      "Moderate",
      "Substantial",
      "Almost Perfect"
    )
  )

  # Getting cumulative probability from table
  CumProb_Landis <- landis %>%
    mutate(CumProb = as.numeric(CumProb)) %>%
    filter(CumProb > 0.95) %>%
    slice_max(as.integer(`Landis-Koch`)) %>%
    pull(CumProb)
  # ( FYI - slicing differently bc the factors are not in correct order...)

  # Getting benchmark / interpretation from table
  Benchmark_Landis <- landis %>%
    mutate(CumProb = as.numeric(CumProb)) %>%
    filter(CumProb > 0.95) %>%
    slice_max(as.integer(`Landis-Koch`)) %>%
    pull("Landis-Koch") %>%
    as.character

  # FLEISS ---
  Fleiss <- fleiss.bf(coeff, se)

  # Need to reorder factor levels according to actual order
  Fleiss$Fleiss <- factor(
    Fleiss$Fleiss,
    levels = c("Poor", "Intermediate to Good", "Excellent")
  )

  # Getting cumulative probability from table
  CumProb_Fleiss <- Fleiss %>%
    mutate(CumProb = as.numeric(CumProb)) %>%
    filter(CumProb > 0.95) %>%
    slice_max(as.integer(Fleiss)) %>%
    pull(CumProb)

  # Getting benchmark / interpretation from table
  Benchmark_Fleiss <- Fleiss %>%
    mutate(CumProb = as.numeric(CumProb)) %>%
    filter(CumProb > 0.95) %>%
    slice_max(as.integer(Fleiss)) %>%
    pull(Fleiss) %>%
    as.character

  df <- data.frame(
    CumProb_Altman,
    Benchmark_Altman,
    CumProb_Landis,
    Benchmark_Landis,
    CumProb_Fleiss,
    Benchmark_Fleiss
  )

  return(df)
}

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Applying to data -----------------------------------------------------------
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Making empty table for reliability values
IRA_values <- tribble(
  ~CodeType   , ~Krippendorf        , ~KrippSE , ~JaccardSim     , ~Altman , ~Altman_CumProb ,
  ~LandisKoch , ~LandisKoch_CumProb , ~Fleiss  , ~Fleiss_CumProb
)

# Making dataframe with just row info to add row-wise similarity to
IRA_row_rels <- data_IRA %>% select(TextCode)

# Main codes ------------------------------------------------------------------

main <- comparing_codes(data_IRA, "Codes_orig", "Codes_IRA")


# Checking reliability benchmarks with Altman benchmarks
# For explanation, see: https://cran.r-project.org/web/packages/irrCAC/vignettes/benchmarking.html
# Ref for Altman benchmarks: Altman, D.G. (1991). Practical Statistics for Medical Research. Chapman and Hall.
altman_main <- altman.bf(main$k_alpha$coeff.val, main$k_alpha$coeff.se)
main_benchmarks <- benchmarks(main$k_alpha$coeff.val, main$k_alpha$coeff.se)

# Adding reliability values to table
IRA_values <- IRA_values %>%
  add_row(
    CodeType = "Main",
    Krippendorf = main$k_alpha$coeff.val,
    KrippSE = main$k_alpha$coeff.se,
    JaccardSim = main$j_sim_mean,
    Altman = main_benchmarks$Benchmark_Altman,
    Altman_CumProb = main_benchmarks$CumProb_Altman,
    LandisKoch = main_benchmarks$Benchmark_Landis,
    LandisKoch_CumProb = main_benchmarks$CumProb_Landis,
    Fleiss = main_benchmarks$Benchmark_Fleiss,
    Fleiss_CumProb = main_benchmarks$CumProb_Fleiss
  )

# Adding row-level similarity to full dataframe
IRA_row_rels <- IRA_row_rels %>% add_column(MainCodes = main$rows_j_sim)


# Writing type ------------------------------------------------------------------

writing_type <- comparing_codes(data_IRA, "WritingType_orig", "WritingType_IRA")


# Checking reliability benchmarks with Altman benchmarks
writing_benchmarks <- benchmarks(
  writing_type$k_alpha$coeff.val,
  writing_type$k_alpha$coeff.se
)

# Adding reliability values to table
IRA_values <- IRA_values %>%
  add_row(
    CodeType = "WritingType",
    Krippendorf = writing_type$k_alpha$coeff.val,
    KrippSE = writing_type$k_alpha$coeff.se,
    JaccardSim = writing_type$j_sim_mean,
    Altman = writing_benchmarks$Benchmark_Altman,
    Altman_CumProb = writing_benchmarks$CumProb_Altman,
    LandisKoch = writing_benchmarks$Benchmark_Landis,
    LandisKoch_CumProb = writing_benchmarks$CumProb_Landis,
    Fleiss = writing_benchmarks$Benchmark_Fleiss,
    Fleiss_CumProb = writing_benchmarks$CumProb_Fleiss
  )

# Adding row-level similarity to full dataframe
IRA_row_rels <- IRA_row_rels %>%
  add_column(WritingType = writing_type$rows_j_sim)

# Setting ------------------------------------------------------------------

setting <- comparing_codes(data_IRA, "Setting_orig", "Setting_IRA")

# Checking reliability benchmarks with Altman benchmarks
setting_benchmarks <- benchmarks(
  setting$k_alpha$coeff.val,
  setting$k_alpha$coeff.se
)

# Adding reliability values to table
IRA_values <- IRA_values %>%
  add_row(
    CodeType = "Setting",
    Krippendorf = setting$k_alpha$coeff.val,
    KrippSE = setting$k_alpha$coeff.se,
    JaccardSim = setting$j_sim_mean,
    Altman = setting_benchmarks$Benchmark_Altman,
    Altman_CumProb = setting_benchmarks$CumProb_Altman,
    LandisKoch = setting_benchmarks$Benchmark_Landis,
    LandisKoch_CumProb = setting_benchmarks$CumProb_Landis,
    Fleiss = setting_benchmarks$Benchmark_Fleiss,
    Fleiss_CumProb = setting_benchmarks$CumProb_Fleiss
  )

# Adding row-level similarity to full dataframe
IRA_row_rels <- IRA_row_rels %>% add_column(Setting = setting$rows_j_sim)


# People ------------------------------------------------------------------

people <- comparing_codes(data_IRA, "People_orig", "People_IRA")

# Checking reliability benchmarks with Altman benchmarks
people_benchmarks <- benchmarks(
  people$k_alpha$coeff.val,
  people$k_alpha$coeff.se
)

# Adding reliability values to table
IRA_values <- IRA_values %>%
  add_row(
    CodeType = "People",
    Krippendorf = people$k_alpha$coeff.val,
    KrippSE = people$k_alpha$coeff.se,
    JaccardSim = people$j_sim_mean,
    Altman = people_benchmarks$Benchmark_Altman,
    Altman_CumProb = people_benchmarks$CumProb_Altman,
    LandisKoch = people_benchmarks$Benchmark_Landis,
    LandisKoch_CumProb = people_benchmarks$CumProb_Landis,
    Fleiss = people_benchmarks$Benchmark_Fleiss,
    Fleiss_CumProb = people_benchmarks$CumProb_Fleiss
  )

# Adding row-level similarity to full dataframe
IRA_row_rels <- IRA_row_rels %>% add_column(People = people$rows_j_sim)


# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Exporting ------------------------------------------------------------------
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Full demographic info
readr::write_csv(
  IRA_values,
  here::here("data", "processed", "IRA_table_overallvalues.csv")
)


# These are the reliability per row of checked data, & were put back into the full code spreadsheet to check and adapt codes
readr::write_csv(
  IRA_row_rels,
  here::here("data", "processed", "IRA_table_byrow.csv")
)
