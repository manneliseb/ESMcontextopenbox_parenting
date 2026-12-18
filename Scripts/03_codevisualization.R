# Libraries:
library(here) # for relative paths within project
library(tidyverse) # also loads lubridate (02)
library(khroma)

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 1) Importing Data ----------------------------------------------------------

# Version with new dataset (after IRA)
dataset_coded <- readr::read_csv(
  here::here(
    "Data",
    "Raw",
    "Text open box fills copy (v2)-Grid view-2026-12-15.csv"
  ),
  col_types = cols(TextCode = col_character())
) %>%
  #just keeping relevant columns (not ones used in first version, for notes, etc.), plus renaming
  dplyr::select(
    TextCode,
    couple_code,
    Codes = "Codes_orig",
    Process = "Process_orig",
    WritingType = "WritingType_orig",
    Setting = "Setting_orig",
    People = "People_orig",
    MidCategory = "IRA groupings (à partir de Codes_orig)",
    BigCategory = "Larger groupings (à partir de Codes_orig)"
  )

# ESM data (for later graphs):
ESM_data <- readr::read_csv2(here::here(
  "data",
  "processed",
  "ESM_context.csv"
)) %>%
  dplyr::select(ID = "ID.2", Day = "n_obs", ESM_exhaustion:ESM_hours_slept) %>%
  dplyr::mutate(Day = as.integer(Day))

# Importing color palette (Paul Tol's nightfall)
palette_nightfall <- khroma::colour("nightfall")(17)


# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#2) Formatting Data ----------------------------------------------------------
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Function to only split on commas that are OUTSIDE double quotes
# (Bc some codes have commas inside, & these are signalled by quotation marks)
# Then remove white space & surrounding quotes
split_csv_safe <- function(x) {
  stringr::str_split(x, ',(?=(?:[^"]*"[^"]*")*[^"]*$)') %>%
    purrr::map(~ stringr::str_trim(.x) %>% stringr::str_remove_all('^"|"$'))
}

### 2.1: Coded data -----------------------------------------------------
data_coded_clean <- dataset_coded %>%

  # Recreating column for participant ID (and obs numb separate)
  tidyr::separate_wider_delim(TextCode, delim = ".", names = c("ID", "Day")) %>%

  # Separating coded columns into lists of codes,
  # ignoring commas inside quoted strings
  dplyr::mutate(
    dplyr::across(
      c(Codes, WritingType, Process, Setting, People, MidCategory, BigCategory),
      ~ ifelse(is.na(.x), list(NA), split_csv_safe(.x))
    )
  ) %>%
  # Making sure Day is an integer variable
  dplyr::mutate(
    Day = as.integer(Day)
  )


# Making ID a factor variable in numeric order
data_coded_clean$ID <- factor(
  data_coded_clean$ID,
  levels = unique(data_coded_clean$ID)
)

# Number of parents
length(unique(data_coded_clean$ID)) #66


### 2.2: Combined: ESM & Coded data -----------------------------------------------------

# Making ID a factor for ESM data too
ESM_data$ID <- factor(ESM_data$ID, levels = unique(ESM_data$ID))


data_combined <- dplyr::full_join(
  ESM_data,
  data_coded_clean,
  by = c("ID", "Day"),
  relationship = "one-to-many"
)


### 2.3: Frequencies -----------------------------------------------------

# Checking: Calculate frequencies overall & how many people it's linked to
frequencies_perID_WritingType <- data_coded_clean %>%
  tidyr::unnest(WritingType) %>%
  dplyr::filter(!is.na(WritingType)) %>%
  dplyr::add_count(WritingType, name = "WritingType_freq") %>%
  dplyr::group_by(WritingType) %>%
  dplyr::mutate(WritingType_NumPns = n_distinct(ID)) %>%
  dplyr::select(WritingType, WritingType_freq, WritingType_NumPns) %>%
  dplyr::distinct() %>%
  dplyr::arrange(desc(WritingType_freq))

# Checking: Calculate frequencies overall & how many people it's linked to
frequencies_perID_Codes <- data_coded_clean %>%
  tidyr::unnest(Codes) %>%
  dplyr::filter(!is.na(Codes)) %>%
  dplyr::add_count(Codes, name = "Codes_freq") %>%
  dplyr::group_by(Codes) %>%
  dplyr::mutate(Codes_NumPns = n_distinct(ID)) %>%
  dplyr::select(Codes, Codes_freq, Codes_NumPns) %>%
  dplyr::distinct() %>%
  dplyr::arrange(desc(Codes_freq))

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 3) Visualizing data -----------------------------------------------------
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

### 3.1 Writing type: Waffle/tile plot -----------------------------------------------------

#### 3.1.1 Data prep -----------------------------------------------------
data_combined <- data_combined %>%

  tidyr::unnest(WritingType, keep_empty = TRUE) %>%

  dplyr::mutate(
    WritingType = factor(
      WritingType,
      levels = c(
        "Basic contextual information",
        "Events/scheduling",
        "Narrative (reflecting)",
        "Meaning-making (processing)",
        "Emotional tone"
      )
    )
  ) %>%
  dplyr::filter(
    is.na(WritingType) | !str_detect(WritingType, "Emotional tone")
  ) %>%

  arrange(ID, Day, WritingType) %>%
  #ID = as.character(ID)) %>%
  #select(ID, Day, couple_code, WritingType) %>%
  group_by(ID, Day) %>%
  slice_tail() %>% # keeps only code highest in hierarchy...
  ungroup() %>%

  # Get variable with whether NA or not
  dplyr::mutate(
    WritingType = dplyr::case_when(
      is.na(WritingType) ~ "(Quantitative response only)",
      TRUE ~ WritingType
    ),
    WritingType = factor(WritingType)
  ) %>%

  # Reordering factor so it appears in right order in later plots
  mutate(
    WritingType = fct_relevel(
      WritingType,
      "Meaning-making (processing)",
      after = Inf
    )
  )


#### 3.1.2 Plotting -----------------------------------------------------

# Setting colors for different writing types:
# FYI From Paul Tol's color blind safe palettes (https://sronpersonalpages.nl/~pault/)

code_colors <- c(
  "Basic contextual information" = "#E7D4E8",
  "Events/scheduling" = "#9970AB",
  "Narrative (reflecting)" = "#ACD39E",
  "Meaning-making (processing)" = "#1B7837",
  "(Quantitative response only)" = "#F2F0EF"
)


p_writingtypetile <- ggplot2::ggplot(
  data = data_combined,
  aes(x = Day, y = ID, fill = WritingType)
) +

  # tiles for  writing type
  geom_tile(color = "white") + # tiles for whenever a writing type

  # Legend for writing type (without the dot)
  scale_fill_manual(
    name = "Writing Type",
    values = code_colors
  ) +

  # Scale & graph specifics
  scale_y_discrete(name = "Participant", limits = rev) +
  scale_x_continuous(expand = c(.01, 0), breaks = c(seq(7, 56, 7))) + # Marking every week
  theme_minimal() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.ticks = element_blank(),
    axis.text.y = element_blank()
  ) +

  #make tiles square
  coord_equal() +

  # adding line to distinguish PB from couple participants
  #annotate("rect", xmin = 0, xmax = 57, ymin = 42.5, ymax = 66.75, color = "black", fill = NA)
  geom_hline(yintercept = 42.5, linetype = "solid", color = "gray")

# ggsave(
#   here::here("Figures", "Fig_TileWritingType.tiff"),
#   p_writingtypetile,
#   width = 8,
#   height = 8,
#   units = "in",
#   dpi = 300,
# )

# ### 3.5 Categories of content codes: Frequency plots -----------------------------------------------------

# Get data: Categories of codes per person with frequency
ContentCat_Mid_byday <- data_coded_clean %>%
  tidyr::unnest(MidCategory) %>%
  filter(!is.na(MidCategory)) %>%
  count(ID, MidCategory)

# Plotting
p_midcodefreqperpn <- ggplot(
  ContentCat_Mid_byday,
  aes(x = ID, y = n, fill = MidCategory)
) +
  geom_bar(stat = "identity") +
  ggplot2::scale_fill_viridis_d(option = "plasma") +
  theme_bw() +
  labs(
    y = "Number of codes",
    fill = "Mid-level categories of of codes",
    x = "Participants"
  ) +
  theme(
    axis.ticks = element_blank(),
    axis.text.x = element_blank()
  ) +
  scale_y_continuous(limits = c(0, NA), expand = c(0, 0)) #+
# geom_vline(xintercept = 42.5, linetype = "solid", color = "gray")

ggsave(
  here::here("Figures", "SFig_Codefrequency_perpn.tiff"),
  p_midcodefreqperpn,
  width = 14,
  height = 8,
  units = "in",
  dpi = 300,
)


# Prepping data: Highest level categories
ContentCat_Big_byday <- data_coded_clean %>%
  tidyr::unnest(BigCategory) %>%
  filter(!is.na(BigCategory)) %>%
  count(ID, BigCategory)

# Plotting
p_bigcodefreqperpn <- ggplot(
  ContentCat_Big_byday,
  aes(x = ID, y = n, fill = BigCategory)
) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = palette_nightfall) +
  theme_minimal() +
  labs(
    y = "Number of codes",
    fill = "Highest-level categories of of codes",
    x = "Participants"
  ) +
  theme(
    axis.ticks = element_blank(),
    axis.text.x = element_blank()
  ) +
  scale_y_continuous(limits = c(0, NA), expand = c(0, 0))

ggsave(
  here::here("Figures", "SFig_Codefrequency_Bigcat_perpn.tiff"),
  p_bigcodefreqperpn,
  width = 14,
  height = 8,
  units = "in",
  dpi = 300,
)

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#3) Exporting relevant dataframes -----------------------------------------------------
# ( mostly to use later for demographic info / descriptive results)

saveRDS(
  data_combined,
  file = here::here("Data", "Processed", "data_combined.Rda")
)

write_csv(
  frequencies_perID_Codes,
  here::here("Data", "ToShare", "frequencies_perID_Codes.csv")
)

write_csv(
  frequencies_perID_WritingType,
  here::here("Data", "ToShare", "frequencies_perID_WritingType.csv")
)
