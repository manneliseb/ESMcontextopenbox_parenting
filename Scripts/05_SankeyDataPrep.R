# Sankey diagrams - unique frequency, proportional splitting
# Step-by-step version (no functions), CSV output only.
#
# Level 2 -> 1 edge values = SUM of the relevant level 3 -> 2 edges,
# so each level 1 node occupies exactly as much vertical space as the
# level 3 codes flowing into it (via its level 2 groupings).

library(here)
library(tidyverse)

#### STEP 1: IMPORT DATA ####
codes <- read.csv(
  here::here("Data", "Raw", "Codebook_ codes-Grid view_forSankey.csv"),
  fileEncoding = "UTF-8-BOM",
  check.names = FALSE
) %>%
  rename_with(trimws) %>% # <-- FIX: normalises 'Code ' -> 'Code', etc.
  mutate(Code = trimws(Code))

# Clean whitespace in labels and drop zero-frequency codes
codes <- codes %>%
  mutate(across(where(is.character), ~ str_squish(.x))) %>%
  filter(Frequency > 0) %>%
  # Recode too-long variables
  mutate(
    Code = replace_values(
      Code,
      "Childcare/household tasks mainly managed by others (not partner - extended family or babysitter)" ~ "Childcare/household tasks mainly managed by others",
      "Difficulty managing work schedule with other household schedules (watching kids/school; partner's schedule)" ~ "Difficulty managing work schedule with other household schedules",
      "Getting along better/well with partner (or less conflicts than previously)" ~ "Getting along better/less conflicts with partner"
    )
  ) %>%
  # Rename columns names so easier to handle
  rename(HighGroup = `Larger groupings`) %>%
  rename(MedGroup = `IRA groupings`)

# Larger categories (making sure mapping works correctly for larger categories)
lookup_largercategories <- read.csv(
  here::here("Data", "Raw", "IRA groupings-Grid view_forSankey.csv"),
  fileEncoding = "UTF-8-BOM",
  check.names = FALSE
) %>%
  rename(MedGroup = Name) %>%
  rename(Code = `Codebook: codes`) %>%
  rename(HighGroup = `Larger categories`) %>%
  select(Code, MedGroup, HighGroup)

#### STEP 2: BUILD AND EXPORT TABLES for later Sankey usage ####

## 2a. Level 3 -> 2 links (one row per code x grouping)
links_32 <- codes %>% #codes_split %>%
  # Making sure each row has a unique mapping of code to medgroup lbael
  separate_rows(MedGroup, sep = ",(?![^()]*\\))") %>%
  mutate(
    MedGroup = str_squish(str_remove_all(MedGroup, '\\"'))
  ) %>%
  transmute(
    source = Code,
    target = MedGroup,
    level_source = 3,
    level_target = 2,
    value = `Unique frequency all parents`,
    value_PB = `Unique frequency (PB)`,
    value_gen = `Unique frequency (GEN)`
  ) %>%
  distinct()

## 2b. Level 2 -> 1 links = SUM of the relevant 3 -> 2 edges
links_21 <- links_32 %>%
  group_by(target) %>%
  summarize(
    value = sum(value),
    value_PB = sum(value_PB),
    value_gen = sum(value_gen),
    .groups = "drop"
  ) %>%
  # Getting highest level categories from lookup (to ensure an accurate mapping)
  left_join(lookup_largercategories, by = c("target" = "MedGroup")) %>%
  transmute(
    source = target,
    target = HighGroup,
    level_source = 2,
    level_target = 1,
    value,
    value_PB,
    value_gen
  )

## 2c. Assemble the 3-level table (columns expected by the HTML code)
df_3level <- bind_rows(links_32, links_21) %>%
  select(
    source,
    target,
    level_source,
    level_target,
    value,
    value_PB,
    value_gen
  ) %>%
  arrange(desc(level_source)) # level 3 rows first, then 2, then 1

## 2d. 2-level table for the main article:
## drop the 2 -> 1 links so thicknesses reflect level 3 codes
df_2level <- df_3level %>%
  filter(level_target != 1)

## 2e. Export CSV

# With data from all parents
write.csv(
  df_3level,
  here::here(
    "Sankey",
    "Sankeydata_3level_uniquefreq.csv"
  ),
  row.names = FALSE
)

# write.csv(
#   df_2level,
#   here::here(
#     "Sankey",
#     "Sankeydata_2level_uniquefreq.csv"
#   ),
#   row.names = FALSE
# )
