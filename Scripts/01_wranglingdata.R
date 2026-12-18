# Libraries:
library(here) # for relative paths within project
library(tidyverse) # also loads lubridate (02)

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 1) Importing Data ----------------------------------------------------------
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Dataset with PB (collected via formr) ----------------------------------------------------------

# Demographic data
data_formr_demo_raw <- readr::read_csv2(here::here(
  "Data",
  "Raw",
  "PB data",
  "demographics_PB.csv"
))
enrolling_survey_batch2 <- readr::read_csv2(here::here(
  # These are the participants w/ access to the box
  "Data",
  "Raw",
  "PB data",
  "Enrolling_survey_tz_anon_SecondBatch.csv"
))

# ESM data
data_formr_ESM_raw <- readr::read_csv(here::here(
  "Data",
  "Raw",
  "PB data",
  "ESM_PB_checkingforcontext.csv"
))

# Post study data
data_formr_feedback <- readr::read_csv(here::here(
  "Data",
  "Raw",
  "PB data",
  "PostStudyQuestions_fr.csv"
))


# Dataset with both parents (collected via mpath) ----------------------------------------------------------

data_mpath <- readr::read_csv2(here::here(
  "Data",
  "Raw",
  "mpath coparenting data",
  "basic_mpathdata_2023-09-18.csv"
))

# Importing the couple codes wrote manually...
mpath_couplecode <- readr::read_csv2(here::here(
  "Data",
  "Raw",
  "mpath coparenting data",
  "mpath_demo_couplecode.csv"
))


# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 2) Processing data -----------------------------------------------------
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

### 2.1 DATASET: PB/formr -----------------------------------------------------

#### 2.1.1 Demographic & Questionnaire: Formatting -----------------------------------------------------

# Formatting demographics info, getting subscale scores
data_formr_demo <- data_formr_demo_raw %>%
  # taking out test entries & researcher accounts
  dplyr::filter(session != "") %>%
  dplyr::filter(!grepl('testaccount', session, ignore.case = T)) %>%
  dplyr::select(-created, -modified, -expired) %>%
  # Shortening ID string
  dplyr::mutate(ID = stringr::str_sub(session, start = 7, end = 10)) %>%
  dplyr::relocate(ID) %>%
  #Aggregating PBA features and total scores
  dplyr::mutate(PBA_Exh = rowSums(dplyr::select(., contains("_Exh")))) %>%
  dplyr::mutate(PBA_Dist = rowSums(dplyr::select(., contains("_Dist")))) %>%
  dplyr::mutate(PBA_FedUp = rowSums(dplyr::select(., contains("_Fed")))) %>%
  dplyr::mutate(PBA_Con = rowSums(dplyr::select(., contains("_Con")))) %>%
  dplyr::mutate(
    PBA_total = rowSums(dplyr::select(., PBA_Exh, PBA_Dist, PBA_FedUp, PBA_Con))
  ) %>%
  # Aggregating GAD scores (-1 because they were recorded as 1-4 when in the scale they're scored 0-3)
  dplyr::mutate(GAD = rowSums(dplyr::select(., contains("GAD_")) - 1)) %>%
  # Aggregating Balance betweeen Risks & Resources (BR2) scores
  dplyr::mutate(BR2 = rowSums(dplyr::select(., contains("BRR_")))) %>%
  # Aggregating BDI scores (-1 because they were recorded as 1-4 when in the scale they're scored 0-3)
  dplyr::mutate(BDI = rowSums(dplyr::select(., contains("BDI2_")) - 1)) %>%
  dplyr::select(-session, -(PBA1_Exh3:BDI2_21)) %>%
  # typo for one participant re: age (put 15 but has been with spouse for 14 years & has a 7 yo kid); assuming this is meant to be 35
  dplyr::mutate(age = replace_values(age, 15 ~ 35))


# KIDS' AGES - Getting age info of kids (originally as YYYY/MM) into years

# # first have to correct the info for participants who entered info in incorrect format
data_formr_demo$age_eldestkid[
  data_formr_demo$age_eldestkid == "03/2014"
] <- "2014/03"
data_formr_demo$age_kid2[data_formr_demo$age_kid2 == "12/2017"] <- "2017/12"
data_formr_demo$age_youngestkid[
  data_formr_demo$age_youngestkid == "05/2022"
] <- "2022/05"

# When parent just put year, adding month so that it's read correctly later; will add june (halfway through year)
data_formr_demo$age_eldestkid[
  data_formr_demo$age_eldestkid == "2005"
] <- "2005/06"
data_formr_demo$age_youngestkid[
  data_formr_demo$age_youngestkid == "2008"
] <- "2008/06"

# One parent put month wrong - making June (midway through year)
data_formr_demo$age_kid2[data_formr_demo$age_kid2 == "2010/27"] <- "2010/06"

# Two parents gave incorrect info; correcting after checking with them
data_formr_demo$age_onlykid[
  data_formr_demo$age_onlykid == "08/1970"
] <- "2012/12"
data_formr_demo$age_onlykid[
  data_formr_demo$age_onlykid == "1987/01"
] <- "2022/03"

data_formr_demo <- data_formr_demo %>%
  mutate(
    age_eldestkid = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_eldestkid)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid2 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid2)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid3 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid3)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid4 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid4)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid5 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid5)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid6 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid6)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid7 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid7)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid8 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid8)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_kid9 = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_kid9)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_youngestkid = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_youngestkid)),
        "years"
      ),
      1
    )
  ) %>%
  mutate(
    age_onlykid = round(
      lubridate::time_length(
        difftime(lubridate::dmy_hm(ended), lubridate::ym(age_onlykid)),
        "years"
      ),
      1
    )
  )


#### 2.1.2 ESM: Formatting -----------------------------------------------------

# Getting dataframe with ID & preferred time for each participant
#   (NOTE: Only for batch 2, who had an open box...)

preferred_time_batch2 <- enrolling_survey_batch2 %>%
  # taking out researcher accounts & test accounts (no data)
  dplyr::filter(!is.na(preferred_time)) %>%
  dplyr::filter(!grepl('testaccount', session, ignore.case = T)) %>%
  dplyr::filter(session != "") %>%

  #just keep first 4 letters of session ID and time
  dplyr::mutate(ID = stringr::str_sub(session, start = 7, end = 10)) %>%
  dplyr::select(ID, preferred_time)


# Making sure POSIXct variables have accurate timezone info (if not, causes
# issues when joining datasets later)

data_formr_ESM_raw$created <- lubridate::with_tz(
  data_formr_ESM_raw$created,
  "Europe/Brussels"
)
data_formr_ESM_raw$ended <- lubridate::with_tz(
  data_formr_ESM_raw$ended,
  "Europe/Brussels"
)
data_formr_ESM_raw$modified <- lubridate::with_tz(
  data_formr_ESM_raw$modified,
  "Europe/Brussels"
)
data_formr_ESM_raw$expired <- lubridate::with_tz(
  data_formr_ESM_raw$expired,
  "Europe/Brussels"
)


# Preparing ESM data (e.g., turning 'session' column into 'ID' with only 4 characters, taking out test accounts)

data_formr_ESM <- data_formr_ESM_raw %>%
  dplyr::filter(!grepl('testaccount', session, ignore.case = T)) %>%
  dplyr::filter(session != "") %>% # session ID can't be blank (means not a real participant)
  dplyr::filter(!is.na(ESM_exhaustion)) %>% #taking out timepoints without answers (since participants had to answer to submit the questionnaire)
  dplyr::mutate(ID = stringr::str_sub(session, start = 7, end = 10)) %>%
  dplyr::mutate(
    date = ifelse(
      is.na(ended),
      as.Date(created, tz = "Europe/Brussels"),
      as.Date(ended, tz = "Europe/Brussels")
    )
  ) %>% # creating a date column (without time)
  dplyr::mutate(
    date = as.Date(date, origin = "1970-01-01", tz = "Europe/Brussels")
  ) %>% # Making sure 'date' column is formatted as a date

  # take out session
  dplyr::select(-session) %>%

  # Adding column with preferred time for each participant
  dplyr::left_join(., preferred_time_batch2, by = "ID") %>%

  # Only keeping participants from second batch of data collection (with open box)
  dplyr::filter(!is.na(preferred_time))


### 2.2 DATASET: m-Path/coparent dataset  -----------------------------------------------------

#### 2.2.1 Demographic & Questionnaire: Formatting  -----------------------------------------------------

# Only selecting relevant variables
data_mpath_demo <- data_mpath %>%

  # Two couples started when there were issues with mpath; were told to redo
  # initial questionnaires but only focusing on items for ESM (gender etc) -
  # removing second set for both of them now
  dplyr::filter(timeStampSent != 1676800819) %>% # for one couple (sent at same time)
  dplyr::filter(timeStampSent != 1676847723) %>%

  dplyr::select(
    timeStampSent,
    alias,
    gender_multipleChoice_string,
    age_1_open,
    couple_status_multipleChoice_string,
    years_of_study_open,
    occupation_multipleChoice_index,
    income_multipleChoice_index,
    psych_treatment_yesno,
    num_kids_sliderNeutralPos,
    num_kids_house_sliderNeutralPos,
    spouse_gender_multipleChoice_string,
    years_w_spouse_1_open,
    code_coparent_open,
    job_change_expl_open,
    psych_treatment_length_open,
    label_j2TO_1_open,
    label_j2TO_2_open
  ) %>%

  # taking out test timestamps from researchers
  dplyr::filter(alias != "kalkan") %>%
  dplyr::filter(alias != "blanch8") %>%

  #renaming variables so they align with the formr dataset
  dplyr::rename(age_youngestkid = label_j2TO_1_open) %>%
  dplyr::rename(age_eldestkid = label_j2TO_2_open) %>%

  dplyr::rename_with(~ sub("_multipleChoice_string", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_multipleChoice_index", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_sliderNeutralPos", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_1_open", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_open", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_yesno", "", .x), everything()) %>%
  dplyr::rename(ID = alias) %>%

  # Removing ESM rows (NA for demographic variables)
  dplyr::filter(!is.na(age))


### Getting age info in years for kids (here: just oldest/only, & youngest)

# Two parent didn't put month; matching partner's input
data_mpath_demo$age_eldestkid[
  data_mpath_demo$age_eldestkid == "2021"
] <- "2021/06"
data_mpath_demo$age_eldestkid[
  data_mpath_demo$age_eldestkid == "2019"
] <- "2019//09"
# Correcting one error
data_mpath_demo$age_eldestkid[
  data_mpath_demo$age_eldestkid == "2020/04\n"
] <- "2020/04"


data_mpath_demo <- data_mpath_demo %>%

  # Putting date info in correct format
  dplyr::mutate(
    ended = as.Date(as.POSIXct(timeStampSent)),
    age_eldestkid = round(
      lubridate::time_length(
        difftime(ended, lubridate::ym(age_eldestkid)),
        "years"
      ),
      1
    ),
    age_youngestkid = round(
      lubridate::time_length(
        difftime(ended, lubridate::ym(age_youngestkid)),
        "years"
      ),
      1
    )
  ) %>%
  dplyr::select(-c(ended, timeStampSent)) # no longer need these columns


#Aggregating PBA features and total scores
demo_mpath_q <- data_mpath %>%

  # removed doubled questionnaires again
  dplyr::filter(timeStampSent != 1676800819) %>% # for one couple (sent at same time)
  dplyr::filter(timeStampSent != 1676847723) %>%

  dplyr::select(
    alias,
    PBA1_Exh3_multipleChoice_index:"Perte d'intérêt pour le sexe_multipleChoice_likert"
  ) %>%
  # Removing other response styles
  dplyr::select(!ends_with("_multipleChoice_string")) %>%
  dplyr::select(!ends_with("_multipleChoice_index")) %>% # this codes from 1-7 vs 0-6 in m-path

  # taking out test timestamps from researchers
  dplyr::filter(alias != "kalkan") %>%
  dplyr::filter(alias != "blanch8") %>%

  # Formatting questionnaire in same manner
  dplyr::rename_with(~ sub("_multipleChoice_likert", "", .x), everything()) %>% # This reflects correct coding in m-path
  dplyr::rename(ID = alias) %>%

  # Removing ESM rows (NA for demographic variables)
  dplyr::filter(!is.na(PBA1_Exh3)) %>%

  # Aggregating into questionnaire scores (checked correct scores: 0-6)
  dplyr::mutate(PBA_Exh = rowSums(dplyr::select(., contains("_Exh")))) %>%
  dplyr::mutate(PBA_Dist = rowSums(dplyr::select(., contains("_Dist")))) %>%
  dplyr::mutate(PBA_FedUp = rowSums(dplyr::select(., contains("_Fed")))) %>%
  dplyr::mutate(PBA_Con = rowSums(dplyr::select(., contains("_Con")))) %>%
  dplyr::mutate(
    PBA_total = rowSums(dplyr::select(., PBA_Exh, PBA_Dist, PBA_FedUp, PBA_Con))
  ) %>%
  # Aggregating GAD scores (checked correct scores: 0-3)
  dplyr::mutate(GAD = rowSums(dplyr::select(., contains("GAD_")))) %>%
  # Aggregating Balance betweeen Risks & Resources (BR2) scores
  dplyr::mutate(BR2 = rowSums(dplyr::select(., contains("BRR_")))) %>%
  # Aggregating BDI scores (checked correct scores: 0-3)
  dplyr::mutate(
    BDI = rowSums(
      dplyr::select(., "Tristesse":"Perte d'intérêt pour le sexe")
    )
  ) %>%
  dplyr::select(-(PBA1_Exh3:"Perte d'intérêt pour le sexe"))


# Joining the questionnaire data with the rest of the demographic data
data_mpath_demo <- full_join(data_mpath_demo, demo_mpath_q, by = "ID")

data_mpath_demo %>%
  count(gender)
# So total: 25 women & 23 men

# FEEDBACK DATA - mpath
data_mpath_feedback <- data_mpath %>%
  dplyr::select(
    alias,
    Feedback_burden_multipleChoice_index,
    Future_studies_yesno
  ) %>%

  # taking out test timestamps from RBK as researcher
  dplyr::filter(alias != "kalkan") %>%
  dplyr::filter(alias != "blanch8") %>%

  #renaming variables so they align with the formr dataset
  dplyr::rename_with(~ sub("_multipleChoice_index", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_yesno", "", .x), everything()) %>%
  dplyr::rename(ID = alias) %>%

  # Removing ESM rows (NA for demographic variables)
  dplyr::filter(!is.na(Future_studies))


#### 2.2.2 ESM: Formatting  -----------------------------------------------------

data_mpath_ESM <- data_mpath %>%
  # selecting ID, ESM variables, & time/date variables
  dplyr::select(alias, contains("ESM"), timeStampStart, timeStampStop) %>%

  # Removing researcher handles from dataset
  dplyr::filter(alias != "kalkan") %>%
  dplyr::filter(alias != "blanch8") %>%

  # Converting from UNIX to Date object (to match formr) + date column:
  dplyr::mutate(
    # Note - have to specify timezone for both as.date & as.posixct for this to be accurate
    # Other option: as.Date(as.character(as.POSIXct(timeStampStart)))
    date = as.Date(
      as.POSIXct(timeStampStop, tz = "Europe/Brussels"),
      tz = "Europe/Brussels"
    ),
    timeStampStart = as.POSIXct(
      timeStampStart,
      origin = "1970-01-01",
      tz = "Europe/Brussels"
    ),
    timeStampStop = as.POSIXct(
      timeStampStop,
      origin = "1970-01-01",
      tz = "Europe/Brussels"
    )
  ) %>%

  dplyr::rename(created = timeStampStart, ended = timeStampStop, ID = alias) %>%
  dplyr::rename_with(~ sub("_sliderNegPos", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_sliderNeutralPos", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_1", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_2", "", .x), everything()) %>%
  dplyr::rename_with(~ sub("_open", "", .x), everything()) %>%

  # Removing rows with ESM responses (most are from demographic questionnaire)
  dplyr::filter(!is.na(ESM_exhaustion)) %>%

  # Adding couple code (manually coded)
  dplyr::full_join(., mpath_couplecode, by = "ID")

# Making variables of same type as formr dataset (correcting errors...)
data_mpath_ESM_clean <- data_mpath_ESM %>%
  mutate(
    ESM_timewithkids = case_when(
      ESM_timewithkids == "20min" ~ "0.33",
      ESM_timewithkids == "20min Isaac, 2h Ambre" ~ "2.33",
      ESM_timewithkids == "30min..." ~ "0.5",
      ESM_timewithkids == "30min...:(" ~ "0.5",
      ESM_timewithkids == "3:30" ~ "3.5",
      .default = ESM_timewithkids
    )
  ) %>%

  mutate(ESM_timewithkids = str_replace(ESM_timewithkids, ",", ".")) %>%
  mutate(ESM_timewithkids = str_replace(ESM_timewithkids, "heures", "")) %>%
  mutate(ESM_timewithkids = str_replace(ESM_timewithkids, "heure", "")) %>%
  mutate(ESM_timewithkids = str_replace(ESM_timewithkids, "heire", "")) %>%

  mutate(ESM_timewithkids = str_replace(ESM_timewithkids, "h30", ".5")) %>%
  mutate(ESM_timewithkids = str_replace(ESM_timewithkids, "h", "")) %>%
  mutate(ESM_timewithkids = str_replace(ESM_timewithkids, "s", "")) %>%

  # Correcting values also for hours slept variable...
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, ",", ".")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, ":30", ".5")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, ":45", ".75")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "heures", "")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "heures3", "")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "heure", "")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "heire", "")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "h", "")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "78", "7.5")) %>% # assuming meant between (or either) 7 or 8
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "630", "6.5")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "s", "")) %>%
  mutate(ESM_hours_slept = str_replace(ESM_hours_slept, "S", "")) %>%

  # Making both columns numeric now that all other formats have been corrected
  mutate(across(c(ESM_timewithkids, ESM_hours_slept), as.numeric)) %>%

  # Making couple code a factor
  mutate(couple_code = as.factor(couple_code))


### 2.3 Combining ESM data   -----------------------------------------------------

# First - joining datasets
ESM_clean_joined <- bind_rows(
  list(data_formr_ESM, data_mpath_ESM_clean),
  .id = "group"
) %>%
  # rename groups
  mutate(group = case_when(group == 1 ~ "PB", group == 2 ~ "Coparents")) %>%

  # Counting it as the day before when participant answered before 8AM
  # (Changed from 4AM to 8AM bc one participant opened the survey at midnight but submitted at 8, likely just not clicking "submit")
  dplyr::mutate(
    date = dplyr::case_when(
      is.na(ended) & lubridate::hour(created) < 8 ~ date - 1,
      is.na(ended) & lubridate::hour(created) > 8 ~ date,
      !is.na(ended) & lubridate::hour(ended) < 8 ~ date - 1,
      !is.na(ended) & lubridate::hour(ended) > 8 ~ date
    )
  ) %>%

  # Creating a 'time to complete' column (how long it took them to answer after opening the web page)
  dplyr::mutate(
    time_to_complete = difftime(
      lubridate::ymd_hms(ended),
      lubridate::ymd_hms(created),
      units = 'mins'
    )
  ) %>%

  # Creating a 'first day' column (the day each participant started)
  dplyr::group_by(ID) %>%
  dplyr::mutate(first_day = min(lubridate::date(created))) %>%
  dplyr::ungroup() %>%

  dplyr::mutate(n_obs = as.integer(date - first_day + 1)) %>% # Timepoint, counting from first day
  #dplyr::mutate(weekday = weekdays(date)) %>%
  dplyr::mutate(
    weekday = ifelse(
      wday(date, week_start = 1) %in% c(6, 7),
      "weekend",
      "weekday"
    )
  ) %>%

  # Reversing distance (formulated as 'closeness') & resources (phrased as a lack of)
  dplyr::mutate(ESM_distance_Rev = 100 - ESM_distance) %>%
  dplyr::mutate(ESM_resources_Rev = 100 - ESM_resources) %>%

  # Replacing ESM context with NA if it's meant to signal a blank/nothing to report
  mutate(
    ESM_context = case_when(
      ESM_context == "/" ~ NA,
      ESM_context == "%" ~ NA,
      ESM_context == "Non pas de commentaires" ~ NA,
      ESM_context == "Pas de commentaire" ~ NA,
      ESM_context == "pas de remarques" ~ NA,
      ESM_context == "Rien" ~ NA,
      ESM_context == "." ~ NA,
      ESM_context == "RAS" ~ NA, # = rien a signaller
      ESM_context == "RQS" ~ NA, # typo of rien a signaller
      ESM_context == "TAS" ~ NA, # typo of rien a signaller
      ESM_context == "rad" ~ NA, # typo of rien a signaller
      ESM_context == "ras" ~ NA, #
      ESM_context == "non" ~ NA,
      ESM_context == "0" ~ NA,
      ESM_context == "\n" ~ NA,
      ESM_context == "a" ~ NA,
      ESM_context == "rien" ~ NA,
      ESM_context == "ma" ~ NA,
      ESM_context == "RAD" ~ NA,
      ESM_context == "pas des commentaires" ~ NA,

      .default = ESM_context
    )
  )


#### 2.3.1 ESM: Removing duplicates  --------------------
# Check to see if there are any duplicates & how many:
n_duplicates <- ESM_clean_joined %>%
  dplyr::arrange(ID, created) %>%
  dplyr::group_by(ID, n_obs) %>%
  dplyr::mutate(num_dups = dplyr::n(), dup_id = dplyr::row_number())

n_duplicates_number <- n_duplicates %>%
  dplyr::ungroup() %>%
  subset(num_dups > 1) %>%
  dplyr::count() %>%
  as.numeric

print(paste0(
  "There were ",
  n_duplicates_number,
  " duplicate ESM entries (two entries or more for one timepoint/observation)."
))

# checking details on these duplicates
check <- n_duplicates[n_duplicates$num_dups > 1, ] %>%
  relocate(ID, created, ended, date, n_obs, num_dups)
# Six duplicates - MAB notes:
# - from formr: someone who answered at 11h and then 21h on the same day, but did
# not answer at all the previous day (must not have expired correctly).
# - 2 participants from mpath with two datapoints on the same day, each looks just a few mintues apart ??
#   But both have no context box filled in for either day (so not relevant for qual part)

# Deleting timepoints that shouldn't have been able to be filled in (e.g., second one)
ESM_clean_joined <- ESM_clean_joined %>%
  filter(as.character(created) != "2023-01-15 12:53:36") %>%
  filter(as.character(created) != "2023-04-07 22:51:19") %>%
  filter(as.character(created) != "2023-02-26 23:44:01") %>%

  # Also reversing pertinent variables
  dplyr::mutate(
    ESM_distance_rev = 100 - ESM_distance,
    .keep = "unused",
    .after = ESM_exhaustion
  ) %>% #getting rid of orig column but keeping in same place
  dplyr::mutate(
    ESM_resources_rev = 100 - ESM_resources,
    .keep = "unused",
    .after = ESM_bxtokids_neg
  )

#### 2.3.2  Formatting data to export for qualitative coding ---------------

ESM_export <- ESM_clean_joined %>%
  # Creating new ID variable

  group_by(desc(group), first_day, ID) %>% #
  mutate(ID.2 = cur_group_id()) %>%
  ungroup()


# Saving key with new IDs & old ones
ESM_ID_key <- ESM_export %>%
  select(ID, ID.2, group, couple_code, first_day, `desc(group)`) %>%
  group_by(ID) %>%
  slice(1)

# Getting ESM data ready for export
ESM_export_ordered <- ESM_export %>%

  # arranging in order want to code in
  arrange(desc(group), ifelse(group == "PB", ID.2, couple_code)) %>%

  # only keeping relevant columns
  select(
    ID.2,
    couple_code,
    n_obs,
    ESM_context,
    date,
    weekday,
    ESM_exhaustion,
    ESM_distance_rev,
    ESM_fedup,
    ESM_kids,
    ESM_bxtokids_pos,
    ESM_bxtokids_neg,
    ESM_partnersupport,
    ESM_partnerconflict,
    ESM_socialsupport,
    ESM_resources_Rev,
    ESM_timewithkids,
    ESM_hours_slept
  )


# For qualitative content coding: just keeping rows with actual answers for open box
ESM_export_forcoding <- ESM_export_ordered %>% filter(!is.na(ESM_context))


# Keeping just participants that filled in qualitative text boxes
ESM_export_ordered <- ESM_export_ordered %>%
  filter(ID.2 %in% ESM_export_forcoding$ID.2) %>%
  # Binary variable for if participant added context in open box or not
  dplyr::mutate(
    Context_added = case_when(is.na(ESM_context) ~ 0, !is.na(ESM_context) ~ 1)
  ) %>%
  # Variable summing # of times context was added
  dplyr::group_by(ID.2) %>%
  dplyr::mutate(ContextBoxesFilled = sum(!is.na(ESM_context)))


### 2.5 Combining demographic data & formatting ------------------------------------------------------------

demo_clean_joined <- bind_rows(list(data_formr_demo, data_mpath_demo)) %>%

  # Update text for job status : all options ->
  dplyr::mutate(
    occupation = case_when(
      occupation == 1 ~ "Full-time",
      occupation == 2 ~ "Part-time",
      occupation == 3 ~ "Unemployed",
      occupation == 5 ~ "Disability (unable to work)",
      occupation == 7 ~ "Parental leave",
      occupation == 8 ~ "Stay at home parent"
    ),
    income = case_when(
      income == 1 ~ "€1 - €1500",
      income == 2 ~ "€1500 - €2500",
      income == 3 ~ "€2500 - €3500",
      income == 4 ~ "€3500 - €4500",
      income == 5 ~ "plus de €4500",
      income == 6 ~ "Je préfère ne pas dire"
    )
  )


## ADD ID.2, couple_code, group, etc...
demo_clean_joined <- full_join(demo_clean_joined, ESM_ID_key, by = "ID") %>%

  #remove not-needed columns
  dplyr::select(
    -c(ID, ended, age_kid4:age_kid9, `desc(group)`, code_coparent)
  ) %>%
  dplyr::relocate(ID.2, group, couple_code) %>%

  # remove participants that did not fill in text box ever
  filter(ID.2 %in% ESM_export_forcoding$ID.2)

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#3) Exporting data -----------------------------------------------------
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# ID key
readr::write_excel_csv2(
  ESM_ID_key,
  na = "",
  here::here("data", "processed", "ESM_ID_key.csv")
)

# ESM data for qualitative coding (just rows with filled in open boxes)
readr::write_excel_csv2(
  ESM_export_forcoding,
  na = "",
  here::here("data", "processed", "ESM_context_forcoding.csv")
)

# Full ESM data for all participants who had access to open boxes
readr::write_csv2(
  ESM_export_ordered,
  here::here("data", "processed", "ESM_context.csv")
)

# Full demographic info
readr::write_csv2(
  demo_clean_joined,
  here::here("data", "processed", "Demo_all.csv")
)
