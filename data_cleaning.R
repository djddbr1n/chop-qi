library(REDCapR)
library(dplyr)
library(tidyr)
library(tidyverse)
library(stringr)
library(jsonlite)

redcap_uri <- "https://redcap.chop.edu/api/"
token <- "84A5CA051531F388086D118F5AA68704"

library(REDCapR)

df <- redcap_read_oneshot(
  redcap_uri            = redcap_uri, 
  token                 = token,
  export_checkbox_label = TRUE,
  raw_or_label          = "label" # pull in labeled data so we get labels for checkboxes instead of binary values
)$data

# Pull in the list of instruments from REDCap
instruments <- redcap_instruments(redcap_uri, token)$data

df <- df |>
  left_join(instruments, by = c("redcap_repeat_instrument" = "instrument_label")) |>
  mutate(redcap_repeat_instrument = instrument_name) |> # replace the instrument label with the instrument name (otherwise REDCap won't allow us to important later)
  select(-instrument_name)  

# We need to select record_id, redcap_repeat_instrument, and redcap_repeat_instance so we can put the data back in the correct record/instance
disorders_concerns <- df |> 
  select(
    record_id,
    redcap_repeat_instrument, 
    redcap_repeat_instance,
    starts_with("disorders_treated")  # Adjust this prefix to match your REDCap field names
  ) |>
  unite(
    "disorders_concerns_concat_2", 
    starts_with("disorders_treated"), 
    sep = ", ", 
    na.rm = TRUE, 
    remove = TRUE 
  )

redcap_write_oneshot(disorders_concerns, redcap_uri, token)

herapy_modalities <- df |> 
  select(
    record_id,
    redcap_repeat_instrument, 
    redcap_repeat_instance,
    starts_with("therapy_modalities")
  ) |>
  unite(
    "therapy_modalities_concat", 
    starts_with("therapy_modalities"), 
    sep = ", ", 
    na.rm = TRUE, 
    remove = TRUE 
  ) 

redcap_write_oneshot(therapy_modalities, redcap_uri, token)


payment_information <- df |> 
  select(
    record_id,
    redcap_repeat_instrument, 
    redcap_repeat_instance,
    starts_with("payment_information")
  ) |>
  unite(
    "payment_info_concat", 
    starts_with("payment_information"), 
    sep = ", ", 
    na.rm = TRUE, 
    remove = TRUE 
  ) 

redcap_write_oneshot(payment_information, redcap_uri, token)

#GENDER REQ WITH OTHER
gender_requirements <- df |> 
  select(
    record_id,
    redcap_repeat_instrument, 
    redcap_repeat_instance,
    starts_with("gender_requirements"),
    other_gender_2  # Include the "other_gender_2" field
  ) |>
  mutate(
    gender_req_concat = unite(
      df, 
      "gender_req_concat", 
      starts_with("gender_requirements"), 
      sep = ", ", 
      na.rm = TRUE, 
      remove = TRUE
    )$gender_req_concat,
    
    # Modify gender_req_concat if "Other" is selected
    gender_req_concat = case_when(
      str_detect(tolower(gender_req_concat), "other") & !is.na(other_gender_2) & str_trim(other_gender_2) != "" ~
        paste0("Other (", str_trim(other_gender_2), ")"),
      TRUE ~ gender_req_concat  # If no "Other", keep the original value
    )
  ) |>
  select(record_id, redcap_repeat_instrument, redcap_repeat_instance, gender_req_concat)

redcap_write_oneshot(gender_requirements, redcap_uri, token)

state_of_service <- df |> 
  select(
    record_id,
    redcap_repeat_instrument, 
    redcap_repeat_instance,
    starts_with("state_of_service")
  ) |>
  unite(
    "states_clean", 
    starts_with("state_of_service"), 
    sep = ", ", 
    na.rm = TRUE, 
    remove = TRUE 
  ) 

redcap_write_oneshot(state_of_service, redcap_uri, token)


age_range_data <- df |> 
  select(
    record_id,
    redcap_repeat_instrument, 
    redcap_repeat_instance,
    youngest_age,
    oldest_age
  ) |>
  mutate(
    # Create the age range string
    age_range_concat = case_when(
      !is.na(youngest_age) & !is.na(oldest_age) ~
        paste0(youngest_age, "-", oldest_age),
      !is.na(youngest_age) ~
        paste0(youngest_age, "+"),
      !is.na(oldest_age) ~
        paste0("-", oldest_age),
      TRUE ~ ""
    )
  ) |>
  select(record_id, redcap_repeat_instrument, redcap_repeat_instance, age_range_concat)

redcap_write_oneshot(age_range_data, redcap_uri, token)