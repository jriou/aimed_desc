#' ---
#' title: AIMEd
#' author: jriou
#' date: 2025-07-01
#' ---

#+ results="hide", warnings="false", echo="false"

fn_002_recode_var = function(dat_in){
  
  if(FALSE) {
    dat_in %>% 
      dplyr::select(specialty) %>% 
      gtsummary::tbl_summary()
  }
  
  dat_out = dat_in %>%  
    # position
    dplyr::mutate(position = recode(position,
                                    "Junior resident (Médecin assistant / Interne/ Assistenzarzt)" = "Junior resident",
                                    "Senior physician (Médecin cadre / Kaderarzt)" = "Senior physician",
                                    "Senior resident with ISFM/SIWF title (Chef.fe de clinique / Oberarzt mit SIWF Titel)" = "Senior resident",
                                    "Senior resident without ISFM/SIWF title (Chef.fe de clinique adjoint / Oberarzt ohne SIWF Titel)" = "Senior resident")) %>% 
    dplyr::mutate(position = factor(position,
                                    levels = c(
                                      "Junior resident",
                                      "Senior resident",
                                      "Senior physician"))) %>% 
    # specialty
    mutate(specialty = case_when(
      specialty=="General Internal Medicine" ~ "General internal medicine",
      specialty=="Pediatrics" ~ "Pediatrics",
      specialty %in% c("Psychiatry",
                       "Child and Adolescent Psychiatry") ~  "Psychiatry",
      specialty %in% c("Allergology and Clinical Immunology",
                       "Angiology",
                       "Anesthesiology",
                       "Cardiology",
                       "Dermatology",
                       "Endocrinology and Diabetology",
                       "Gastroenterology",
                       "Hematology",
                       "Infectious Diseases",
                       "Intensive Care Medicine",
                       "Nephrology",
                       "Neurology",
                       "Oncology",
                       "Physical Medicine and Rehabilitation",
                       "Pulmonology",
                       "Rheumatology") ~ "Other medical specialties",
      specialty %in% c("Cardiac Surgery",
                       "Ear Nose and Throat (ENT)",
                       "General Surgery",
                       "Hand Surgery",
                       "Obstetrics and Gynecology",
                       "Ophthalmology",
                       "Orthopedic Surgery",
                       "Pediatric Surgery",
                       "Plastic Surgery",
                       "Thoracic Surgery",
                       "Urology") ~ "Surgical specialties",
      specialty %in% c("Genetics",
                       "Legal Medicine",
                       "Nuclear Medicine",
                       "Occupational Medicine",
                       "Pathology",
                       "Public Health",
                       "Radio-oncology",
                       "Radiology",
                       "Toxicology") ~ "Other specialties",
      TRUE ~ NA_character_)) %>% 
    mutate(specialty = factor(specialty,
                              levels = c("General internal medicine",
                                         "Pediatrics",
                                         "Psychiatry",
                                         "Other medical specialties",
                                         "Surgical specialties",
                                         "Other specialties"))) %>% 
    # years of experience
    mutate(medical_experience = factor(medical_experience,
                                       levels = c("0-5", "6-10", "11-15", "16-20", "20+"))) %>% 
    # setting
    mutate(setting = factor(setting,
                            levels = c("Inpatient", "Outpatient","Both", "Other"))) %>% 
    # checked -> true/false
    mutate(across(starts_with("type_ai_technologies__"), ~ .x=="Checked")) %>% # no longer used in analyses (REDcap error)
    mutate(across(starts_with("how_acquire_skills___"), ~ .x=="Checked")) %>% 
    mutate(across(starts_with("goals_ai_pro_use"), ~ .x=="Checked")) %>% 
    mutate(across(starts_with("reason_no_ai"), ~ .x=="Checked")) %>% 
    mutate(across(starts_with("institutions_expectations"), ~ .x=="Checked")) %>%
    mutate(across(starts_with("type_of_ai_training"), ~ .x=="Checked")) %>% 
    # Limit to pro use
    mutate(ai_use_frequency = case_when(ever_used_ai=="No" ~ "Never",
                                        priv_pro_ai_use == "Private" ~ "Never",
                                        !is.na(ai_use_frequency) ~ ai_use_frequency,
                                        TRUE ~ NA_character_),
           ai_use_frequency=factor(ai_use_frequency,
                                   levels=c("More than five times per day",
                                            "One to five times per day", 
                                            "At least once a week",
                                            "At least once a month",
                                            "Never"),
                                   labels=c("At least once a day",
                                            "At least once a day",
                                            "At least once a week",
                                            "At least once a month",
                                            "Never"))
    ) %>% 
    mutate(professional_use = if_else(ai_use_frequency %in% c("At least once a day",
                                                              "At least once a week",
                                                              "At least once a month"), "Yes", "No", NA)) %>% 
    mutate(across(
        starts_with("goals_ai_pro_use"),
        ~ if_else(professional_use=="Yes", .x, NA, NA))
    ) %>% 
    mutate(across(
      starts_with("type_ai_technologies"),
      ~ if_else(professional_use=="Yes", .x, NA, NA))
    ) %>% 
    # Fix inconsistencies / mistakes
    mutate(age = if_else(position=="Junior resident" & age =="65+", NA_character_, age)) %>% 
    # Merge two questions on voice and speech recognition
    mutate(type_ai_technologies___2 = if_else(type_ai_technologies___2 == TRUE | type_ai_technologies___5 == TRUE, TRUE, FALSE))
  
  
  if(FALSE) {
    dat_out %>% 
      dplyr::select(comfort_using_ai_m   ) %>% 
      gtsummary::tbl_summary()
    dat_out %>% 
      filter(position=="Junior resident" & age =="65+")
    
    dat_out %>% 
      filter(position=="Junior resident" & medical_experience=="20+") %>% 
      select(id, redcap_event_name, gender, age, medical_experience, position, specialty, setting)
    
    table(dat_out$type_ai_technologies___2)
    table(dat_out$type_ai_technologies___5)
  }
  return(dat_out)
}
