#' ---
#' title: AIMEd survey
#' author: jriou
#' date: "`r Sys.Date()`"
#' output:
#'   html_document:
#'     self_contained: true
#'     toc: true
#'     toc_float: true
#'     number_sections: true
#'     code_folding: hide
#'     theme: cosmo
#'     highlight: pygments
#'     fig_width: 10
#'     fig_height: 8
#'     fig_caption: true
#' ---

#+ results="hide", warnings="false", echo="false"
analysis_date = "2026-09-10"
load(paste0("savepoints/savepoint_",analysis_date,"/aid_dat.Rdata"))
source("R/setup.R")
knitr::opts_chunk$set(echo = FALSE)

#' 
#' # Characteristics of participants
#' 

tbl = aid_3 %>% 
  dplyr::select(age,gender,medical_experience,specialty,setting,position) %>% 
  tbl_summary(by=position,
              missing="always") %>% 
  gtsummary::add_overall(last = FALSE) 
tbl

if(FALSE) {
  tbl %>% 
    as_gt() %>% 
    gt::gtsave(filename = paste0("savepoints/savepoint_",analysis_date,"/table1.docx"))
  
}

#' 
#' # Current usage of AI
#'

aid_3 %>%  
  dplyr::select(ever_used_ai,
                priv_pro_ai_use,
                ai_use_frequency,
                starts_with("goals_ai_pro_use"),
                starts_with("type_ai_technologies"),
                `None of the above`,
                starts_with("reason_no_ai"),
                position)  %>%
  gtsummary::tbl_summary(missing = "ifany",by=position) %>% 
  gtsummary::add_p() %>% 
  gtsummary::add_overall(last = FALSE) %>% 
  modify_footnote(update = p.value ~ "Pearson’s Chi-squared test for the distribution across career stages") %>% 
  fn_100_add_header("What are the main goals for using AI in your professional context? Multiple responses allowed.",13,22) %>%
  fn_100_add_header("What type of AI technologies do you use? Multiple responses allowed.",22,32) %>%
  fn_100_add_header("What are the reasons for not having had contact with AI?",32,40) 

if(FALSE) {
aid_3 %>%  
  dplyr::select(ai_use_frequency,
                starts_with("goals_ai_pro_use"),
                starts_with("type_ai_technologies"),
                `None of the above`,
                position)  %>%
  gtsummary::tbl_summary(missing = "ifany",by=position) %>% 
  gtsummary::add_p() %>% 
  gtsummary::add_overall(last = FALSE) %>% 
  fn_100_add_header("Main goals for using AI in professional context",6,15) %>%
  fn_100_add_header("AI technologies used",15,32) 

tbl = aid_3 %>%
  dplyr::select(ai_use_frequency,
                starts_with("goals_ai_pro_use"),
                starts_with("type_ai_technologies"),
                `None of the above`,
                position) %>%
  gtsummary::tbl_summary(missing = "no", by = position) %>%
  gtsummary::add_overall(last = FALSE) %>%
  # gtsummary::add_n(statistic = "{N_miss}", col_label = "**Missing**", last = TRUE) %>%
  gtsummary::add_p() %>%
  fn_100_add_header("Main goals for using AI in professional context", 5, 15) %>%
  fn_100_add_header("AI technologies used", 14, 32) %>% 
  gtsummary::modify_header(
    stat_0 ~ "**Overall**",
    stat_1 ~ "**Junior resident**",
    stat_2 ~ "**Senior resident**",
    stat_3 ~ "**Senior physician**"
  )

# per-career-stage N contributing to each section
n_freq  = aid_3 %>% dplyr::filter(!is.na(ai_use_frequency)) %>% dplyr::count(position)
n_goals = aid_3 %>% dplyr::filter(dplyr::if_any(dplyr::starts_with("goals_ai_pro_use"), ~ !is.na(.x))) %>% dplyr::count(position)
n_tech  = aid_3 %>% dplyr::filter(dplyr::if_any(c(dplyr::starts_with("type_ai_technologies"), `None of the above`), ~ !is.na(.x))) %>% dplyr::count(position)

get = function(d, lv) d$n[as.character(d$position) == lv]

lvl     = levels(factor(aid_3$position))
statcol = setNames(paste0("stat_", seq_along(lvl)), lvl)   # Junior -> stat_1, etc.

H = c("How often do you currently engage with AI during your professional activities?",
      "Main goals for using AI in professional context",
      "AI technologies used")

tbl = tbl %>%
  gtsummary::modify_table_body(function(tb) {
    for (lv in lvl) {
      col = statcol[[lv]]
      tb[[col]][tb$label == H[1]] = paste0("N = ", get(n_freq,  lv))
      tb[[col]][tb$label == H[2]] = paste0("N = ", get(n_goals, lv))
      tb[[col]][tb$label == H[3]] = paste0("N = ", get(n_tech,  lv))
    }
    tb[["stat_0"]][tb$label == H[1]] = "N = 630"
    tb[["stat_0"]][tb$label == H[2]] = "N = 403"
    tb[["stat_0"]][tb$label == H[3]] = "N = 403"
    tb
  }) 

tbl
tbl %>% 
  as_gt() %>% 
  gt::gtsave(filename = paste0("savepoints/savepoint_",analysis_date,"/table2.docx"))

}

#' 
#' # Non users
#' 

aid_3 %>% 
  filter(ever_used_ai=="No") %>% 
  dplyr::select(starts_with("reason_no_ai"),
                position)  %>%
  gtsummary::tbl_summary(missing = "ifany",by=position)%>% 
  gtsummary::add_overall(last = FALSE) 

#' 
#' # Use cases
#' 

aid_3 %>% 
  dplyr::select( c("dg_accuracy",
                   "clin_practice",
                   "admin_tasks",
                   "research",
                   "translation_services",
                   "summarizing_articles",
                   "helping_teaching"))  %>%
  mutate(across(everything(),
         ~ case_when(
           .x %in% c("Highly relevant", "Somewhat relevant") ~ TRUE,
           is.na(.x) ~ NA,
           TRUE ~ FALSE
         ))) %>% 
  gtsummary::tbl_summary(missing = "ifany",
                         statistic = dplyr::everything() ~ "{n}/{N} ({p}%)")


#' 
#' # Current training
#' 

aid_3 %>% 
  dplyr::filter(professional_use =="Yes") %>% 
  dplyr::select(starts_with("how_acquire_skills___"),position)  %>%
  gtsummary::tbl_summary(missing = "always",by=position) %>% 
  gtsummary::modify_header(label="**How did you acquire your knowledge/skills in AI?**") %>% 
  gtsummary::add_p() %>% 
  gtsummary::add_overall(last = FALSE) 


#' 
#' # Training needs
#' 

var_order1 = c("ai_pregrad_training",
               "ai_postgrad_training",
               "ai_courses")

var_order2 = c("dg_accuracy",
               "clin_practice",
               "admin_tasks",
               "research",
               "translation_services",
               "summarizing_articles",
               "helping_teaching")

var_order1 = c("ai_pregrad_training",
               "ai_postgrad_training",
               "ai_courses")

fn_102b_barplot(aid_3, var_order1)
ggsave(file=file.path(controls$savepoint,"fig2.png"),width=8,height=3)


aid_3 %>%  
  dplyr::select(all_of(var_order1), 
                all_of(var_order2),
                starts_with("institutions_expectations___"),
                starts_with("type_of_ai_training"),
                position) %>% 
  mutate(across(all_of(var_order1),
                ~ {
                  lab = labelled::var_label(.x)
                  out = fct_relevel(.x, c("Strongly agree","Agree","Neutral position","Disagree","Strongly disagree"))
                  labelled::var_label(out) = lab
                  out
                })) %>%
  mutate(across(all_of(var_order2),
                ~ {
                  lab = labelled::var_label(.x)
                  out = fct_relevel(.x, c("Highly relevant","Somewhat relevant","Neutral","Not very relevant","Not at all relevant"))
                  labelled::var_label(out) = lab
                  out
                })) %>%
  gtsummary::tbl_summary(missing = "ifany",by=position) %>% 
  gtsummary::add_overall(last = FALSE)


aid_3 %>%  
  dplyr::select(starts_with("institutions_expectations___"),
                starts_with("type_of_ai_training"),
                position) %>% 
  gtsummary::tbl_summary(missing = "ifany",by=position,statistic = dplyr::everything() ~ "{n}/{N} ({p}%)") %>% 
  gtsummary::add_overall(last = FALSE) %>%
  fn_100_add_header("What do you expect from your institution in terms of AI?",0,7) %>%
  fn_100_add_header("What type of AI training would you be interested in?",7,83) 


#'  
#' # Attitudes towards AI
#' 

var_list = c("comfort_using_ai_m",
              "ai_accuracy_m",
              "ai_workload",
              "ai_complete_med_decision",
              "med_replacement_m",
              "fear_med_replacement_m",
              "ai_regulation_m",
              "ai_eco_impact_m",
              "ai_privacy_m",
              "ai_patient_relationship_m",
              "ai_admin_tasks",
              "ai_billing")

var_order =  aid_3 %>%
    select(all_of(var_list)) %>% 
    pivot_longer(everything(), names_to = "question", values_to = "response") %>%
    filter(!is.na(response)) %>%
    summarise(
      prop_agree = mean(response %in% c("Strongly agree","Agree")),
      .by = question
    ) %>%
    arrange(desc(prop_agree)) %>% 
  pull(question)

fn_102_barplot(aid_3, var_order)
fn_102b_barplot(aid_3, var_order, star_pos=11)

ggsave(file=file.path(controls$savepoint,"fig1.png"),width=8,height=4)

aid_3 %>%  
  dplyr::select(all_of(var_order), position) %>% 
  mutate(across(all_of(var_order),
                ~ {
                  lab = labelled::var_label(.x)
                  out = fct_relevel(.x, c("Strongly agree","Agree","Neutral position","Disagree","Strongly disagree"))
                  labelled::var_label(out) = lab
                  out
                })) %>%
  gtsummary::tbl_summary(by=position,missing = "ifany") %>% 
  gtsummary::add_overall() 
