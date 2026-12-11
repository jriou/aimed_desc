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
analysis_date = "2026-12-10"
load(paste0("savepoints/savepoint_",analysis_date,"/aid_dat.Rdata"))
source("R/setup.R")
knitr::opts_chunk$set(echo = FALSE)

fn_pval_jmir = function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x < 0.001 ~ "<.001",
    x > 0.99 ~ ">.99",
    x < 0.01 | (x >= 0.045 & x < 0.055) ~ sub("^0", "", sprintf("%.3f", x)),
    TRUE ~ sub("^0", "", sprintf("%.2f", x))
  )
}

fn_test_cochran = function(data, variable, by, ...) {
  tab = table(data[[variable]], data[[by]])
  tab = tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  expected = outer(rowSums(tab), colSums(tab)) / sum(tab)
  if (mean(expected < 5) > 0.2) {
    res = tryCatch(
      stats::fisher.test(tab),
      error = function(e) {
        set.seed(1234)
        stats::fisher.test(tab, simulate.p.value = TRUE, B = 1e5)
      }
    )
    method = "Fisher's exact test"
  } else {
    res = stats::chisq.test(tab, correct = FALSE)
    method = "Pearson's chi-squared test without continuity correction"
  }
  data.frame(p.value = res$p.value, method = method)
}

#' 
#' # Characteristics of participants (Table 1)
#' 

tbl = aid_3 %>% 
  dplyr::select(age,gender,medical_experience,specialty,setting,position) %>% 
  tbl_summary(by=position,
              missing="always") %>% 
  gtsummary::add_overall(last = FALSE) 
tbl

# save as docx
if(FALSE) {
  tbl %>% 
    as_gt() %>% 
    gt::gtsave(filename = paste0("savepoints/savepoint_",analysis_date,"/table1.docx"))
}

#' 
#' # Current usage of AI
#' 
#' ## AI users

aid_3 %>%  
  dplyr::select(ever_used_ai,
                priv_pro_ai_use,
                position)  %>%
  gtsummary::tbl_summary(missing = "ifany",by=position) %>% 
  gtsummary::add_p(test = gtsummary::all_categorical() ~ fn_test_cochran,
                   pvalue_fun = fn_pval_jmir) %>% 
  gtsummary::add_overall(last = FALSE) %>% 
  modify_footnote(update = p.value ~ "Pearson’s Chi-squared test for the distribution across career stages")

#' 
#' ## Frequency and goals (Table 2)
#'

tbl = aid_3 %>%
  dplyr::select(ai_use_frequency,
                starts_with("goals_ai_pro_use"),
                position) %>%
  gtsummary::tbl_summary(missing = "no", by = position) %>%
  gtsummary::add_overall(last = FALSE) %>%
  # gtsummary::add_n(statistic = "{N_miss}", col_label = "**Missing**", last = TRUE) %>%
  gtsummary::add_p(test = gtsummary::all_categorical() ~ fn_test_cochran,
                   pvalue_fun = fn_pval_jmir) %>%
  fn_100_add_header("Main goals for using AI in professional context", 5, 15) %>%
  gtsummary::modify_header(
    stat_0 ~ "**Overall**",
    stat_1 ~ "**Junior resident**",
    stat_2 ~ "**Senior resident**",
    stat_3 ~ "**Senior physician**"
  )

# per-career-stage N contributing to each section
n_freq  = aid_3 %>% dplyr::filter(!is.na(ai_use_frequency)) %>% dplyr::count(position)
n_goals = aid_3 %>% dplyr::filter(dplyr::if_any(dplyr::starts_with("goals_ai_pro_use"), ~ !is.na(.x))) %>% dplyr::count(position)

get = function(d, lv) d$n[as.character(d$position) == lv]

lvl     = levels(factor(aid_3$position))
statcol = setNames(paste0("stat_", seq_along(lvl)), lvl)   # Junior -> stat_1, etc.

H = c("How often do you currently engage with AI during your professional activities?",
      "Main goals for using AI in professional context")

tbl = tbl %>%
  gtsummary::modify_table_body(function(tb) {
    for (lv in lvl) {
      col = statcol[[lv]]
      tb[[col]][tb$label == H[1]] = paste0("N = ", get(n_freq,  lv))
      tb[[col]][tb$label == H[2]] = paste0("N = ", get(n_goals, lv))
    }
    tb[["stat_0"]][tb$label == H[1]] = "N = 630"
    tb[["stat_0"]][tb$label == H[2]] = "N = 403"
    tb
  }) 
tbl

# save as docx
if(FALSE) {
  tbl %>% 
    as_gt() %>% 
    gt::gtsave(filename = paste0("savepoints/savepoint_",analysis_date,"/table2.docx"))
}

#' 
#' # Reasons for not using
#' 

aid_3 %>% 
  filter(ever_used_ai=="No") %>% 
  dplyr::select(starts_with("reason_no_ai"),
                position)  %>%
  gtsummary::tbl_summary(missing = "ifany",by=position)%>% 
  gtsummary::add_overall(last = FALSE) 

#'  
#' # Attitudes towards AI (Figure 1)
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

fn_102b_barplot(aid_3, var_order, star_pos=11)

# save as png
if(FALSE) {
  ggsave(file=file.path(controls$savepoint,"fig1.png"),width=8,height=4)
}


#' 
#' # Current training
#' 

aid_3 %>% 
  dplyr::filter(professional_use =="Yes") %>% 
  dplyr::select(starts_with("how_acquire_skills___"),position)  %>%
  gtsummary::tbl_summary(missing = "ifany",by=position) %>% 
  gtsummary::modify_header(label="**How did you acquire your knowledge/skills in AI?**") %>% 
  gtsummary::add_p(test = gtsummary::all_categorical() ~ fn_test_cochran,
                   pvalue_fun = fn_pval_jmir) %>%
  gtsummary::add_overall(last = FALSE) 


#' 
#' # Training needs
#' 

var_order1 = c("ai_pregrad_training",
               "ai_postgrad_training",
               "ai_courses")

fn_102b_barplot(aid_3, var_order1)

# save as png
if(FALSE) {
  ggsave(file=file.path(controls$savepoint,"fig2.png"),width=8,height=3)
}

tbl_list = list()
for(i in var_order1) {
  tbl_list[[i]] = aid_3 %>%  
    dplyr::select(i, position) %>% 
    mutate(across(i,
                  ~ {
                    lab = labelled::var_label(.x)
                    out = fct_relevel(.x, c("Strongly agree","Agree","Neutral position","Disagree","Strongly disagree"))
                    labelled::var_label(out) = lab
                    out
                  })) %>%
  filter(!is.na(.data[[i]])) %>% 
  gtsummary::tbl_summary(by=position,missing = "ifany") %>% 
    gtsummary::add_overall() 
  
}
tbl_list


#' 
#' # Institutional expectations
#' 

aid_3 %>%
  dplyr::filter(!is.na(ai_training_interest)) %>%
  dplyr::select(dplyr::starts_with("institutions_expectations___"), position) %>%
  gtsummary::tbl_summary(by = position, missing = "no") %>%
  gtsummary::add_overall(last = FALSE)

#' 
#' # Training needs
#' 

aid_3 %>%
  dplyr::filter(ai_training_interest %in% "Yes") %>%
  dplyr::select(dplyr::starts_with("type_of_ai_training"), position) %>%
  gtsummary::tbl_summary(by = position, missing = "no") %>%
  gtsummary::add_overall(last = FALSE)

