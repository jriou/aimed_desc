#' ---
#' title: AIMEd
#' author: jriou
#' date: 2025-07-01
#' ---

#' # Block 0 - set-up --------------------------------------------------------

controls = list(
  analysis_date = "2026-09-10",
  data_path = file.path("../data"),
  run_dm = TRUE,
  run_analysis = TRUE
)
source("R/setup.R")

#' # Block 1  - data-management ----------------------------------------------

if(controls$run_dm) {
  aid_0 = fn_001_load()
  aid_1 = fn_002_recode_var(aid_0)
  aid_2 = fn_003_labels(aid_1)
  aid_3 = fn_004_newvars(aid_2)
  
  save(controls,aid_3,file=file.path(controls$savepoint,"aid_dat.Rdata"))
}

#' # Block 2 - description ---------------------------------------------------

rmarkdown::render("1_description.R", output_file = file.path(controls$savepoint,"1_description.html"), clean = FALSE)
