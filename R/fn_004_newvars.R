#' ---
#' title: AIMEd
#' author: jriou
#' date: 2025-07-01
#' ---

#+ results="hide", warnings="false", echo="false"

fn_004_newvars = function(dat_in){
  
  dat_out = dat_in %>%   
    # Current use of AI technologies -> add none of the above
    dplyr::mutate(`None of the above` = rowSums(across(starts_with("type_ai_technologies__"), ~ .x)) == 0) 

  return(dat_out)
}
