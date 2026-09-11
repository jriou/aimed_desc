#' ---
#' title: AIMEd
#' author: jriou
#' date: 2025-07-01
#' ---

#+ results="hide", warnings="false", echo="false"

fn_003_labels = function(dat_in){
  
  varlabs = readr::read_csv2(file=file.path(controls$data_path,"labels.csv")) %>% 
    dplyr::mutate(varname=c(controls$varnames,"professional_use"))
  varlabs_vec = setNames(varlabs$varlab, varlabs$varname)
  
  controls$varlabs <<- varlabs
  controls$varlabs_vec <<- varlabs_vec
  
  dat_out = dat_in %>% 
    labelled::set_variable_labels(.labels = varlabs_vec) %>% 
    dplyr::select(-type_ai_technologies___5) # remove duplicate question on voice and speech recognition (merged with type_ai_technologies___5 in fn_002_recode_var) 
  
  if(FALSE) {
    dat_out %>% 
      dplyr::select(age,gender) %>% 
      tbl_summary()
  }
  return(dat_out)
}
