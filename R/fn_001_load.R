#' ---
#' title: AIMEd
#' author: jriou
#' date: 2025-07-01
#' output:
#'  html_document:
#'    toc: true
#'    toc_float: true
#'    number_sections: true
#'    code_folding: hide
#'    theme: cosmo
#'    highlight: pygments
#'    fig_width: 6
#'    fig_height: 3.5
#'    fig_caption: true
#' bibliography: ../misc/PFAS.bib  
#' params: controls
#' ---

#+ results="hide", warnings="false", echo="false"

fn_001_load = function(){
  
  # database without labels
  dat1 = readr::read_csv2(file.path(controls$data_path,"AIMEdArtificialIntel_DATA_2025-08-27_0857.csv")) %>% 
    dplyr::select(-redcap_survey_identifier)
  controls$varnames <<- names(dat1)
  
  # database with labels
  dat2 = readr::read_csv2(file.path(controls$data_path,"AIMEdArtificialIntel_DATA_LABELS_2025-07-01_1056.csv"))
  names(dat2) = controls$varnames
  
  # manage labels
  if(FALSE) {
    names(dat2) %>% 
      as.data.frame() %>%  
      readr::write_csv2(file=file.path(controls$data_path,"labels.csv"))
  }
  
  # search TEST
  if(FALSE) {
    search_text = "TEST"
    dat1 %>%
      filter(if_any(everything(), ~ str_detect(., regex(search_text, ignore_case = TRUE))))
    dat1 %>%
      summarise(across(everything(), ~ any(str_detect(., regex(search_text, ignore_case = TRUE))))) %>%
      pivot_longer(everything(), names_to = "column", values_to = "has_match") %>%
      filter(has_match) %>%
      pull(column)
    
    dat1 %>% filter(id %in% excl)
    
    dat1 %>% filter(demographics_timestamp %in% excl)
  }

  # filter out tests
  excl = c(3, 431, 432, 433, 434, 448, 454)
  dat3 = dat2 %>% 
    tibble::rownames_to_column() %>% 
    filter(!(rowname %in% excl)) %>% 
    dplyr::select(-rowname)
  
  dat_out = dat3
  return(dat_out)
}
