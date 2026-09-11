#' ---
#' title: VBD surveys
#' subtitle: Table formatting
#' author: jriou
#' date: 2025-06-13
#' ---

fn_100_add_header <- function(tbl, text, rownumber, n_prop=NULL) {
  updated_tbl = gtsummary::modify_table_body(
    tbl,
    ~ dplyr::add_row(
      .x,
      variable = NA,
      var_type = NA,
      label = text,
      row_type = "label",
      .after = rownumber
    )) %>% 
    gtsummary::modify_header(label="**Question**")
  if(!is.null(n_prop)) {
    indent = strrep("\u00A0", 4) 
    rownumbers = (rownumber+2):(rownumber+n_prop)
    updated_tbl = updated_tbl  %>%
      modify_table_body(
        ~ .x %>%
          mutate(
            label = if_else(row_number() %in% rownumbers, paste0(indent, label), label)
          )
      )
  }
  
  return(updated_tbl)
}



fn_100_add_caption <- function(tbl, caption, ntable) {
  gt_tbl = tbl %>%
    gtsummary::as_gt() %>%
    gt::tab_caption(paste0("Table ", ntable, ". ", caption, "."))  %>% 
    gt::cols_width(
      label ~ gt::px(600),      # first column (variable label)
      stat_0 ~ gt::px(100)         # second column (e.g., "N = ...")
    )
  
  return(gt_tbl)
}

