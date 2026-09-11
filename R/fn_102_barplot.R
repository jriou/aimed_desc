#' ---
#' title: VBD surveys
#' subtitle: Plot
#' author: jriou
#' date: 2025-08-19
#' ---

fn_102_barplot <- function(dat, var_, lev_=c("Strongly agree","Agree","Neutral position","Disagree","Strongly disagree"),...) {
  
  label_levels <- controls$varlabs %>%
    filter(varname %in% var_) %>%
    arrange(match(varname, var_)) %>%
    mutate(varlab = str_wrap(varlab, width = 50)) %>%
    pull(varlab)
  
  g = dat %>%  
    dplyr::select(all_of(var_)) %>%
    pivot_longer(1:length(var_)) %>% 
    filter(!is.na(value)) %>% 
    left_join(controls$varlabs,by=join_by("name"=="varname")) %>% 
    mutate(varlab = str_wrap(varlab, width = 50),
           varlab = factor(varlab, levels = label_levels),
           value = factor(value,levels=lev_)) %>%
    ggplot() +
    geom_bar(aes(x=varlab,fill=value),colour="black",position="fill") +
    scale_fill_viridis_d() +
    scale_x_discrete(labels=controls$varlabs,
                     limits=rev,
                     expand=expansion(0,0)) +
    scale_y_continuous(labels = scales::percent,
                       expand=expansion(0,0)) +
    coord_flip() +
    labs(x=NULL,y="Proportion",fill=NULL)
  
  return(g)
  
}

fn_102b_barplot <- function(dat, var_, lev_=c("Strongly agree","Agree","Neutral position","Disagree","Strongly disagree"),star_pos=NA,...) {
  
  label_levels <- controls$varlabs %>%
    filter(varname %in% var_) %>%
    arrange(match(varname, var_)) %>%
    mutate(varlab = str_wrap(varlab, width = 50)) %>%
    pull(varlab)
  
  # non-missing N per variable, in the same wrapped-label space as the axis
  n_labels <- dat %>%
    dplyr::select(all_of(var_)) %>%
    pivot_longer(everything()) %>%
    filter(!is.na(value)) %>%
    left_join(controls$varlabs, by = join_by("name" == "varname")) %>%
    mutate(varlab = str_wrap(varlab, width = 50),
           varlab = factor(varlab, levels = label_levels)) %>%
    dplyr::count(varlab, .drop = FALSE) %>%
    arrange(varlab)
  n_labels <- n_labels %>%
    dplyr::mutate(
      row_id = dplyr::row_number(),                       # order of label_levels
      lab = paste0(" N = ", n)
    )
  if(!is.na(star_pos)) {
    n_labels <- n_labels %>%
      dplyr::mutate(
        lab = dplyr::if_else(row_id == star_pos, paste0(lab, "*"), lab)
      )
  }
  g = dat %>%
    dplyr::select(all_of(var_)) %>%
    pivot_longer(1:length(var_)) %>%
    filter(!is.na(value)) %>%
    left_join(controls$varlabs, by = join_by("name" == "varname")) %>%
    mutate(varlab = str_wrap(varlab, width = 50),
           varlab = factor(varlab, levels = label_levels),
           value = factor(value, levels = lev_)) %>%
    ggplot() +
    geom_bar(aes(x = varlab, fill = value), colour = "black", position = "fill") +
    scale_fill_viridis_d() +
    scale_x_discrete(
      limits = rev,
      expand = expansion(0, 0),
      sec.axis = dup_axis(
        breaks = n_labels$varlab,
        labels = n_labels$lab,
        name = NULL
      )
    ) +
    scale_y_continuous(labels = scales::percent, expand = expansion(0, 0)) +
    coord_flip() +
    labs(x = NULL, y = "Proportion", fill = NULL) +
    theme(axis.ticks.y = element_blank())
  
  return(g)
}
