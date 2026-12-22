
sys_comp_data_download <- function(file, type='syso', session = session) {
  
  subtab <- switch(type, 'syso'='comp', 'syse'='phd','unsh'='demog')
  logToConsole(session, paste0("In sys_comp_data_download, where type = ", type))
  
  plot_df <- switch(
    type, 'syso' = syso_comp_plot_df(),
    'syse' = syse_phd_plot_df(),
    'unsh' = NULL)
  
  if(is.null(plot_df)) {
    if(type == 'syso'){
      plot_df <-
        syso_comp_plot(
          methodology_type = input$syso_methodology_type,
          selections = input$syso_composition_selections,
          isExport = FALSE
        )
    } else if (type == 'syse'){
      syse_phd_plot(
        methodology_type = input$syse_methodology_type,
        selections = input$syse_phd_selections,
        isExport = FALSE
      )
      plot_df <- syse_phd_plot_df()
    } else if (type == 'unsheltered'){
      
      plot_df <-  build_demog_plot(subtab='demog',
                                   prefix='unsh',
                                   methodology_type = filter_vals$methodology_type(), 
                                   selections = input$demog_selections, 
                                   people_univ = people_univ(),
                                   isExport = FALSE,
                                   session = session, 
                                   display_var = display_var(),
                                   demog_df_reactive = plot_df
      )
    }
  }
 
  sys_heatmap_xl_export(
    file, 
    type = ifelse(type=='syso', 'overview','exits'),
    methodology_type = if(type=='syso') {input$syso_methodology_type } else {input$syse_methodology_type},
    selections =if(type=='syso'){input$syso_composition_selections} else { input$syse_phd_selections},
    plot_df = plot_df,
    in_demo_mode = input$in_demo_mode
  )
}

sys_comp_ppt_download <- function(file, type = 'syso', session = session) {
  
  logToConsole(session, paste0("In sys_comp_ppt_download, where type = ", type))
  type <- ifelse(type == 'syso', 'overview', 'exits')
  
  selections <- if(type == 'overview') input$syso_composition_selections else input$syse_phd_selections
  slide_title <- ifelse(type == 'overview', "System Demographics", "System Exits Permanent Housing (PH) Demographics")
  plot_title <- paste0(
    ifelse(type == 'overview', "System Demographics: ",  "System Exits PH Demographics: "),
    selections[1],
    ifelse(length(selections) == 1, "", paste0(" by ", selections[2]))
  )
  selections_info <- if(type == 'overview') syso_comp_selections_info() else sys_phd_selections_info()
  methodology_type <- ifelse(type == 'overview', input$syso_methodology_type, input$syse_methodology_type)
  
  active_plot <- if (type == 'overview') {
    syso_comp_plot(
      methodology_type = methodology_type, 
      selections = selections, 
      isExport = TRUE
    )
  } else {
    syse_phd_plot(
      methodology_type = methodology_type, 
      selections = selections, 
      isExport = TRUE
    )
  }
  
  sys_perf_ppt_export(
    file = file,
    type = type,
    title_slide_title = slide_title,
    summary_items = sys_export_summary_initial_df(type = type, session = session, input = input) %>%
      fsubset(Chart != "Start Date" & Chart != "End Date") %>% 
      rowbind(selections_info),
    plots = setNames(
      list(active_plot),
      plot_title
    ),
    summary_font_size = 28,
    startDate = session$userData$ReportStart, 
    endDate = session$userData$ReportEnd, 
    sourceID = session$userData$Export$SourceID,
    in_demo_mode = input$in_demo_mode,
    session = session
  )
}