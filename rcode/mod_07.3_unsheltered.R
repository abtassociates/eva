mod_unsheltered_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    title = "Unsheltered Homelessness",
    value = "tabUnsheltered",
    icon = icon('flag'),
    ## Tab Header -----
    card(
      htmlOutput("headerUnsheltered")
    ),
    ## Tab Instructions ------
    accordion(
      id = 'accordion_unsheltered',
      open = FALSE,
      accordion_panel(
        title = 'Instructions',
        tabUnsheltered_instructions
      )
    ),
    br(),
    
    ## Filter Panel submodule ---------------
    mod_filter_panel_ui(id=ns('filt'),
                        flabels = set_filter_labels('project_type'= "Unsheltered Project Type"),
                        fchoices = set_filter_choices("project_type" = unsh_project_types)
                        ),
    
    ## Unsheltered Subtabs -------------
    navset_card_underline(
      id = ns('unsh_tabbox'),
      
      ### Distribution ----
      nav_panel(
          title = headerTab("Unsheltered Distribution"),
          navset_underline(
            id = ns("dist_subtabs"),
            selected = headerSubTab("Chart"),
            nav_panel(
              title = headerSubTab("Chart"),
              uiOutput(outputId = ns("dist_filter_selections")) %>%
                withSpinner(),
              plotOutput(outputId = ns('dist_chart')) %>% withSpinner()
            ),
            nav_panel(
              title = headerSubTab("Information"),
              br(),
              tab_unsh_dist_subtabs_information
            )
          )
      ),
      
      ### PIT -----
      nav_panel(
        title = headerTab("Unsheltered PIT"),
        navset_underline(
          id = ns("pit_subtabs"),
          selected = headerSubTab("Chart"),
          nav_panel(
            title = headerSubTab("Chart"),
            uiOutput(outputId = ns("pit_filter_selections")) %>%
              withSpinner(),
            div(id=ns('pit_vertical_div'),
                verticalLayout(
                  plotOutput(outputId = ns("pit_chart")) %>% withSpinner(),
                  br(),
                  DTOutput(outputId = ns("pit_table")) %>% withSpinner()
                )
            )
          ),
          nav_panel(
            title = headerSubTab("Information"),
            br(),
            tab_unsh_pit_subtabs_information
          )
        )
      ),
      
      ### Status -----
      nav_panel(
        title = headerTab("Unsheltered System Status"),
        navset_underline(
          id = ns("status_subtabs"),
          selected = headerSubTab("Chart"),
          nav_panel(
            title = headerSubTab("Chart"),
            uiOutput(outputId = ns("status_filter_selections")) %>%
              withSpinner(),
            br(),
            plotOutput(outputId = ns("status_chart")) %>% withSpinner()
            ),
          nav_panel(
            title = headerSubTab("Information"),
            br(),
            tab_unsh_status_subtabs_information
          )
        )
      ),
      
      ## Demographics subtab - using mod_system_demog -----
      mod_system_demog_ui(id = ns('demog'), title_prefix = 'Unsheltered', instructions = tab_unsh_demog_subtabs_information),
      
      # FLOATING CONSOLIDATED DOWNLOADS (TOP RIGHT)
      div(
        class = "export-container-floating",
        custom_sys_export_dropdown("unsh")
      )
    )
  )
}

mod_unsheltered_server <- function(id, global_vars) {
  moduleServer(
    id,
    function(input, output, session) {
      
      ns <- session$ns
      
      unsh_colors <- c(
        "Sheltered" = get_brand_color('dark_grey'),
        "Unsheltered" = get_brand_color('dark_orange'),
        'Both' = get_brand_color('very_light_orange')
      )
      #register_sys_export_server(id_prefix = "unsh", input, output, session)
      
      toggle_sys_components(prefix = 'unsh', FALSE, init=TRUE) # initially hide them
      
      ## Run and retrieve output from filter panel submodule -----
      unsh_filtered_data <- mod_filter_panel_server(id='filt', global_vars)
      
      # Client-level flags, filtered 
      unsh_client_categories_filtered <- unsh_filtered_data$client
      unsh_enrollments_filtered <- unsh_filtered_data$enrl
      filter_vals <- unsh_filtered_data$filter_vals

      ## Reactives -----
      unsh_pit_dates <- reactive({
        get_pits(session) %>% sort()
      })
      
      unsh_pit_prelim_df <- reactive({
        unsh_client_enrl_filt() %>% #enrl_sub %>% 
          fsubset(!is.na(homeless_type_full_period)) %>% 
          fmutate(active_at_pit1 = unsh_pit_dates()[1] %between% list(active_start, active_end),
                  active_at_pit2 = unsh_pit_dates()[2] %between% list(active_start, active_end),
                  active_at_pit3 = unsh_pit_dates()[3] %between% list(active_start, active_end),
                  active_at_pit4 = unsh_pit_dates()[4] %between% list(active_start, active_end)) %>% 
          fmutate( housed_pit1 = active_at_pit1 & permanent_housing & (MoveInDateAdjust < unsh_pit_dates()[1] & ExitAdjust >= unsh_pit_dates()[1]),        
                   housed_pit2 = active_at_pit2 & permanent_housing  & (MoveInDateAdjust < unsh_pit_dates()[2] & ExitAdjust >= unsh_pit_dates()[2]),
                   housed_pit3 = active_at_pit3 & permanent_housing & (MoveInDateAdjust < unsh_pit_dates()[3] & ExitAdjust >= unsh_pit_dates()[3]),
                   housed_pit4 = active_at_pit4 & permanent_housing & (MoveInDateAdjust < unsh_pit_dates()[4] & ExitAdjust >= unsh_pit_dates()[4])
          ) %>% 
          fgroup_by(PersonalID) %>%
          fsummarize( 
            homeless_at_pit1 = calc_homeless_type(unsheltered, sheltered, permanent_housing, housed = housed_pit1, cond=active_at_pit1),
            homeless_at_pit2 = calc_homeless_type(unsheltered, sheltered, permanent_housing, housed = housed_pit2, cond=active_at_pit2),
            homeless_at_pit3 = calc_homeless_type(unsheltered, sheltered, permanent_housing, housed = housed_pit3, cond=active_at_pit3),
            homeless_at_pit4 = calc_homeless_type(unsheltered, sheltered, permanent_housing, housed = housed_pit4, cond=active_at_pit4)
          ) 
      })
      
      unsh_pit_df <- reactive({
        
        unsh_pit_prelim_df() %>% 
          fselect(PersonalID, #homeless_type_full_period, 
                  homeless_at_pit1:homeless_at_pit4) %>% 
          pivot(ids=1,how='longer', values=2:5, names=list('period','homeless_type'))
        
      })
      
      unsh_pit_project_type_df <- reactive({
        
        joined <- unsh_pit_prelim_df() %>% 
          join(unsh_client_enrl_filt() %>% fsubset(!is.na(ProjectType)) %>% fselect(PersonalID, ProjectType), how='right') %>% 
          fmutate(ProjectType = project_type(ProjectType)) 
        
        joined %>% 
          pivot(ids=c('PersonalID','ProjectType'),how='longer', values=2:5, 
                names=list('period','homeless_type')) %>% 
          fcount(homeless_type, ProjectType, period) %>% 
          pivot(how='wider', names='period', values='N') %>%
          replace_na(0) %>% 
          roworder(homeless_type, ProjectType) %>% 
          setNames(c("Homeless Type","Project Type",format(unname(unsh_pit_dates()), '%m/%d/%Y') ))
      })
      
      unsh_level_of_detail_text <- reactive({
        
        case_when(
          filter_vals$level_of_detail() == "All" ~ "People",
          filter_vals$level_of_detail() == "HoHsOnly" ~ "Heads of Household",
          TRUE ~
            getNameByValue(sys_level_of_detail, filter_vals$level_of_detail())
        )
      })
      
      unsh_full_unit_of_analysis_display <- reactive({
        paste0(
          "Total ", 
          unsh_level_of_detail_text(),
          if_else(
            filter_vals$hh_type() == "All",
            "",
            paste0(" in ",
                   str_remove(getNameByValue(sys_hh_types, filter_vals$hh_type()), "- "),
                   " Households")
          )
        )
      })
      
      unsh_client_enrl_filt <- reactive({
        get_unsheltered_universe(enrl = unsh_enrollments_filtered(), 
                                 client = unsh_client_categories_filtered(), session) 
      })
      
      unsh_detail_box <- reactive({
        sys_detailBox(
          detail_type = 'unsh',
          methodology_type = filter_vals$methodology_type(),
          cur_project_types = filter_vals$project_type(),
          startDate = session$userData$ReportStart,
          endDate = session$userData$ReportEnd,
          age = filter_vals$age(),
          spec_pops = filter_vals$spec_pops(),
          race_eth = filter_vals$race_ethnicity()
        )
      })
      
      unsh_people_universe_demog <- reactive({
        get_unsheltered_universe(enrl = unsh_enrollments_filtered(), 
                                 client = session$userData$client_categories, session) %>% 
          distinct(PersonalID, .keep_all = TRUE) %>% 
          ## universe for this chart is clients with Unsheltered or Both enrollments
          fsubset(!is.na(homeless_type_full_period) & !(homeless_type_full_period %in% c('Sheltered','PH Only','Housed')))
      })
      
      unsh_pit_counts <- reactive({
        req(session$userData$valid_file() == 1 )
        
        # If the client is active in both a sheltered and unsheltered 
        # enrollment on a given PIT date, precedence is given to the active 
        # sheltered enrollment (i.e., the client is counted as "Sheltered")
        
        # If a client is active in a sheltered enrollment and inactive in an 
        # unsheltered enrollment on a given PIT date, the client should be 
        # counted under "Sheltered"
        
        # If a client is active in an unsheltered enrollment and inactive in an 
        # ES – NbN enrollment on a given PIT date, the client should be 
        # counted under "Unsheltered"
        
        ## need to account for homelessnesstype changing at each pit date before counting
        counts_df <- unsh_pit_df() %>% 
          fsubset(!is.na(homeless_type) & !(homeless_type %in% c('PH Only', 'Other', 'Housed'))) %>% 
          fmutate(homeless_type = ifelse(homeless_type == 'Both', 'Sheltered',homeless_type)) %>% 
          fgroup_by(period, homeless_type) %>%  
          fsummarize(n = GRPN()) %>% 
          fungroup() %>% 
          complete(period = paste0('homeless_at_pit',1:4), 
                   homeless_type = c('Unsheltered','Sheltered'), 
                   fill = list(n=0))
        counts_df  
      })
      
      ## Distribution subtab outputs -----
      output$dist_filter_selections <-renderUI({ 
        
        req(session$userData$valid_file() == 1 )
        unsh_detail_box()
        
      })
      
      unsh_dist_data <- reactive({
        
        dist_enrl <- unsh_client_enrl_filt() %>% 
          fsubset(!is.na(homeless_type_full_period) & homeless_type_full_period != 'PH Only') %>% 
          fselect('PersonalID', 'homeless_type_full_period') %>% 
          funique()
        
       dist_enrl %>% 
          fsubset(homeless_type_full_period != 'Housed') %>% 
          fcount(homeless_type_full_period, name='Count') %>% 
          fmutate(Percent = Count/fsum(Count),
                  label = str_c(homeless_type_full_period, ': ', scales::label_comma()(Count),
                                ' (', scales::label_percent(accuracy = 0.1)(Percent),')'
                  ))
      })
      
      gg_dist_chart <- reactive({
        
        build_dist_chart(unsh_dist_data(), filter_vals = filter_vals, level_of_detail = unsh_level_of_detail_text(),
                         chart_colors = unsh_colors)
      })
      
      output$dist_chart <- renderPlot({
        req(session$userData$valid_file() == 1 )
        
        validate_chart(unsh_dist_chart_validation())
        
         gg_dist_chart()
      })
      
      ## Unsheltered System Status subtab outputs -----
      output$status_filter_selections <-renderUI({ 
        
        req(session$userData$valid_file() == 1 )
        
        unsh_detail_box()
        
      })
      
      unsh_summary_items <- reactive({
        req(session$userData$valid_file() == 1 )
        
        sys_export_summary_initial_df(type = 'unsh', session = session, input = input,
                                      filter_vals = filter_vals, global_vars = global_vars) %>% 
          rowbind(
            sys_export_filter_selections(type = 'unsheltered',filter_vals = filter_vals, session  =session),
            data.table(Chart="Total Unsheltered People",
                       Value = scales::label_comma()(fnrow(unsh_client_enrl_filt() %>% fsubset(homeless_type_full_period %in% c('Unsheltered','Both')))))
          )
       
      })
      
      unsh_status_chart_validation <- reactive({
        eval_chart_validity(counts = fnrow(status_input_data()), min_count = 10, session = session)
      })
      
      unsh_pit_chart_validation <- reactive({
        eval_chart_validity(counts = fnrow(unsh_pit_df()), min_count = 10, session = session)
      })
       
      unsh_dist_chart_validation <- reactive({
        eval_chart_validity(counts = fsum(unsh_dist_data()$Count), min_count = 10, session = session)
      })
      
      # Get period-specific universe_ppl_flag datasets ---------------------------
      unsh_period_specific_data <- reactive({
        req(!is.null(global_vars$imported_name) | isTRUE(global_vars$in_demo_mode))
        logToConsole(session, "in unsh_period_specific_data")
        
        empty_return <- list(Full = data.table(), Months = data.table())
        
        # Get filtered records based on user selection
        filtered_enrollments <- unsh_enrollments_filtered()
        filtered_clients <- unsh_client_categories_filtered() 
        
        # If either are empty, return empty
        if(nrow(filtered_clients) == 0 || nrow(filtered_enrollments) == 0) return(empty_return)
        
        # Apply all filters
        all_filtered <- filtered_enrollments %>% 
          join( 
            if(!IN_DEV_MODE) fselect(filtered_clients, PersonalID) else filtered_clients,
            on = "PersonalID",
            how = "inner"
          )
      
        period_data <- all_filtered %>% 
          expand_by_periods(chart_type = 'unsh_status', session = session) %>% # expand/repeat enrollments across periods
          get_active_info(all_filtered, lh_info_df = session$userData$lh_info,
                          reportStart = session$userData$ReportStart,
                          reportEnd = session$userData$ReportEnd) %>%
          get_inflows_and_outflows(chart_type='unsh_status', session=session)
        
        exportTestValues(unsh_period_data = period_data)
        
        # Split into months and full-period datasets
        return(list(
          Full = period_data
        ))
      })
      
      ## df passed to status chart and data download
      status_input_data <- reactive({
        hl_type <- unsh_client_enrl_filt() %>% #client_df %>% 
          fsubset(!is.na(homeless_type_full_period) & homeless_type_full_period %in% c('Sheltered','Unsheltered','Both')) %>% 
          fselect('PersonalID', 'homeless_type_full_period') %>% 
          funique()
        
        plot_data <- join(hl_type, unsh_period_specific_data()$Full %>% 
                            fselect(PersonalID, InflowTypeSummary, InflowTypeDetail, OutflowTypeSummary, OutflowTypeDetail))#get_sankey_data()
        
        plot_data
      })
      
      ## df formatted for status data download
      status_export_data <- reactive({
        
        export_df <- status_input_data() %>% 
          fselect(-PersonalID) %>% 
          fmutate(Inflow_combined = paste0(InflowTypeSummary,': ', InflowTypeDetail), 
                  OutflowTypeDetail = as.character(OutflowTypeDetail)) %>%  
          fselect("Active at Start or Inflow" = Inflow_combined, 
                  "Unsheltered Status" = homeless_type_full_period, 
                  "Status at Period End" = OutflowTypeDetail) %>% 
          fcount(name = 'Total') %>% 
          roworder("Status at Period End", "Active at Start or Inflow") 
        
        export_df
      })
      
      gg_status_chart <- reactive({
       
        render_unsh_sankey_data(plot_data = status_input_data(), 
                                display_var = unsh_full_unit_of_analysis_display())
      })
      
      output$status_chart <- renderPlot({
        logToConsole(session, "in unsh_status_ui_chart")
        req(session$userData$valid_file() == 1 )
        
        validate_chart(unsh_status_chart_validation())
        
        gg_status_chart()
        
      },
      alt = "A Sankey diagram of the end-of-year housing status of clients that had unsheltered enrollments in the homeless system at the start of the report period.",
      width = ifelse(isTRUE(getOption("shiny.testmode")), 1113, "auto"))
  
      
      ## PIT subtab outputs -----
      output$pit_table <- renderDT({
        req(session$userData$valid_file() == 1)
        
        pit_dt_df <- unsh_pit_counts() %>% 
          pivot_wider(id_cols='homeless_type',names_from='period', values_from='n') %>% 
          setNames(c(' ',format(unname(unsh_pit_dates()), '%m/%d/%Y') ))
       
        datatable(pit_dt_df, 
                  options = list(dom='t', ordering = FALSE), style='default',
                  filter = 'none', selection='none', rownames = FALSE)
        
      })
      
      gg_pit_chart <- reactive({
        chart_title <- paste0("Unsheltered PIT Counts for ", 
                              unsh_level_of_detail_text(), " in ",
                              str_remove(getNameByValue(sys_hh_types, filter_vals$hh_type()), "- "),
                              if_else(getNameByValue(sys_hh_types, filter_vals$hh_type()) == "All Household Types", "", " Households")
        )
        
        ggplot(unsh_pit_counts(), aes(x=period, fill=factor(homeless_type), y=n)) +
          geom_bar(stat='identity', position='dodge') +
          scale_fill_manual(values=unsh_colors) +
          scale_y_continuous(limits=c(0, NA), expand = expansion(mult=c(0,0.1),add=0)) +
          labs(y = '', 
               title = chart_title) +
          theme_minimal() +
          theme(legend.position = 'none',
                plot.title = element_text(size = sys_chart_title_font, hjust = 0.5),
                axis.text.x = element_blank(), 
                axis.ticks.x = element_blank(),
                axis.title.x = element_blank(),
                axis.text.y = element_text(size = sys_axis_text_font)
                )
      })
      
      output$pit_chart <- renderPlot({
        req(session$userData$valid_file() == 1)
        
        validate_chart(unsh_pit_chart_validation())
        
        gg_pit_chart()
      })
      
      output$pit_filter_selections <-renderUI({ 
        
        req(session$userData$valid_file() == 1 )
        
        unsh_detail_box()
      })
      
     ## Demographics subtab outputs - using submodule -----
     unsh_demog_out <- mod_system_demog_server(id = 'demog', type = 'unsheltered',
                                               people_univ = unsh_people_universe_demog,
                                               display_var = unsh_full_unit_of_analysis_display,
                                               filter_vals, global_vars)
    
  
     # Toggle Age, Vet Status, and Race filters based on System OVerview subtab (i.e. hide for System Demographics/Composition)
     observeEvent(input$unsh_tabbox, {
        req(session$userData$valid_file() == 1)
        logMetadata(session, paste0("Clicked on ", input$unsh_tabbox,
                                    if_else(isTruthy(global_vars$in_demo_mode), " - DEMO MODE", "")))
       
        shinyjs::runjs(str_glue("
    $('#{id}-filt-spec_pops, #{id}-filt-age, #{id}-filt-race_ethnicity')
      .closest('.bslib-grid-item')
      .toggle({ifelse(input$unsh_tabbox != '<h4>Unsheltered Demographics</h4>', 'true','false')});
  "))
      }, ignoreNULL = TRUE, ignoreInit = TRUE)
 
     return(
       list(
         chart_validations = list(
             dist = reactive(unsh_dist_chart_validation()),
             pit = reactive(unsh_pit_chart_validation()),
             status = reactive(unsh_status_chart_validation()),
             demog = reactive(unsh_demog_out$demog_validation())
         ),
         summary_items = reactive(unsh_summary_items()),
         dist_tabs = reactive(unsh_dist_data() %>% fselect(-label) %>% fmutate(Percent = scales::label_percent(accuracy = 0.1)(Percent))),#reactive(unsh_dist_data()),
         dist_chart = gg_dist_chart,
         pit_tabs = reactive(unsh_pit_project_type_df()),
         pit_chart = gg_pit_chart,
         status_tabs = reactive(status_export_data()),
         status_chart = gg_status_chart,
         demog_tabs = reactive(unsh_demog_out$demog_tabs()),
         demog_chart = unsh_demog_out$demog_chart,
         in_demo_mode = reactive(global_vars$in_demo_mode),
         period_data = reactive(unsh_period_specific_data())
       )
     )
    }
  )
}

calc_homeless_type <- function(unsheltered, sheltered, permanent_housing, housed, cond=NULL){
  if(!is.null(cond)){
    fcase(
      fsum(housed) > 0, 'Housed',
      (fsum(cond & unsheltered) > 0) & (fsum(cond & sheltered) > 0), 'Both',
      fsum(cond & unsheltered) > 0, 'Unsheltered',
      fsum(cond & sheltered) > 0, 'Sheltered',
      (fsum(cond & permanent_housing) > 0) & (fsum(cond & unsheltered) == 0) & (fsum(cond & sheltered) == 0), 'PH Only',
      default='Other'
    )
  } else {
    fcase(
      fsum(housed) > 0, 'Housed',
      (fsum(unsheltered) > 0) & (fsum(sheltered) > 0), 'Both',
      fsum(unsheltered) > 0, 'Unsheltered',
      fsum(sheltered) > 0, 'Sheltered',
      (fsum(permanent_housing) > 0) & (fsum(unsheltered) == 0) & (fsum(sheltered) == 0), 'PH Only',
      default='Other'
    )
  }
  
}

get_unsheltered_universe <- function(enrl, client, session){
  
  active_enrl <- get_active_spans(enrl,enrl, 
                                  session$userData$lh_info, session$userData$ReportStart, session$userData$ReportEnd)
  
  enrl_joined <- join(enrl, active_enrl, how='left', multiple=TRUE) %>% 
    fsubset(active_in_full_period)
  
  enrl_filt <- enrl_joined %>% 
    fsubset(
      ProjectType != hp_project_type &
        EntryDate <= session$userData$ReportEnd & ExitAdjust >= session$userData$ReportStart
    ) %>% 
    fmutate( 
      housed_full_period = permanent_housing & !is.na(MoveInDateAdjust) & (MoveInDateAdjust < session$userData$ReportStart) & (ExitAdjust > session$userData$ReportEnd)
    ) %>% 
    fgroup_by(PersonalID) %>%
    fsummarize(
      homeless_type_full_period = calc_homeless_type(unsheltered, sheltered, permanent_housing, housed = housed_full_period)
    ) %>% 
    fungroup()
    
    
  join(enrl_joined, enrl_filt) %>% 
  join(client,., on = 'PersonalID', how='left', multiple = TRUE)
  
}

build_dist_chart <- function(tree_unsh_data, filter_vals, level_of_detail, chart_colors = unsh_colors){
  
  nr <- fsum(tree_unsh_data$Count)
  validate(need(nr > 0, "No data to show."))
  validate(need(nr > 10, "The chart cannot be displayed because there are fewer than 11 clients."))
  
  border_color <- 'black'
  
  ## client level counts and %ages of HomelessnessType
  
  
  nr2 <- tree_unsh_data %>% 
    fsubset(homeless_type_full_period %in% c('Unsheltered', 'Both')) %>% 
    fsummarize(Count = sum(Count, na.rm=T)) %>% pull(Count)
  
  chart_title <- paste0("Total ",
                        level_of_detail, " in ",
                        str_remove(getNameByValue(sys_hh_types, filter_vals$hh_type()), "- "),
                        if_else(getNameByValue(sys_hh_types, filter_vals$hh_type()) == "All Household Types", "", " Households"), 
                        " who Experienced Unsheltered Homelessness: ", scales::label_comma()(nr2),"\n")
  #if(show_legend == FALSE){
  
  ggplot(tree_unsh_data, aes(area = Count, fill = homeless_type_full_period,
                             label = label, subgroup = border_color) )+
    labs(title = chart_title) +
    geom_treemap(layout='squarified', start='bottomright',color = "black", size = 2, show.legend = FALSE) +
    geom_treemap_text(layout='squarified', start='bottomright',color = "black",  place = "bottomleft", grow = FALSE, reflow = TRUE) +
    #geom_treemap_subgroup_border(layout='squarified',start='bottomright',color = "black", size = 4, show.legend = FALSE) +
    scale_color_identity() +
    scale_fill_manual(values = chart_colors) +
    theme_minimal() +
    coord_fixed(ratio =0.8) +
    theme(
      plot.title = element_text(size = sys_chart_title_font, hjust = 0.5)
    )
  
  # } else if (show_legend == TRUE){
  # }
  
}

unsh_ppt_download <- function(file, session = session, mod_outputs, suffix) {
  logToConsole(session, "In unsh_ppt_download")

  slide_title <- switch(suffix,
                        "dist" = "Unsheltered Distribution",
                        "pit" = "Unsheltered PIT",
                        "status" = "Unsheltered System Status",
                        "demog" = "Unsheltered Demographics")
  
  plot_to_use <- switch(
    suffix,
    "dist" = mod_outputs$dist_chart(),
    "pit" = mod_outputs$pit_chart(),
    "status" = mod_outputs$status_chart(),
    "demog" = mod_outputs$demog_chart()
  )
  
  sys_perf_ppt_export(
    file = file, 
    type = 'unsheltered',
    title_slide_title = slide_title,
    summary_items = mod_outputs$summary_items(),
    plots = setNames(list(plot_to_use), slide_title),
    summary_font_size = 19,
    startDate = session$userData$ReportStart, 
    endDate = session$userData$ReportEnd, 
    sourceID = session$userData$Export$SourceID,
    in_demo_mode = mod_outputs$in_demo_mode(),
    session = session
  )
}

unsh_data_download <- function(file, session = session, mod_outputs, suffix) {
  # create a list of the 3 excel tabs and export
  tabs_to_use <- switch(
    suffix,
    "dist" = mod_outputs$dist_tabs(),
    "pit" = mod_outputs$pit_tabs(),
    "status" = mod_outputs$status_tabs(),
    "demog" = mod_outputs$demog_tabs()
  )
  
  tab_names <- switch(suffix,
  "dist" = list(
    "UnshelteredDistributionMetadata" = mod_outputs$summary_items(),
     "UnshelteredDistributionData" = tabs_to_use
  ),
  "pit" = list( "UnshelteredPITCountMetadata" = mod_outputs$summary_items(),
                "UnshelteredPITCountData" = tabs_to_use),
  "status" = list(
    "UnshelteredStatusMetadata" = mod_outputs$summary_items(),
    "UnshelteredStatusData" = tabs_to_use
  ),
  "demog" = tabs_to_use
  )
 
  write_xlsx(
    tab_names,
    path = file,
    format_headers = FALSE,
    col_names = TRUE
  )
  
 # exportTestValues(syso_status_report = get_sankey_data())
  
  # logMetadata(session, paste0("Downloaded System Overview Tabular Data: ", input$unsh_tabbox,
  #                             if_else(isTruthy(input$in_demo_mode), " - DEMO MODE", "")))
 
}

render_unsh_sankey_data <- function(plot_data, display_var = unsh_full_unit_of_analysis_display()){
  
  plot_data2 <- plot_data %>%
    fmutate(homeless_type_full_period = factor(homeless_type_full_period)) %>% 
    fcount(Begin = InflowTypeSummary, Middle = homeless_type_full_period, End = OutflowTypeDetail, name = "freq") %>% 
    fmutate(
      Begin = fct_drop(Begin, inflow_summary_chart_levels),
      Middle = factor(Middle, levels=c('Sheltered','Unsheltered','Both')),
      End = fct_recode(End, 'Enrolled, Homeless' = 'Homeless', 'Enrolled, Housed' = 'Housed'),
      End = fct_relevel(End, rev(c('Enrolled, Housed','Exited, Permanent','Inactive', 'Enrolled, Homeless','Exited, Non-Permanent')))
    )
  
  plot_data3 <- join(plot_data2,
                     plot_data2 %>%  
                       fgroup_by(Begin) %>%
                       fsummarise(cumfreq = fsum(freq)) %>%
                       fungroup() %>%
                       roworder(-Begin) %>%
                       fmutate(
                         ystart = flag(cumfreq, fill = 0),
                         yend = ystart + cumfreq
                       )
                     , on='Begin',how='left')
  
  begin_labels <- plot_data2 %>%
    fgroup_by(Begin) %>%
    fsummarize(freq = fsum(freq)) %>%
    roworder(-Begin) %>%
    fmutate(label_pos = fcumsum(freq) - freq/2,
            Middle = 0,
            End = 0,
            Begin = glue("{format(freq, big.mark=',', scientific=FALSE, trim = TRUE)} {Begin}"))
  
  middle_labels <- plot_data2 %>%
    fgroup_by(Middle) %>%
    fsummarize(freq = fsum(freq)) %>%
    roworder(-Middle) %>%
    fmutate(label_pos = fcumsum(freq)- freq/2,
            Begin = 0,
            End = 0,
            Middle = glue("{format(freq, big.mark=',', scientific=FALSE, trim = TRUE)} {Middle}"))
  
  end_labels <- plot_data2 %>%
    fgroup_by(End) %>%
    fsummarize(freq = fsum(freq)) %>%
    roworder(-End) %>%
    fmutate(label_pos = fcumsum(freq) - freq/2,
            Begin = 0,
            Middle = 0,
            End = glue("{format(freq, big.mark=',', scientific=FALSE, trim = TRUE)} {End}"))
  
  cat_order <- unique(plot_data3$End)
  unsh_sankey_bar_colors <- bar_colors[c("Active at Start: Homeless", "Inflow","Outflow","Active at End: Housed",
                                         "Enrolled, Homeless","Exited, Permanent", "Enrolled, Housed","Exited, Non-Permanent","Inactive")]
  
  unsh_sankey_bar_colors <- c(unsh_sankey_bar_colors, 
                              c('Sheltered' = get_brand_color('med_grey'),#73655E', 
                                'Unsheltered' = get_brand_color('dark_orange'),'Both' = get_brand_color('med_grey')))
  names(unsh_sankey_bar_colors)[1] <- "Active at Start" 
  unsh_sankey_bar_colors['Active at Start'] <- get_brand_color('med_grey')
  
  ## set up pattern fills for Period Start and Period End strata
  if('Inactive' %in% plot_data3$End){
    if('Both' %in% plot_data3$Middle){
      stratum_bg <- c('transparent',unsh_sankey_bar_colors['Inflow'],'transparent','transparent','transparent',unsh_sankey_bar_colors['Exited, Non-Permanent'],'transparent','transparent',unsh_sankey_bar_colors['Exited, Permanent'],'transparent')
      stratum_fg <- c(unsh_sankey_bar_colors['Active at Start'],'black',unsh_sankey_bar_colors[c('Sheltered','Unsheltered','Both')],'black',unsh_sankey_bar_colors['Inactive'],unsh_sankey_bar_colors['Enrolled, Homeless'],'black',unsh_sankey_bar_colors['Enrolled, Housed'])
      stratum_patterns <- c('','grid_solid','','','','stripe120_longdash','','','stripe120_longdash','')
    } else {
      stratum_bg <- c('transparent',unsh_sankey_bar_colors['Inflow'],'transparent','transparent',unsh_sankey_bar_colors['Exited, Non-Permanent'],'transparent','transparent',unsh_sankey_bar_colors['Exited, Permanent'],'transparent')
      stratum_fg <- c(unsh_sankey_bar_colors['Active at Start'],'black',unsh_sankey_bar_colors[c('Sheltered','Unsheltered')],'black',unsh_sankey_bar_colors['Inactive'],unsh_sankey_bar_colors['Enrolled, Homeless'],'black',unsh_sankey_bar_colors['Enrolled, Housed'])
      stratum_patterns <- c('',mbm_pattern_fills['Inflow'],'','',mbm_pattern_fills['Exited, Non-Permanent'],'','',mbm_pattern_fills['Exited, Non-Permanent'],'')
    }
  } else {
    if('Both' %in% plot_data3$Middle){
      stratum_bg <- c('transparent',unsh_sankey_bar_colors['Inflow'],'transparent','transparent','transparent',unsh_sankey_bar_colors['Exited, Non-Permanent'],'transparent',unsh_sankey_bar_colors['Exited, Permanent'],'transparent')
      stratum_fg <- c(unsh_sankey_bar_colors['Active at Start'],'black',unsh_sankey_bar_colors[c('Sheltered','Unsheltered','Both')],'black',unsh_sankey_bar_colors['Enrolled, Homeless'],'black',unsh_sankey_bar_colors['Enrolled, Housed'])
      stratum_patterns <- c('','grid_solid','','','','stripe120_longdash','','stripe120_longdash','')
    } else {
      stratum_bg <- c('transparent',unsh_sankey_bar_colors['Inflow'],'transparent','transparent',unsh_sankey_bar_colors['Exited, Non-Permanent'],'transparent',unsh_sankey_bar_colors['Exited, Permanent'],'transparent')
      stratum_fg <- c(unsh_sankey_bar_colors['Active at Start'],'black',unsh_sankey_bar_colors[c('Sheltered','Unsheltered')],'black',unsh_sankey_bar_colors['Enrolled, Homeless'],'black',unsh_sankey_bar_colors['Enrolled, Housed'])
      stratum_patterns <- c('',mbm_pattern_fills['Inflow'],'','',mbm_pattern_fills['Exited, Non-Permanent'],'',mbm_pattern_fills['Exited, Non-Permanent'],'')
    }
  }
 
  
  g2 <- ggplot(data = plot_data3 %>% to_lodes_form(axes=1:3),
               aes(x = x, stratum = stratum, y = freq, alluvium = alluvium)
  ) +
    ## add alluvial flow lines
    geom_flow(aes(fill=stratum), alpha = 0.8, aes.flow='backward') +
    
    # Bar (Text) Labels
    geom_text(
      data = begin_labels,
      aes(x = 1, y = label_pos, label = Begin), 
      hjust = 1,
      nudge_x = -0.2,
      size = sys_chart_text_font,inherit.aes = F
    ) +
    
    geom_text(
      data = end_labels,
      aes(x = 1, y = label_pos, label = End), 
      hjust = 0,
      nudge_x = 2.2,
      size = sys_chart_text_font,inherit.aes = F
    ) +
    
    #Color for alluvial flow borders
    scale_color_manual(values = unsh_sankey_bar_colors) +
    #Color for End stratum and alluvial flows
    scale_fill_manual(values = unsh_sankey_bar_colors) +
    
    ## use ggnewscale package to reset scales for pattern fill
    new_scale_fill() +
    ## add boxes at end with pattern fills
    geom_stratum(aes(fill=stratum)) +
    fillpattern::scale_fill_pattern(bg = stratum_bg,
                                    fg = stratum_fg,
                                    patterns = unname(stratum_patterns), min_size = unit(1, 'mm')) +
    geom_label(
      data = middle_labels,
      aes(x = 1, y = label_pos, label = Middle), 
      hjust = 0.5,
      nudge_x = 1,
      size = sys_chart_text_font,inherit.aes = F
    ) +
    # X Axis Labels
    scale_x_discrete(label = c("Period Start + Inflow", "During Period","Period End"),
                     limits = c("Begin","Middle","End"),
                     expand = c(0.5, 0.5)) +
    labs(title = sys_total_count_display(sum(plot_data3$freq), display_var)) +
    
    theme_void() +
    theme(
      legend.position = "none",
      axis.text.x = element_text(
        color = "black",
        size = get_adj_font_size(sys_axis_text_font, isExport = F),
        vjust = 2.5
      ),
      plot.title = element_text(size = sys_chart_title_font, hjust = 0.5)
    )
  
  return(g2)
}