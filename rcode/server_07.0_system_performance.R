
## This script is a place for generalized functions that cut across all system
## performance functionality - system overview, system exits, ...


# Factor levels for Inflow and Outflow types -----------------------------------
active_at_levels <- c(
  "Housed",
  "Homeless"
)

# All possible levels
inflow_detail_levels <- c(
  "First-Time Homeless", 
  "Returned from Permanent",
  "Re-engaged from Non-Permanent",
  "Continuous at Start",
  "Unknown",
  "First-of-Month Exit",
  "something's wrong"
)

outflow_detail_levels <- c(
  "Exited, Non-Permanent",
  "Exited, Permanent",
  "Continuous at End",
  "Last-of-Month Entry",
  "Inactive",
  "something's wrong"
)

# Levels for detail chart
inflow_chart_detail_levels <- c(
  "First-Time Homeless", 
  "Returned from Permanent",
  "Re-engaged from Non-Permanent"
)

outflow_chart_detail_levels <- c(
  "Exited, Non-Permanent",
  "Exited, Permanent",
  "Inactive"
)

inflow_outflow_levels <- c("Inflow","Outflow")

# Levels for summary chart
inflow_summary_chart_levels <- c(
  "Active at Start",
  "Inflow",
  "something's wrong"
)

# Set race/ethnicity filter options based on methodology type selection
# Set special populations options based on level of detail selection
sys_race_ethnicity_cats <- function(methodology = 1){
  if(methodology == 1) sys_race_ethnicity_method1 
  else sys_race_ethnicity_method2
}

get_race_ethnicity_vars <- function(v, methodology_type, race_ethnicity_func) {
  if (v == "All") {
    sys_race_ethnicities_all <- unlist(c(race_ethnicity_func(methodology_type)["Detailed"],"Unknown" = "RaceEthnicityUnknown"))
    names(sys_race_ethnicities_all) <- gsub("Detailed.", "", names(sys_race_ethnicities_all))
    return(sys_race_ethnicities_all)
  } else if (v %in% c("Grouped")) {
    sys_race_ethnicities_grouped <- unlist(c(race_ethnicity_func(methodology_type)["Summarized"], "Unknown" = "RaceEthnicityUnknown"))
    names(sys_race_ethnicities_grouped) <- gsub("Summarized.", "", names(sys_race_ethnicities_grouped))
    return(sys_race_ethnicities_grouped)
  }
}

get_active_info <- function(all_filtered_by_period, all_filtered, lh_info_df,
                            reportStart, reportEnd, session = session) {
  #logToConsole(session, "In get_active_info")
  
  active_info <- get_active_spans(all_filtered_by_period, all_filtered, lh_info_df = lh_info_df,
                                  reportStart = reportStart, reportEnd = reportEnd)
  
  all_filtered_w_first_last_active <- all_filtered_by_period %>%
    fselect(
      period, 
      PersonalID, 
      EnrollmentID, 
      EntryDate, ExitAdjust,
      Destination,
      startDate, endDate,
      ProjectTypeWeight
    ) %>% 
    join(
      active_info,
      on = "EnrollmentID", 
      multiple = TRUE,
      drop.dup.cols = "y"
    ) %>%
    fmutate(
      active_in_period = startDate <= active_end & endDate >= active_start,
      exited_in_period = ExitAdjust %between% list(startDate, endDate),
      period_of_activity = fifelse(active_in_period & (endDate != reportEnd | startDate != reportStart), startDate, NA)
    ) %>%
    fgroup_by(PersonalID, active_start) %>%
    fmutate(
      first_period_for_active = fmin(period_of_activity)
    ) %>%
    fungroup() %>%
    fmutate(
      first_active_date_in_period0 = fcase(
        startDate %between% list(active_start, active_end), startDate,
        active_start %between% list(startDate, endDate), active_start
        # ExitAdjust %between% list(startDate, endDate) & has_active_in_full_period, ExitAdjust # (this would make some cases re-engaged simply because they exited in that period)
      ),
      last_active_date_in_period0 = fcase(
        endDate %between% list(active_start, active_end), endDate,
        active_end %between% list(startDate, endDate), active_end
        # ExitAdjust %between% list(startDate, endDate) & has_active_in_full_period, ExitAdjust
      )
    ) %>%
    funique() %>%
    fgroup_by(PersonalID, period) %>%
    fmutate(
      first_active_date_in_period = fmin(first_active_date_in_period0),
      last_active_date_in_period = fmax(last_active_date_in_period0)
    ) %>%
    fungroup() %>%
    fselect(-first_active_date_in_period0, -last_active_date_in_period0, -period_of_activity)
  
  # get days between the earliest active date in the period and the most recent active before that
  prev_info <- all_filtered_w_first_last_active %>%
    fsubset(!is.na(first_active_date_in_period) & active_start < first_active_date_in_period)
  
  prev_info <- if(fnrow(prev_info) == 0)
    data.table(
      PersonalID = character(), 
      period = factor(),
      prev_active = Date(), 
      prev_exit = Date(), 
      prev_exit_dest_perm = logical()
    )
  else prev_info %>%
    fselect(PersonalID, period, EnrollmentID, ProjectType, active_start, active_end, ExitAdjust, Destination, first_active_date_in_period) %>%
    fmutate(
      prev_active = pmin(active_end, first_active_date_in_period, na.rm=TRUE),
      prev_exit = fifelse(ExitAdjust <= first_active_date_in_period, ExitAdjust, NA)
    ) %>%
    fgroup_by(PersonalID, period) %>%
    fmutate(
      prev_active = fmax(prev_active),
      prev_exit = fmax(prev_exit)
    ) %>%
    fungroup() %>%
    fmutate(
      prev_exit_dest_perm = ExitAdjust == prev_exit & Destination %in% perm_livingsituation
    ) %>%
    fgroup_by(PersonalID, period) %>%
    fmutate(prev_exit_dest_perm = fmax(prev_exit_dest_perm)) %>%
    fungroup() %>%
    fselect(
      PersonalID, 
      period,
      prev_active, prev_exit, prev_exit_dest_perm
    ) %>%
    funique()
  
  next_info <- all_filtered_w_first_last_active %>%
    fsubset(!is.na(last_active_date_in_period) & active_end > last_active_date_in_period)
  
  next_info <- if(fnrow(next_info) == 0)
    data.table(
      PersonalID = character(), 
      period = factor(),
      next_active  = Date()
    )
  else next_info %>%
    fselect(PersonalID, period, active_start, active_end, last_active_date_in_period, exited_in_period, Destination) %>%
    fmutate(
      next_active = pmax(active_start, last_active_date_in_period, na.rm=TRUE)
    ) %>%
    fgroup_by(PersonalID, period) %>%
    fmutate(next_active = fmin(next_active)) %>%
    fungroup() %>%
    fselect(
      PersonalID, 
      period, 
      next_active
    ) %>%
    funique()
  
  prev_next_info <- join(
    prev_info,
    next_info,
    on = c("PersonalID","period"),
    how = "full"
  )
  
  # all_filtered_w_active1 [PersonalID == 203140, .(PersonalID, period, EnrollmentID, active_start, active_end, active_in_period, EntryDate, ExitAdjust, first_period_for_active)]
  all_filtered_w_active_info <- all_filtered_w_first_last_active %>%
    fsubset(active_in_period | (ExitAdjust >= startDate & active_in_full_period & startDate >= first_period_for_active)) %>% # exited_in_period doesn't work because they might have exited after; ExitAdjust >= startDate doesn't work because then we get earlier periods before the active span (10674);
    join(prev_next_info, verbose = F, multiple=TRUE) %>%
    fmutate(MoveInDateAdjust = fcoalesce(MoveInDateAdjust, as.Date(Inf)))
  
  return(all_filtered_w_active_info)
}

get_inflows_and_outflows <- function(all_filtered_w_active_info, chart_type = 'mbm', reportStart = session$userData$ReportStart,
                                     reportEnd = session$userData$ReportEnd, session = session) {
  
  if(fnrow(all_filtered_w_active_info) == 0) {
    dt <- data.table(
      PersonalID = character(), 
      period = factor(), 
      InflowTypeDetail = factor(), 
      OutflowTypeDetail = factor(), 
      InflowTypeSummary = factor(), 
      OutflowTypeSummary = factor(),
      Destination = numeric(),
      EnrollmentID = character(), 
      EnrollmentID_lecr = character(),
      first_active_date_in_period = Date(), 
      prev_active = Date()
    )
    
    if(!IN_DEV_MODE) {
      # only need these vars for QC checks
      dt <- dt %>%
        fselect(-first_active_date_in_period, -prev_active)
    }
    return(dt)
  }
  
  eecrs <- all_filtered_w_active_info %>%
    fmutate(
      straddles_start = startDate %between% list(active_start, active_end),
      sort_var = fifelse(straddles_start, ProjectTypeWeight, -as.numeric(active_start))
    ) %>%
    # New eecr
    roworder(PersonalID, period, -straddles_start, -sort_var, -ProjectTypeWeight, ExitAdjust, verbose = F) %>%
    fgroup_by(PersonalID, period) %>%
    fslice(how="first") %>%
    fmutate(
      prev_active = fcoalesce(prev_active, as.Date(-Inf)),
      prev_exit = fcoalesce(prev_exit, as.Date(-Inf)),
      prev_exit_dest_perm = fcoalesce(as.logical(prev_exit_dest_perm), FALSE),
      first_active_date_in_period = fcoalesce(first_active_date_in_period, as.Date(Inf)),
      
      active_at_start = (
        startDate == first_active_date_in_period & (
          startDate == reportStart |
            (first_active_date_in_period - prev_active) %between% c(0, 14)
        ) | (
          startDate == reportStart &
            startDate <= (first_active_date_in_period + 14) &
            (first_active_date_in_period - prev_active) %between% c(0, 14)
        )
      )
    ) %>%
    fselect(
      PersonalID, period, startDate, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, 
      active_at_start, first_active_date_in_period, prev_active, prev_exit, prev_exit_dest_perm
    )
  
  lecrs <- all_filtered_w_active_info %>%
    fmutate(
      straddles_end = endDate %between% list(active_start, active_end),
      sort_var = fifelse(straddles_end, ProjectTypeWeight, as.numeric(fifelse(ExitAdjust >= startDate, ExitAdjust, active_end))),
      sort_var2 = fifelse(straddles_end, -1*as.numeric(MoveInDateAdjust), fifelse(ExitAdjust >= startDate, Destination/400, 0)) # Destination/400 to make it a double and comparable to as.numeric(MoveInDateadjust) which is a double
    ) %>%
    roworder(PersonalID, period, straddles_end, sort_var, sort_var2, ProjectTypeWeight, verbose = F, na.last = FALSE) %>%
    fgroup_by(PersonalID, period) %>%
    fslice(how="last") %>%
    fmutate(
      next_active = fcoalesce(next_active, as.Date(Inf)),
      last_active_date_in_period  = fcoalesce(last_active_date_in_period, as.Date(-Inf)),
      
      active_at_end = (
        endDate == last_active_date_in_period & (
          endDate == reportEnd |
            (next_active - last_active_date_in_period) %between% c(0, 14)
        ) | (
          endDate == reportEnd &
            endDate > last_active_date_in_period &
            (next_active - last_active_date_in_period) %between% c(0, 14)
        )
      )
    ) %>%
    fselect(
      PersonalID, period, endDate, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, Destination,
      active_at_end, last_active_date_in_period, next_active, exited_in_period
    )
  
  inflows <- eecrs %>%
    fmutate(
      ## INFLOW ## -------------------------------------
      ### Active at Start: Housed/Homeless -----------
      as_housed = active_at_start & MoveInDateAdjust < startDate,
      as_homeless = active_at_start & MoveInDateAdjust >= startDate,
      
      ### First-Time Homeless  ----------
      first_time_homeless = !active_at_start & 
        (first_active_date_in_period - pmax(prev_active, prev_exit)) > 730 &
        first_active_date_in_period != as.Date(Inf),
      
      ### Continuous at Start  ----------
      continuous_at_start = !active_at_start &
        startDate > reportStart & 
        startDate <= first_active_date_in_period + 14 &
        (first_active_date_in_period - prev_active) %between% c(0, 14),
      
      ### Returned / Reengaged ----------
      returned_or_reengaged = !active_at_start & !first_time_homeless & !continuous_at_start &
        (
          (first_active_date_in_period - prev_active) %between% c(15, 730) |
            ((first_active_date_in_period - prev_exit) %between% c(15, 730) & prev_exit >= prev_active)
        ),
      
      returned = returned_or_reengaged & prev_exit_dest_perm & prev_exit == pmax(prev_exit, prev_active),
      reengaged = returned_or_reengaged & !returned,
      
      
      ### First-of-month Exit  ----------
      first_of_month_exit = startDate > reportStart &
        ExitAdjust == startDate,
      
      ### Unknown  ----------
      unknown = first_active_date_in_period == as.Date(Inf) |
        (first_active_date_in_period - prev_exit) %between% c(0, 14),
      
      ### InflowTypeDetail  ----------
      InflowTypeDetail = factor(
        fcase( 
          as_housed, "Housed",
          as_homeless, "Homeless",
          first_time_homeless, "First-Time Homeless",
          returned, "Returned from Permanent",
          reengaged, "Re-engaged from Non-Permanent",
          continuous_at_start, "Continuous at Start",
          unknown, "Unknown",
          first_of_month_exit, "First-of-Month Exit",
          default = "something's wrong"
        ),
        levels = c(active_at_levels, inflow_detail_levels)
      ),
      
      
      ### InflowTypeSummary  ----------
      InflowTypeSummary = fct_collapse(
        InflowTypeDetail, 
        `Active at Start` = active_at_levels, 
        Inflow = inflow_chart_detail_levels
      )
    )
  
  outflows <- lecrs %>%
    fmutate(
      ## OUTFLOW ## ----------------------
      ### AE: Housed --------
      ae_housed = active_at_end & MoveInDateAdjust < endDate,
      
      ### AE: Homeless ----------
      ae_homeless = active_at_end & MoveInDateAdjust >= endDate,
      
      ### Exited, Non-Permanent ----------
      exited_system = exited_in_period & (next_active - last_active_date_in_period) > 14,
      exited_nonperm = exited_system & !Destination %in% perm_livingsituation,
      
      ### Exited, Permanent ----------
      exited_perm = exited_system & Destination %in% perm_livingsituation,
      
      ### Continuous at End ----------
      continuous_at_end = endDate < reportEnd &
        !active_at_end & (next_active - last_active_date_in_period) %between% c(0, 14),
      
      ### Last-of-month Entry ----------
      last_of_the_month_entry = 
        endDate < reportEnd &
        EntryDate == endDate,
      
      ### Inactive ----------
      inactive = ExitAdjust > endDate & (next_active - last_active_date_in_period) > 14 &
        ProjectType %in% nbn_non_res
    )
  # outflows %>% 
  #   fsubset(endDate == ExitAdjust & exited_system & (ae_homeless | ae_housed))
  # outflows <- outflows %>% 
  #   fmutate(OutflowTypeDetail = fifelse(endDate == ExitAdjust & exited_system, 'Exited, Non-Permanent', OutflowTypeDetail),
  #           OutflowTypeSummary = fifelse(endDate == ExitAdjust & exited_system, 'Outflow', OutflowTypeSummary))
  
  outflows <- outflows %>% 
    fmutate(
      ### OutflowTypeDetail  ----------
      OutflowTypeDetail = factor(
        fcase(
          # Active at End (AE): (ExitAdjust > endDate | (ExitAdjust == endDate & days_to_next_lh %between% c(0,14)))
          # S------------------------x---------------------E------x----------------
          # S------------------------x--------------y-------Ex---y------------------
          #   
          # Continuous at End:  ExitAdjust < endDate & days_to_next_lh %between% c(0, 14),
          # S------------------------x--------------------x-E---y------------------
          #   
          # System Exit: ExitAdjust <= endDate & days_to_next_lh > 14
          # S------------------------x--------------------x-E--------------y-------y
          # S------------------------x--------------------Ex---------------y-------y
          ae_housed & if(chart_type == 'exits') !exited_system else TRUE, "Housed",
          ae_homeless  & if(chart_type == 'exits') !exited_system else TRUE, "Homeless",
          inactive, "Inactive",
          exited_nonperm, "Exited, Non-Permanent",
          exited_perm, "Exited, Permanent",
          continuous_at_end, "Continuous at End",
          last_of_the_month_entry, "Last-of-Month Entry",
          default = "something's wrong"
        ),
        levels = c(active_at_levels, outflow_detail_levels)
      ),
      
      ### OutflowTypeSummary----------
      OutflowTypeSummary = fct_collapse(
        OutflowTypeDetail,
        `Active at End` = active_at_levels, 
        Outflow = outflow_chart_detail_levels
      )
    )
  
  inflows_and_outflows <- join(
    inflows, 
    outflows,
    on=c("PersonalID","period"), 
    how = "inner",
    suffix = "_lecr"
  ) %>%
    fselect(
      PersonalID, 
      period, 
      InflowTypeDetail, OutflowTypeDetail, 
      InflowTypeSummary, OutflowTypeSummary, 
      Destination,
      EnrollmentID, EnrollmentID_lecr, 
      first_active_date_in_period, prev_active
    )
  
  if (chart_type == 'mbm') 
    inflows_and_outflows <- inflows_and_outflows %>% 
    fselect(-Destination)
  
  
  if(!IN_DEV_MODE) {
    # only need these vars for QC checks
    inflows_and_outflows <- inflows_and_outflows %>%
      fselect(-first_active_date_in_period, -prev_active)
  }
  
  # inflows_and_outflows[PersonalID == 637203, .(PersonalID, period, EnrollmentID, ProjectType, EntryDate, MoveInDateAdjust, ExitAdjust, InflowTypeDetail, OutflowTypeDetail)]
  return(inflows_and_outflows)
}

# Display Filter Selection in Detail Box ----------------------------------

chart_selection_detail_line <- function(detail_label, val_list, inputVal) {
  return(
    HTML(glue(
      "<strong>{detail_label}:</strong> {getNameByValue(val_list, inputVal)} <br>"
    ))
  )
}

get_adj_font_size <- function(font_size, isExport) {
  return(
    font_size*ifelse(isExport, sys_chart_export_font_reduction, 1)
  )
}

suppress_values <- function(.data, count_var, keep_orig_var = FALSE) {
  
  if(keep_orig_var){
    count_var_orig <- paste0(count_var, '_orig')
    .data <- .data %>% 
      mutate(!! count_var_orig := !!sym(count_var))
  }
  
  .data %>% 
    mutate(
      wasRedacted = between(!!sym(count_var), 1, 10),
      !!count_var := ifelse(!!sym(count_var) <= 10, NA, !!sym(count_var))
    )
}

# Suppression Rule 2: If only one cell in a group (i.e. row and/or column) is suppressed,
# then suppress the next lowest value in that group
suppress_next_val_if_one_suppressed_in_group <- function(.data, group_v, n_v) {
  if(length(group_v) > 1) {
    .data <- .data %>% fgroup_by(group_v)
  }
  
  return(
    .data %>%
      fmutate(
        count_redacted = fsum(wasRedacted),
        next_lowest = fmin(get(n_v)),
        wasRedacted = fifelse(count_redacted == 1 & (
          (wasRedacted & is.na(n_v)) |
            (!wasRedacted & n_v == next_lowest)
        ), TRUE, wasRedacted)
      ) %>%
      fungroup() %>%
      fselect(-c(count_redacted, next_lowest))
  )
}

remove_non_applicables <- function(.data, selection = input$syso_composition_selections) {
  # remove children when vets is selected - since Vets can't be children
  if("Veteran Status (Adult Only)" %in% selection) {
    .data %>% fsubset(!(AgeCategory %in% c("0 to 12", "13 to 17")))
  } 
  # filter to just HoHs and Adults for DV
  else if ("Domestic Violence status" %in% selection) {
    .data %>% fsubset(!(AgeCategory %in% c("0 to 12", "13 to 17")) | CorrectedHoH == 1)
  } else {
    .data
  }
}

toggle_sys_components <- function(prefix = 'syso', cond, init=FALSE) {
  # 1. toggles the filters (disabled for Composition)
  # 2. toggles subtabs and download button based if valid file has been uploaded
  # 3. moves download button to be in line with subtabs
  tabs <- switch(prefix,
                 'syso' = c(
                   "System Flow" = "inflow_outflow",
                   "Client System Status" = "status",
                   "System Demographics" = "comp"
                 ),
                 'syse' = c(
                   "System Exit Types" = "types",
                   "Exits by Year" = "time",
                   "Exits by Subpopulation" = "subpop",
                   "Exits to PH Demographics" = "phd"
                 ),
                 'unsh' = c(
                   'Unsheltered Distribution' = 'dist',
                   'Unsheltered PIT' = 'pit',
                   'Unsheltered System Status' = 'status',
                   'Unsheltered Demographics' = 'demog'
                 )
  )
  

  prefix4 <- ifelse(prefix == 'sys', 'syso',prefix)
  prefixnone <- ifelse(prefix == 'sys', '', ifelse(prefix=='syse', 'syse_', 'unsh'))
  
  for (tab in tabs) {
    shinyjs::toggle(glue('{prefix}_{tab}_subtabs'), condition = cond)
    shinyjs::toggle(selector = glue('#{prefix}_{tab}_subtabs + div.tab-content'), condition = cond)
  }
  
    shinyjs::toggle(glue('{prefixnone}client_level_download_btn'), condition = cond)
    if(init) {
      shinyjs::runjs(glue("
      document.getElementById('{prefix4}_tabbox')
        .insertAdjacentHTML('beforeEnd', '<li class=\"sys_download_tab\" id=\"{prefixnone}client_level_download_tab\"></li>');
      $('#{prefixnone}client_level_download_btn').appendTo('#{prefixnone}client_level_download_tab')
        .toggle('{cond}' == 'TRUE');
    "))
    }
 
  
}

sys_heatmap_xl_export <- function(file, 
                                  type = 'overview',
                                  methodology_type,
                                  selections,
                                  people_univ,
                                  plot_df = sys_comp_plot_df,
                                  summary_df = sys_comp_selections_summary(),
                                  export_df = NULL,
                                  in_demo_mode = input$in_demo_mode
                                  ){
 
  #selections <- input$system_composition_selections
  v1 <- gsub("Races/Ethnicities", "Race", selections[1])
  v1 <- gsub("Veteran Status \\(Adult Only\\)", "Veteran Status", v1)
  
  # multiple selections
  # reshape so the values of v1 are the column headers and v2 are the "row headers"
  # though technically just a column
  if(length(selections) > 1) {
    v2 <- gsub("Races/Ethnicities", "Race", selections[2])
    v2 <- gsub("Veteran Status \\(Adult Only\\)", "Veteran Status", v2)
    
    # make sure R/E is the rows, not the columns
    if (v1 %in% c("All Race", "Grouped Race")) {
      selections <- c(selections[2], selections[1])
    }
    
    num_df <- plot_df() %>% #sys_comp_plot_df() %>%
      pivot(
        how = 'wider',
        names = selections[1],
        values = 'n',
        fill = list(n = 0)
      )
    
    # Create x.y% version
    pct_df <- num_df %>%
      ftransformv(vars = num_vars(., return="names"),  FUN = function(x) {
        (x / fsum(x) * 100) %>% 
          replace_na(0) %>%
          round(1) %>%
          paste0("%")
      })
    
    # create totals, but only for Method1
    if(methodology_type == 1) { 
      # create total row
      total_num_row <- num_df %>%
        summarise(!!selections[1] := "Total",
                  across(where(is.numeric), \(x) sum(x, na.rm = TRUE))) %>%
        rename(!!selections[2] := !!selections[1])
      
      total_n <- sum(plot_df()$n, na.rm = TRUE)
      
      total_pct_row <- total_num_row %>% 
        mutate(
          across(where(is.numeric), ~ (. / total_n * 100) %>%
                   replace_na(0) %>%
                   round(1) %>%
                   paste0("%")))
      
      # Add Total Row and create a total column
      num_df <- num_df %>%
        rowbind(total_num_row) %>%
        mutate(Total = rowSums(select(., where(is.numeric)), na.rm = TRUE))
      
      pct_df <- pct_df %>% 
        rowbind(total_pct_row) %>%
        mutate(
          Total =  paste0(
            round(
              replace_na(num_df$Total / total_n * 100, 0),
              1
            ),
            "%"
          )
        )
    }
  } 
  # single selection
  else {
    num_df <- plot_df()
    
    pct_df <- num_df %>%
      fmutate(across(where(is.numeric), function(x) (x / sum(x, na.rm = TRUE) * 100) %>%
                      round(1) %>%
                      paste0("%")))  %>% 
      frename("pct" = n)
    
    if(methodology_type == 1) { 
      pct_df <- pct_df %>%
        rowbind(
          setNames(
            data.frame("Total", "100%"), 
            c(selections, "pct")
          )
        )
      num_df <- num_df %>%
        rowbind(summarise(., !!sym(selections) := "Total", n = sum(n, na.rm = TRUE)))
    }
  }
  
  if(type == 'overview'){
    if (length(selections) > 1) {
      num_tab_name <- glue("{v1} By {v2} #")
      pct_tab_name <- glue("{v1} By {v2} %")
    } else {
      num_tab_name <- glue("{v1} #")
      pct_tab_name <- glue("{v1} %")
    }
    
    write_xlsx(
      setNames(
        list(summary_df, num_df, pct_df),
        #list(sys_comp_selections_summary(), num_df, pct_df),
        c("System Demographics Metadata", num_tab_name, pct_tab_name)
      ),
      path = file,
      format_headers = FALSE,
      col_names = TRUE
    )
    
    exportTestValues(sys_comp_df = people_univ) #get_people_universe_filtered())
    exportTestValues(sys_comp_report_num_df = num_df)
    exportTestValues(sys_comp_report_pct_df = pct_df)
    logMetadata(session, paste0("Downloaded System Overview Tabular Data: ", input$syso_tabbox,
                                if_else(isTruthy(in_demo_mode), " - DEMO MODE", "")))
  } else if (type == 'exits'){
    if (length(selections) > 1) {
      
      tab_name <- glue(str_remove_all("{v2}By{v1}CrossTab", ' '))
    } else {
      tab_name <- glue(str_remove_all("{v1}CrossTab",' '))
    }
    write_xlsx(
      setNames(
        list(summary_df, export_df),
        #list(sys_phd_selections_summary(), sys_phd_export()),
        c("SystemExitDemographics Metadata", tab_name)
      ),
      path = file,
      format_headers = FALSE,
      col_names = TRUE
    )
    
    exportTestValues(sys_phd_df = export_df) #sys_phd_export())
    
    logMetadata(session, paste0("Downloaded System Exits Tabular Data: ", input$syse_tabbox,
                                if_else(isTruthy(in_demo_mode), " - DEMO MODE", "")))
  } else if (type == 'unsheltered'){
   
    tab_name <- ifelse(length(selections) > 1,
                       glue(str_remove_all("{v2}By{v1}CrossTab", ' ')),
                       glue(str_remove_all("{v1}CrossTab",' ')))
    
    write_xlsx(
      setNames(
        list(summary_df, export_df),
        c("UnshelteredDemographics Metadata", tab_name)
      ),
      path = file,
      format_headers = FALSE,
      col_names = TRUE
    )
  }
  
}

# PowerPoint Export -------------------------------------------------------
## joint ppt export function for System Overview and System Exits
sys_perf_ppt_export <- function(file,
                                type = 'overview',
                                title_slide_title,
                                summary_items,
                                plots,
                                summary_font_size,
                                startDate = session$userData$ReportStart, 
                                endDate = session$userData$ReportEnd, 
                                sourceID = session$userData$Export$SourceID,
                                in_demo_mode = input$in_demo_mode) {
  
  if(type == 'overview'){
    logMetadata(session, paste0("Downloaded System Overview Powerpoint: ", title_slide_title,
                                if_else(isTruthy(in_demo_mode), " - DEMO MODE", "")))
  } else if (type == 'exits'){
    logMetadata(session, paste0("Downloaded System Exits Powerpoint: ", title_slide_title,
                                if_else(isTruthy(in_demo_mode), " - DEMO MODE", "")))
  }
  
  #NEED TO UPDATE - if want to get more granular, need to detect with title slide
  
  report_period <- paste0("Report Period: ", 
                          format(startDate, "%m/%d/%Y"),
                          " - ",
                          format(endDate, "%m/%d/%Y")
  )
  loc_title <- ph_location_type(type = "title")
  loc_footer <- ph_location_type(type = "ftr")
  loc_dt <- ph_location_type(type = "dt")
  loc_slidenum <- ph_location_type(type = "sldNum")
  loc_body <- ph_location_type(type = "body")
  loc_subtitle <- ph_location_type(type = "subTitle")
  loc_ctrtitle <- ph_location_type(type = "ctrTitle")
  
  fp_normal <- fp_text(font.size = summary_font_size)
  fp_title <- fp_text(font.size = ppt_chart_title_font_size)
  fp_bold <- update(fp_normal, bold = TRUE)
  fp_red <- update(fp_normal, color = "red")
  
  ppt <- read_pptx(here("www","system_pptx_template.pptx"))
  
  add_footer <- function(.ppt) {
    return(
      .ppt %>%
        ph_with(value = paste0("CoC Code: ", sourceID), location = loc_footer) %>%
        ph_with(value = report_period, location = loc_dt) %>%
        ph_with(
          value = paste0(
            "Export Generated: ",
            format(Sys.Date()),
            "\n",
            "https://hmis.abtsites.com/eva/"
          ),
          location = loc_slidenum
        )
    )
  }
  
  # title Slide
  ppt <- add_slide(ppt, layout = "Title Slide", master = "Office Theme") %>%
    ph_with(value = title_slide_title, location = loc_ctrtitle) %>%
    ph_with(value = "Eva Image Export", location = loc_subtitle) %>%
    add_footer()
  
 
  
  if(type == 'exits_comparison'){
    for(summary_slide_title in names(summary_items)) {
      p <- summary_items[[summary_slide_title]]
      if(!is.null(p)) {
        
        s_items <- do.call(block_list, lapply(1:nrow(p), function(i) {
          fpar(
            ftext(paste0(p$Chart[i], ": ", p$Value[i]), fp_normal)
          )
        }))
        
        add_slide(ppt, layout = "Title and Content") %>%
          ph_with(value = summary_slide_title, location = loc_title) %>%
          ph_with(
            value = s_items,
            level_list = c(rep(1L, length(s_items))),
            location = loc_body
          ) %>% 
          add_footer()
      }
    }
  } else {
    # Summary
    s_items <- do.call(block_list, lapply(1:nrow(summary_items), function(i) {
      fpar(
        ftext(paste0(summary_items$Chart[i], ": ", summary_items$Value[i]), fp_normal)
      )
    }))
    
    ppt <- add_slide(ppt, layout = "Title and Content") %>%
      ph_with(value = "Summary", location = loc_title) %>%
      ph_with(
        value = s_items,
        level_list = c(rep(1L, length(s_items))),
        location = loc_body
      ) %>% 
      add_footer()
  }
  
 
  # Chart
  for(plot_slide_title in names(plots)) {
    p <- plots[[plot_slide_title]]
    if(!is.null(p)) {
      ppt <- add_slide(ppt, layout = "Title and Content", master = "Office Theme") %>%
        ph_with(value = fpar(ftext(plot_slide_title, fp_title)), location = loc_title) %>%
        ph_with(value = p, location = loc_body) %>%
        add_footer()
    }
  }
  
  # Export the PowerPoint
  return(print(ppt, target = file))
}

#### DISPLAY FILTER SELECTIONS ###
sys_detailBox <- function(
    selection = NULL,
    detail_type = 'overview',
    methodology_type = input$syse_methodology_type,
    cur_project_types = input$syse_project_type,
    startDate = session$userData$ReportStart,
    endDate = session$userData$ReportEnd,
    age = input$syse_age,
    spec_pops = input$syse_spec_pops,
    race_eth = input$syse_race_ethnicity
) {
  
  # Date Range
  date_range <- list(
    strong(fifelse(detail_type == 'time', "Current Year Date Range: ","Date Range: ")),
    format(startDate, "%m-%d-%Y"), " to ", format(endDate, "%m-%d-%Y"), br()
  )
   
  if(detail_type == 'time') { 
    date_range <- c(
      date_range, 
      list(
        strong("Previous Year Date Range: "),
        format(startDate - years(1) , "%m-%d-%Y"), " to ", format(endDate - years(1), "%m-%d-%Y"), br()
      )
    )
  } else if (detail_type == 'subpop') {
    subpop_mini_header <- list(HTML("<b>Subpopulation Selections</b> <br>") )
  }
  
  if(!is.null(race_eth) && (race_eth != "All" | (!is.null(selection) & !is.na(methodology_type)))){
    
    race_eth_methodology_type <- list(
      #detail_line for "Methodology Type" where only the first part of the label before the : is pulled in
      HTML(glue(
        "<b>Race/Ethnicity Methodology Type:</b> {str_sub(getNameByValue(sys_methodology_types , methodology_type), start = 1, end = 8)} <br>"
      ))
    )
    
  } else {
    race_eth_methodology_type <- NULL
  }
  
  if (cur_project_types != "All"){
    
    project_type <- c(
      list(chart_selection_detail_line("Project Type Group", sys_project_types, str_remove(cur_project_types, "- ")))
    )
  } else {
    project_type <- NULL
  }
  
  # For System Comp/Demographics and System Exits, the demographic items to display 
  # are which checkboxes user selected for the chart. Otherwise, they're the selected filter values
  demographics <- if(!is.null(selection) & detail_type != 'subpop') {
    list(
      HTML(glue("<strong>Selections</strong>: {paste(selection, collapse=' and ')} <br>"))
    )
  } else if (detail_type == 'subpop'){
    list(
      if (length(age) != length(sys_age_cats))
        HTML(glue(
          "<div style='text-indent: 20px;'><b>Age:</b> {paste(age, collapse = ', ')}</div>"
        )),
      
      if (!is.null(race_eth) && race_eth != "All")
        div(style='text-indent: 20px;',
            chart_selection_detail_line("Race/Ethnicity", sys_race_ethnicity_cats(methodology_type), race_eth)),
      
      if(getNameByValue(sys_spec_pops_people, spec_pops) != "All Statuses")
        HTML(glue(
          "<div style='text-indent: 20px;'><b>Veteran Status:</b> {paste(getNameByValue(sys_spec_pops_people, spec_pops), '(Adult Only)')}</div>"
        ))
    )
  } else {
    list(
      if (length(age) != length(sys_age_cats))
        HTML(glue(
          "<b>Age:</b> {paste(age, collapse = ', ')} <br>"
        )),
      
      if (!is.null(race_eth) && race_eth != "All")
        chart_selection_detail_line("Race/Ethnicity", sys_race_ethnicity_cats(methodology_type), race_eth),
      
      if(getNameByValue(sys_spec_pops_people, spec_pops) != "All Statuses")
        HTML(glue(
          "<b>Veteran Status:</b> {paste(getNameByValue(sys_spec_pops_people, spec_pops), '(Adult Only)')} <br>"
        ))
    )
  }
  
  if(detail_type == 'subpop'){
    if (!is.null(race_eth) && race_eth != "All"){
      return(c(date_range, race_eth_methodology_type, subpop_mini_header, demographics))
    } else {
      return(c(date_range, subpop_mini_header, demographics))
    }
    
  }  else {
    return(c(date_range, race_eth_methodology_type, project_type, demographics))
  }
}

toggle_download_buttons <- function(prefix='sys', subtab = 'comp',plot_df) {
  shinyjs::toggle(glue("{prefix}_{subtab}_download_btn"), condition = sum(plot_df$n > 10, na.rm = TRUE) > 0)
  shinyjs::toggle(glue("{prefix}_{subtab}_download_btn_ppt"), condition = sum(plot_df$n > 10, na.rm = TRUE) > 0)
}

get_var_cols <- function(methodology_type, race_ethnicity_func = sys_race_ethnicity_cats) {
  return(
    list(
      "Age" = "AgeCategory",
      "All Races/Ethnicities" = get_race_ethnicity_vars("All", methodology_type = methodology_type, 
                                                        race_ethnicity_func = race_ethnicity_func),
      "Grouped Races/Ethnicities" = get_race_ethnicity_vars("Grouped", methodology_type = methodology_type, 
                                                            race_ethnicity_func = race_ethnicity_func),
      #"Domestic Violence" = "DomesticViolenceCategory", #VL 9/20/24: Not including for launch
      # "Homelessness Type" =  "HomelessnessType",# Victoria, 8/15/24: Not including this for Launch
      "Veteran Status (Adult Only)" =  "VeteranStatus"
    )
  )
}

# Total Count Above Chart -------------------------------------------------
sys_total_count_display <- function(total_count, display_var ) {
  return(paste0(
    str_wrap(
      paste0(
        display_var,#full_unit_of_analysis_display(),
        ": ",
        format(total_count, big.mark = ',', scientific = FALSE, trim = TRUE)
      ),
      width = 40
    ),
    "\n")
  )
}

sys_race_ethnicity_cats <- function(methodology = 1){
  if(methodology == 1) sys_race_ethnicity_method1 
  else sys_race_ethnicity_method2
}

# Demographic chart-specific stuff-----------------
sys_demographics_selection_info <- function(type = 'overview', selection = input$sys_composition_selections){
  
  if(type == 'overview'){
    df <- data.frame(
      Chart = c(
        "Demographic Selection 1",
        "Demographic Selection 2",
        "Total Served People"
      ),
      Value = c(
        selection[1],
        selection[2],
        nrow(get_people_universe_filtered() %>% remove_non_applicables(selection = selection))
      )
    )
  } else if (type == 'exits'){
    if(length(selection) == 1){
      df <- data.frame(
        Chart = c(
          "Demographic Selection 1",
          "Total People with System Exit",
          "Total People with PH System Exit"
        ),
        Value = c(
          selection[1],
          fnrow(all_filtered_syse_demog()),
          fnrow(all_filtered_syse_demog() %>% fsubset(Destination %in% perm_livingsituation))
          
        )
      )
    } else if(length(selection) == 2){
      
      df <- data.frame(
        Chart = c(
          "Demographic Selection 1",
          "Demographic Selection 2",
          "Total People with System Exit",
          "Total People with PH System Exit"
        ),
        Value = c(
          selection[1],
          selection[2],
          fnrow(all_filtered_syse_demog()),
          fnrow(all_filtered_syse_demog() %>% fsubset(Destination %in% perm_livingsituation))
          
        )
      )
    }
  }
  
  return(df)
}

get_selection_cats <- function(selection,methodology_type){
  # this gets all the categories of the selected variable
  # this is used to make sure even empty categories are included in the chart
  # methodology_type <- switch(type,
  #                            'overview' = input$syso_methodology_type,
  #                            'exits' = input$syse_methodology_type,
  #                            'unsh' = input$methodology_type)
  return(
    switch(
      selection,
      "Age" = sys_age_cats,
      "All Races/Ethnicities" = get_race_ethnicity_vars("All", methodology_type = methodology_type, 
                                                        race_ethnicity_func = sys_race_ethnicity_cats),
      "Grouped Races/Ethnicities" = get_race_ethnicity_vars("Grouped", methodology_type = methodology_type, 
                                                            race_ethnicity_func = sys_race_ethnicity_cats),
      #"Domestic Violence" = sys_dv_pops, VL 9/20/24: Not including for launch
      # Update Veteran status codes to 1/0, because that's how the underlying data are
      # we don't do that in the original hardcodes.R list 
      # because the character versions are needed for the waterfall chart
      "Veteran Status (Adult Only)" = {
        sys_veteran_pops$Veteran <- 1
        sys_veteran_pops$`Non-Veteran/Unknown` <- 0
        sys_veteran_pops
      }
      # "Homelessness Type" = c("Homelessness Type1", "Homelessness Type2") # Victoria, 8/15/24: Not including this for Launch
    )
    
  )
}

get_sys_plot_df_1var <- function(comp_df, var_col, selection = input$system_composition_selections, session = session) {
  # if number of variables associated with selection > 1, then they're dummies
  
  if (length(var_col) > 1) {
    plot_df <- comp_df %>%
      pivot(
        how="longer",
        ids = "PersonalID",
        names = list(selection, "n")
      ) %>%
      fgroup_by(selection) %>%
      fsummarize(n = fsum(n))
    
  } else {
    plot_df <- as.data.frame(table(comp_df[[var_col]]))
    names(plot_df) <- c(selection, "n")
    
    if(selection == "Domestic Violence Status") {
      plot_df <- plot_df %>% rowbind(tibble(
        `Domestic Violence Status` = "DVTotal",
        n = sum(plot_df %>% 
                  fsubset(`Domestic Violence Status` != "NotDV") %>%
                  pull(n), na.rm = TRUE)))
    }
  }
  return(plot_df)
}

get_sys_plot_df_2vars <- function(comp_df, var_cols, selections = input$system_composition_selections, session = session) {
  
 
  # Function to process each combination of the variables underlying the all-served
  # selections E.g. if Age and Race (and Method 1),
  # then we'd combine 0 to 12 with White, 0 to 12 with Black,
  # 13 to 24 with White, etc.
  process_combination <- function(v1, v2, comp_df, var_cols, selections, session = session) {
    logToConsole(session, glue("processing combination of {v1} and {v2}"))
    freq_df <- as.data.frame(table(comp_df[[v1]], comp_df[[v2]]))
    names(freq_df) <- c(
      selections[1],
      selections[2],
      "n"
    )
    
    # for selections comprised of multiple (binary/dummy) vars (e.g. Race), 
    # filter to the 1s and change the 1 to the variable name
    for (i in seq_along(selections)) {
      v <- get(paste0("v", i))
      vname <- sym(selections[i])
      var_cats <- var_cols[[vname]]
      if (length(var_cats) > 1) {
        freq_df <- freq_df %>%
          filter(!!vname == 1) %>%
          mutate(!!vname := v)
      }
    }
    return(freq_df)
  }
  # Get a dataframe of the freqs of all combinations
  # along with percents
  freqs <- expand_grid(v1 = var_cols[[selections[1]]], v2 = var_cols[[selections[2]]]) %>%
    pmap_dfr(~ process_combination(..1, ..2, comp_df, var_cols = var_cols, selections = selections, session = session)) # %>%
  # mutate(pct = (n / sum(n, na.rm = TRUE)))
  
  # Handle DV, since the "Total" is not an actual value of DomesticViolenceCategory.
  if ("Domestic Violence Status" %in% selections) {
    dv_totals <- freqs %>%
      fsubset(`Domestic Violence Status` %in% c("DVFleeing", "DVNotFleeing")) %>%
      group_by(!!sym(
        ifelse(
          selections[1] == "Domestic Violence Status",
          selections[2],
          selections[1]
        )
      )) %>%
      summarize(`Domestic Violence Status` = "DVTotal",
                n = sum(n, na.rm = TRUE)) #,
    # pct = sum(pct, na.rm = TRUE))
    freqs <- rowbind(freqs, dv_totals)
  }
  
  return(freqs)
}

# Period-Specific Enrollment Categories ----------------------------------------
# "expand" the dataset to get repeated rows per period (full + each month)
# then filter based on the period start and end
expand_by_periods <- function(dt, chart_type = 'mbm', reportStart = session$userData$ReportStart, reportEnd = session$userData$ReportEnd, session = session) {
  if(chart_type == 'mbm'){
    all_periods <- data.table(
      period = factor(names(session$userData$report_dates)),
      startDate = as.Date(sapply(session$userData$report_dates, `[`, 1)),
      endDate = as.Date(sapply(session$userData$report_dates, `[`, 2))
    ) %>% 
      ftransform(
        exit_cutoff = startDate %m-% years(2),
        temp_key = 1
      )
    
  } else if(chart_type == 'exits_time'){
    all_periods <- data.table(
      period = c('Current Year','Previous Year'),
      startDate = c(reportStart,
                    reportStart %m-% years(1)),
      endDate = c(reportEnd,
                  reportEnd %m-% years(1))
    ) %>% 
      ftransform(
        exit_cutoff = startDate %m-% years(2),
        temp_key = 1
      )
  } else {
    all_periods <- data.table(
      period = c('Full'),
      startDate = reportStart,
      endDate = reportEnd
    ) %>% 
      ftransform(
        exit_cutoff = startDate %m-% years(2),
        temp_key = 1
      )
  }
  
  
  dt %>%
    ftransform(temp_key = 1) %>%
    join(
      all_periods,
      on = "temp_key",
      multiple = TRUE
    ) %>%
    fselect(-temp_key, -exit_cutoff) %>%
    setkeyv(cols=c("PersonalID", "period", "EnrollmentID"))
}

get_enrollments_filtered <- function(
    enrollment_cats,
    client_cats,
    syse_hh_type,
    syse_level_of_detail,
    syse_project_type,
    lh_res_types = lh_residential_project_types,
    ph_types = ph_project_types,
    out_type = out_project_type,
    non_res_types = non_res_project_types,
    filter_hh_type = TRUE,
    filter_pt = TRUE
) {
  
  join(
    enrollment_cats,
    client_cats %>% fselect(PersonalID, VeteranStatus),
    on = "PersonalID", 
    how = "inner"
  ) %>%
    fsubset(
      # Household type filter
      (if (filter_hh_type) {
        (syse_hh_type == "All" |
           (syse_hh_type == "YYA" & HouseholdType %in% c("PY", "UY")) |
           (syse_hh_type == "YYA" & HouseholdType == "CO" & VeteranStatus != 1) | 
           (syse_hh_type == "AO" & HouseholdType %in% c("AOminusUY","UY")) | 
           (syse_hh_type == "AC" & HouseholdType %in% c("ACminusPY","PY")) | 
           syse_hh_type == HouseholdType)
      } else {
        TRUE
      }) &
        
      # Level of detail filter
      (syse_level_of_detail == "All" |
       (syse_level_of_detail == "HoHsAndAdults" &
          (MostRecentAgeAtEntry >= 18 | CorrectedHoH == 1)) |
       (syse_level_of_detail == "HoHsOnly" &
          CorrectedHoH == 1)) &
      
        (if (filter_pt) {
          # Project type filter (wrapped in parentheses to preserve logical order of operations)
          (syse_project_type == "All" |
             (syse_project_type %in% c("LHRes", "AllRes") & ProjectType %in% lh_res_types) |
             (syse_project_type %in% c("PHRes", "AllRes") & ProjectType %in% ph_types) |
             (syse_project_type == "SO" & ProjectType == out_type) |
             (syse_project_type == "AllNonRes" & ProjectType %in% non_res_types))
        } else {
          TRUE
        })
      # Project type filter (wrapped in parentheses to preserve logical order of operations)
      # (syse_project_type == "All" |
      #  (syse_project_type %in% c("LHRes", "AllRes") & ProjectType %in% lh_res_types) |
      #  (syse_project_type %in% c("PHRes", "AllRes") & ProjectType %in% ph_types) |
      #  (syse_project_type == "SO" & ProjectType == out_type) |
      #  (syse_project_type == "AllNonRes" & ProjectType %in% non_res_types))
    ) |>
    fselect(-VeteranStatus)
}

# A function that returns a reactive expression
create_filtered_enrollments_reactive <- function(prefix, prev_yr = FALSE, filter_hh_type = TRUE) {
  reactive({
    enrollment_cats <- if (prev_yr) session$userData$enrollment_categories_prev else session$userData$enrollment_categories
    
    get_enrollments_filtered(
      enrollment_cats      = enrollment_cats,
      client_cats          = session$userData$client_categories,
      syse_hh_type         = input[[paste0(prefix, "_hh_type")]], # Dynamic input access
      syse_level_of_detail = input[[paste0(prefix, "_level_of_detail")]],
      syse_project_type    = input[[paste0(prefix, "_project_type")]],
      filter_hh_type       = filter_hh_type,
      filter_pt            = TRUE
    )
  })
}

# Preparing exports --------------
sys_export_summary_initial_df <- function(type = 'overview', tabbox,filter_vals=NULL, global_vars = NULL, session = session) {
  
  # tabbox <- switch(type,
  #                  'overview' = input$syso_tabbox,
  #                  'unsh' = input$unsh_tabbox,
  #                   input$syse_tabbox
  #                  )
  in_demo_mode <- ifelse(!is.null(global_vars), global_vars$in_demo_mode, input$in_demo_mode)
  
  logMetadata(session, glue("Downloaded System {ttype} Tabular Data: {tabbox}{demotext}",
                            ttype=str_to_title(type),
                            demotext = if_else(isTruthy(in_demo_mode), " - DEMO MODE", "")))
  #browser()
  if(type == 'exits_time'){
    
    df <- data.frame(
      Chart = c(
        "Current Year Start Date",
        "Current Year End Date",
        "Previous Year Start Date",
        "Previous Year End Date",
        "Methodology Type",
        "Household Type",
        "Level of Detail",
        "Project Type Group"
      )
    ) 
  } else if(type == 'unsh'){
    df <- data.frame(
      Chart = c(
        "Start Date",
        "End Date",
        "Methodology Type",
        "Household Type",
        "Level of Detail",
        "Unsheltered Project Type Group"
      )
    )
  } else {
    
    df <- data.frame(
      Chart = c(
        "Start Date",
        "End Date",
        "Methodology Type",
        "Household Type",
        "Level of Detail",
        "Project Type Group"
      )
    )
    
  }
  
  values <- c(
    strftime(session$userData$ReportStart, "%m/%d/%y"),
    strftime(session$userData$ReportEnd, "%m/%d/%y")
  )
  
  values <- c(
    values, 
    switch(type,
           'overview' = c(
             getNameByValue(sys_methodology_types, 
                            ifelse(tabbox == '<h4>System Demographics',
                                   ifelse('All Races/Ethnicities' %in% input$syso_composition_selections, '1',
                                          ifelse('Grouped Races/Ethnicities' %in% input$syso_composition_selections, '2', NA)),
                                   input$syso_methodology_type))
           ),
           'exits' = c(
             getNameByValue(sys_methodology_types, 
                            ifelse(tabbox == '<h4>Exits to PH Demographics</h4>',
                                   ifelse('All Races/Ethnicities' %in% input$syse_phd_selections, '1',
                                          ifelse('Grouped Races/Ethnicities' %in% input$syse_phd_selections, '2', NA)),
                                   input$syse_methodology_type))
           ),
           'exits_time' = c(
             strftime(session$userData$ReportStart - years(1), "%m/%d/%y"),
             strftime(session$userData$ReportEnd - years(1), "%m/%d/%y"),
             getNameByValue(sys_methodology_types, input$syse_methodology_type)
           ),
           'unsh' = c(
             getNameByValue(sys_methodology_types,
                            ifelse(tabbox == '<h4>Unsheltered Demographics</h4>',
                                   ifelse('All Races/Ethnicities' %in% input$`demog-demog_selections`, '1',
                                          ifelse('Grouped Races/Ethnicities' %in% input$`demog-demog_selections`, '2', NA)),
                                   filter_vals$methodology_type()))
           ),
    )
  )
  
  prefix <- fcase(
    type == "overview", "syso",
    type == "unsh", "unsh",
    grepl("exits", type), "syse",
    default = "syso"
  )
  
  if(is.null(filter_vals)){
    
    values <- c(
      values,
      getNameByValue(sys_hh_types, input[[paste0(prefix, "_hh_type")]]),
      getNameByValue(sys_level_of_detail, input[[paste0(prefix, "_level_of_detail")]]),
      getNameByValue(sys_project_types, input[[paste0(prefix, "_project_type")]])
    )
  } else {
    values <- c(
      values,
      getNameByValue(sys_hh_types, filter_vals$hh_type()),
      getNameByValue(sys_level_of_detail, filter_vals$level_of_detail()),
      getNameByValue(sys_project_types, filter_vals$project_type())
    )
  }
  
  
  df$Value <- values
  # remove Methodology Type line if value was NA
  df <- df[df$Value != 'NA, NA',]
  return(df)
}

sys_export_filter_selections <- function(type = 'overview', filter_vals = NULL, session = session) {
  
  selections <- tibble(
    Chart = if(type == 'exits_subpop')
      c('Subpopulation Age', 'Subpopulation Veteran Status', 'Subpopulation Race/Ethnicity')
    else
      c('Age', 'Veteran Status', 'Race/Ethnicity')
  )
  
  values <- switch(type,
                   'overview' = c(
                     if(identical(sys_age_cats, input$syso_age)) {"All Ages"} else {paste(input$syso_age, collapse=", ")},
                     getNameByValue(sys_spec_pops_people, input$syso_spec_pops),
                     getNameByValue(sys_race_ethnicity_cats(input$syso_methodology_type), input$syso_race_ethnicity)
                   ),
                   'exits' = c(
                     if(identical(sys_age_cats, input$syse_age)) {"All Ages"} else {paste(input$syse_age, collapse=", ")},
                     getNameByValue(sys_spec_pops_people, input$syse_spec_pops),
                     getNameByValue(sys_race_ethnicity_cats(input$syse_methodology_type), input$syse_race_ethnicity)
                   ),
                   'exits_subpop' = c(
                     if(identical(sys_age_cats, input$syse_subpop_age)) {"All Ages"} else {paste(input$syse_subpop_age, collapse=", ")},
                     getNameByValue(sys_spec_pops_people, input$syse_subpop_spec_pops),
                     getNameByValue(sys_race_ethnicity_cats(input$syse_methodology_type), input[[glue('syse_subpop_race_ethnicity{input$syse_methodology_type}')]])
                   ),
                   'unsheltered' = c(
                     if(identical(sys_age_cats, filter_vals$age())) {"All Ages"} else {paste(filter_vals$age(), collapse=", ")},
                     getNameByValue(sys_spec_pops_people, filter_vals$spec_pops()),
                     getNameByValue(sys_race_ethnicity_cats(filter_vals$methodology_type()), filter_vals$race_ethnicity())
                   ),
  )
  selections$Value <- values
  
  return(selections)
}

sys_perf_ppt_export <- function(file,
                                type = 'overview',
                                title_slide_title,
                                summary_items,
                                plots,
                                summary_font_size,
                                startDate = session$userData$ReportStart, 
                                endDate = session$userData$ReportEnd, 
                                sourceID = session$userData$Export$SourceID,
                                in_demo_mode = input$in_demo_mode, session = session) {
  
  logToConsole(session, paste0("In sys_perf_ppt_export, where type = ", type))
  logMetadata(session, paste0("Downloaded System ", stringr::str_to_title(type), " Powerpoint: ", title_slide_title,
                              if_else(isTruthy(in_demo_mode), " - DEMO MODE", "")))
  
  #NEED TO UPDATE - if want to get more granular, need to detect with title slide
  
  report_period <- paste0("Report Period: ", 
                          format(startDate, "%m/%d/%Y"),
                          " - ",
                          format(endDate, "%m/%d/%Y")
  )
  loc_title <- ph_location_type(type = "title")
  loc_footer <- ph_location_type(type = "ftr")
  loc_dt <- ph_location_type(type = "dt")
  loc_slidenum <- ph_location_type(type = "sldNum")
  loc_body <- ph_location_type(type = "body")
  loc_subtitle <- ph_location_type(type = "subTitle")
  loc_ctrtitle <- ph_location_type(type = "ctrTitle")
  
  fp_normal <- fp_text(font.size = summary_font_size)
  fp_title <- fp_text(font.size = ppt_chart_title_font_size)
  fp_bold <- update(fp_normal, bold = TRUE)
  fp_red <- update(fp_normal, color = "red")
  
  ppt <- read_pptx(here("www","system_pptx_template.pptx"))
  
  add_footer <- function(.ppt) {
    return(
      .ppt %>%
        ph_with(value = paste0("CoC Code: ", sourceID), location = loc_footer) %>%
        ph_with(value = report_period, location = loc_dt) %>%
        ph_with(
          value = paste0(
            "Export Generated: ",
            format(Sys.Date()),
            "\n",
            "https://hmis.abtsites.com/eva/"
          ),
          location = loc_slidenum
        )
    )
  }
  
  # title Slide
  ppt <- add_slide(ppt, layout = "Title Slide", master = "Office Theme") %>%
    ph_with(value = title_slide_title, location = loc_ctrtitle) %>%
    ph_with(value = "Eva Image Export", location = loc_subtitle) %>%
    add_footer()
  
  
  
  if(type == 'exits_comparison'){
    for(summary_slide_title in names(summary_items)) {
      p <- summary_items[[summary_slide_title]]
      if(!is.null(p)) {
        
        s_items <- do.call(block_list, lapply(1:nrow(p), function(i) {
          fpar(
            ftext(paste0(p$Chart[i], ": ", p$Value[i]), fp_normal)
          )
        }))
        
        ppt <- add_slide(ppt, layout = "Title and Content") %>%
          ph_with(value = summary_slide_title, location = loc_title) %>%
          ph_with(
            value = s_items,
            level_list = c(rep(1L, length(s_items))),
            location = loc_body
          ) %>% 
          add_footer()
      }
    }
  } else {
    # Summary
    s_items <- do.call(block_list, lapply(1:nrow(summary_items), function(i) {
      fpar(
        ftext(paste0(summary_items$Chart[i], ": ", summary_items$Value[i]), fp_normal)
      )
    }))
    
    ppt <- add_slide(ppt, layout = "Title and Content") %>%
      ph_with(value = "Summary", location = loc_title) %>%
      ph_with(
        value = s_items,
        level_list = c(rep(1L, length(s_items))),
        location = loc_body
      ) %>% 
      add_footer()
  }
  
  
  # Chart
  for(plot_slide_title in names(plots)) {
    p <- plots[[plot_slide_title]]
    if(!is.null(p)) {
      ppt <- add_slide(ppt, layout = "Title and Content", master = "Office Theme") %>%
        ph_with(value = fpar(ftext(plot_slide_title, fp_title)), location = loc_title) %>%
        ph_with(value = p, location = loc_body) %>%
        add_footer()
    }
  }
  
  # Export the PowerPoint
  return(print(ppt, target = file))
}