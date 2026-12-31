
sys_perf_validations <- list(
  syso = list(
    "demo"   = "syso_chart_validation_comp",
    "flow"   = c("syso_chart_validation_flow", "syso_chart_validation_mbm"),
    "status" = "syso_chart_validation_status"
  ),
  syse = list(
    "type"   = "syse_chart_validation_type",
    "time"   = "syse_chart_validation_time",
    "subpop" = "syse_chart_validation_subpop",
    "phd"    = "syse_chart_validation_phd"
  ),
  unsh = list(
    'dist' = 'unsh_mod_outputs',
    'pit' = 'unsh_mod_outputs',
    'status' = 'unsh_mod_outputs',
    'demog' = 'unsh_mod_outputs'
  )
)

# VALIDATIONS -------------
syse_chart_validation_type <- reactive({
  eval_chart_validity(fnrow(all_filtered_syse()), session = session)
})
syse_chart_validation_time <- reactive({
  eval_chart_validity(fnrow(all_filtered_syse_time()), session = session)
})

syse_chart_validation_subpop <- reactive({
  eval_chart_validity(list(fnrow(subpop()), fnrow(everyone_else())), session = session)
})

syse_chart_validation_phd <- reactive({
  eval_chart_validity(list(fnrow(syse_phd_raw_exits()), fnrow(syse_phd_ph_exits())), session = session)
})


# VALIDATIONS --------------

syso_chart_validation_comp <- reactive({
  eval_chart_validity(fnrow(syso_comp_clean_df()), session = session)
})
syso_chart_validation_status <- reactive({
  eval_chart_validity(fnrow(get_sankey_data_raw()), session = session)
})
syso_chart_validation_flow <- reactive({
  eval_chart_validity(fnrow(get_inflow_outflow_full()), session = session)
})
syso_chart_validation_mbm <- reactive({
  eval_chart_validity(fnunique(
    get_inflow_outflow_monthly()$PersonalID
  ), session = session)
})

syso_chart_validation_mbm_inactive <- reactive({
  eval_chart_validity(fnunique(
    get_inflow_outflow_monthly()[OutflowTypeDetail == "Inactive"]$PersonalID
  ), session = session)
})

syso_chart_validation_mbm_fth <- reactive({
  eval_chart_validity(fnunique(
    get_inflow_outflow_monthly()[InflowTypeDetail == "First-Time Homeless"]$PersonalID
  ), session = session)
})
