
default_filter_labels <- c("hh_type" = "Household Type", 
                           "level_of_detail" = "Level of Detail",
                           "project_type" = "Project Type Group",
                           "age" = "Age", "spec_pops" = "Veteran Status",
                           "methodology_type" = "Race/Ethnicity Methodology Type",
                           "race_ethnicity" = "Race/Ethnicity"
                          )
default_filter_choices <- list(
  "hh_type" = sys_hh_types,
  "level_of_detail" = sys_level_of_detail,
  "project_type" = sys_project_types,
  "age" = sys_age_cats,
  "spec_pops" = sys_spec_pops_people,
  "methodology_type" = sys_methodology_types,
  "race_ethnicity" = sys_race_ethnicity_method1
)

set_filter_labels <- function(hh_type = NULL,
                              level_of_detail = NULL,
                              project_type = NULL,
                              age = NULL,
                              spec_pops = NULL,
                              methodology_type = NULL,
                              race_ethnicity = NULL, ...){
  
  c("hh_type" = ifelse(is.null(hh_type), "Household Type", hh_type),
    "level_of_detail" = ifelse(is.null(level_of_detail), "Level of Detail", level_of_detail),
    "project_type" = ifelse(is.null(project_type), "Project Type Group", project_type),
    "age" = ifelse(is.null(age), "Age", age), 
    "spec_pops" = ifelse(is.null(spec_pops), "Veteran Status", spec_pops),
    "methodology_type" = ifelse(is.null(methodology_type), "Race/Ethnicity Methodology Type", methodology_type),
    "race_ethnicity" = ifelse(is.null(race_ethnicity), "Race/Ethnicity", race_ethnicity),
    ...
  )
}

set_filter_choices <- function(hh_type = sys_hh_types, 
                               level_of_detail = sys_level_of_detail,
                               project_type = sys_project_types,
                               age = sys_age_cats,
                               spec_pops = sys_spec_pops_people,
                               methodology_type = sys_methodology_types,
                               race_ethnicity = sys_race_ethnicity_method1,
                               ...
){
  
  list(
    hh_type = if(is.null(hh_type)){ sys_hh_types} else { hh_type},
    level_of_detail = if(is.null(level_of_detail)){ sys_level_of_detail} else { level_of_detail},
    project_type = if(is.null(project_type)){ sys_project_types} else { project_type},
    age = if(is.null(age)){ sys_age_cats} else { age},
    spec_pops = if(is.null(spec_pops)){ sys_spec_pops_people} else { spec_pops},
    methodology_type = if(is.null(methodology_type)){ sys_methodology_types} else { methodology_type},
    race_ethnicity = if(is.null(race_ethnicity)){ sys_race_ethnicity_method1} else { race_ethnicity},
    ...
  )
  
}
