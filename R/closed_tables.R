

#' Closed Injury characteristics for OTA classification and Schatzker Type injuries
#'
#' @description 
#' This is the closed version of the injury_ankle_plateau_characteristics function; see its documentation
#' for details
#'
#' @param analytic analytic data set that must include treatment_arm, injury_type, injury_classification_ankle_ota, 
#' injury_classification_plat_schatzker, enrolled
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_injury_ankle_plateau_characteristics()
#' }
closed_injury_ankle_plateau_characteristics <- function(analytic){
   
  confirm_stability_of_related_visual('injury_ankle_plateau_characteristics', 'd2eaee9fc5d078169320c5795a7872d4')
  
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c('treatment_arm', 'injury_type', 'injury_classification_ankle_ota', 'injury_classification_plat_schatzker',
                           'enrolled'),
    example_types = c("TreatmentArm", "NamedCategory['ankle' 'plateau']", 
                      "NamedCategory['44B2' '44B3' '44C1' '44C2' '44A2' '44C3' '44B1']",
                      "NamedCategory['Type IV' 'Type I']", "Boolean")) 
  
  df <- analytic %>% 
    select(injury_type, injury_classification_ankle_ota, injury_classification_plat_schatzker, enrolled) %>%  
    filter(enrolled == TRUE)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(treatment_arm == arms[1]) %>% 
    select(injury_type, injury_classification_ankle_ota, injury_classification_plat_schatzker, enrolled) %>%  
    filter(enrolled == TRUE)
  
  df_b <- analytic %>% 
    filter(treatment_arm == arms[2]) %>% 
    select(injury_type, injury_classification_ankle_ota, injury_classification_plat_schatzker, enrolled) %>%  
    filter(enrolled == TRUE)
  
  ota_number <- -1
  schatzer_numbe <- -1
  inner_closed_injury_ankle_plateau_characteristics <- function(df){
    summary_totals <- df %>%
      filter(injury_type == "plateau" & is.na(injury_classification_ankle_ota) | injury_type == "ankle" & is.na(injury_classification_plat_schatzker)) %>%
      group_by(injury_type, injury_classification_ankle_ota, injury_classification_plat_schatzker) %>%
      summarise(Total = n()) %>%
      ungroup() %>% 
      mutate(injury_classification_ankle_ota = ifelse(injury_type == "ankle" & is.na(injury_classification_ankle_ota) & is.na(injury_classification_plat_schatzker), "Missed", injury_classification_ankle_ota)) %>% 
      mutate(injury_classification_plat_schatzker = ifelse(injury_type == "plateau" & is.na(injury_classification_ankle_ota) & is.na(injury_classification_plat_schatzker), "Missed", injury_classification_plat_schatzker)) %>% 
      select(-injury_type) %>% 
      mutate(Name = ifelse(!is.na(injury_classification_ankle_ota), injury_classification_ankle_ota, injury_classification_plat_schatzker)) %>% 
      mutate(Category = ifelse(!is.na(injury_classification_ankle_ota), "O", "T")) %>% 
      select(-injury_classification_ankle_ota, -injury_classification_plat_schatzker)
    
    injury_type_total <- df %>% 
      group_by(injury_type) %>% 
      summarise(Total = n()) %>%
      ungroup() %>% 
      rename(Name = injury_type) %>% 
      mutate(Category = ifelse(Name == "ankle", "A", "P")) 
    
    total_sum <- sum(injury_type_total$Total)
    total_ank <- injury_type_total$Total[injury_type_total$Name=="ankle"]
    total_plat <- injury_type_total$Total[injury_type_total$Name!="ankle"]
    
    summary_table <- bind_rows(injury_type_total, summary_totals) %>% 
      arrange(Category) %>% 
      mutate(Name = ifelse(Name == "ankle", "Number of Ankles", 
                           ifelse(Name == "plateau", "Number of Plateaus", Name))) %>% 
      mutate(Total = format_count_percent(Total, ifelse(Category=="O", 
                                                        total_ank,
                                                        ifelse(Category=="T", 
                                                               total_plat,total_sum)), decimals = 2))
    
    ota_number <<- summary_table %>% 
      filter(Category == "O") %>% 
      nrow()
    
    schatzer_number <<- summary_table %>% 
      filter(Category == "T") %>% 
      nrow()
    
    
    df_table <- summary_table %>% 
      select(-Category)
    
    df_table
  }
  
  table_a <- inner_closed_injury_ankle_plateau_characteristics(df_a)
  table_b <- inner_closed_injury_ankle_plateau_characteristics(df_b)
  table_full <- inner_closed_injury_ankle_plateau_characteristics(df) %>% ungroup() %>% mutate(o=row_number())
  
  df_table <- full_join(full_join(table_a, table_b, by="Name"), 
                        table_full, by="Name") %>%
    arrange(o) %>% 
    select(-o)

  df_table <- df_table %>% 
    mutate_all(~ ifelse(is.na(.), "-", .))

  colnames(df_table) <- c("Name", arms[1], arms[2], "Total")
  
  
  index_vec <- c("OTA Classification"= ota_number + 1, "Tibial Plateau" = schatzer_number + 1)
  
 
  table_raw <- kable(df_table, format = "html", align = 'l', col.names = colnames(df_table)) %>%
    add_indent(c(seq(ota_number) + 1, seq(schatzer_number) + 1 + ota_number + 1)) %>% 
    pack_rows(index = index_vec, label_row_css = "text-align:left") %>% 
    kable_styling("striped", full_width = FALSE, position = "left")

  return(table_raw)
}

#' Closed Injury Characteristics
#'
#' @description Visualizes the certain injury characteristics for study participants study injuries by treatment arm
#' 
#' This is a closed version of injury_characteristics_by_alternate_constructs, request if injury_characteristics_by_alternate_constructs is present in your study. 
#' See injury_characteristics_by_alternate_constructs for more information.
#'
#' @param analytic This is the analytic data set that must include enrolled, treatment_arm, injury_classification_ankle_ao, injury_at_work, injury_in_battle,
#' injury_in_blast, injury_date, injury_mechanism, injury_side, injury_classification_tscherne, injury_type

#' @return html table
#' @export
#'
#' @examples
#' closed_injury_characteristics_by_alternate_constructs("Replace with Analytic Tibble")
#' 
closed_injury_characteristics_by_alternate_constructs <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('enrolled', 'treatment_arm', 'injury_classification_ankle_ao', 
                           'injury_at_work', 'injury_in_battle', 
                           'injury_in_blast', 'injury_date', 'injury_mechanism', 
                           'injury_side', 'injury_classification_tscherne', 'injury_type'), 
    example_types = c('Boolean', 'TreatmentArm', 'Category', 'Boolean', 'Boolean', 
                      "NamedCategory['Yes' 'No' 'Missing']", 'Date', 'Category', 
                      "NamedCategory['Left' 'Right' 'Missing']", 'Category', 
                      "NamedCategory['Blunt' 'Penetrating' 'Missing']"))

  confirm_stability_of_related_visual('injury_characteristics_by_alternate_constructs', '71eb3dd93dc0f79c371af3b918bbd3c2')

  inner_injury_characteristics_by_alternate_constructs <- function(df) {
    total <- sum(df$enrolled)
    type_df <- df %>% 
      mutate(injury_type = replace_na(injury_type, "Missing")) %>% 
      group_by(injury_type) %>% 
      count(injury_type) %>% 
      mutate(percentage = format_count_percent(n, total)) %>% 
      rename(type = injury_type) %>% 
      select(-n) %>% 
      arrange(factor(type, levels = c('Blunt', 'Penetrating', 'Missing')))
    
    work_df <- df %>% 
      mutate(injury_at_work = as.character(injury_at_work)) %>% 
      mutate(injury_at_work = replace_na(injury_at_work, "Missing")) %>% 
      count(injury_at_work) %>% 
      mutate(percentage = format_count_percent(n, total)) %>% 
      rename(type = injury_at_work) %>% 
      select(-n) %>% 
      mutate(type = case_when(
        type == TRUE  ~ "Yes",
        type == FALSE ~ "No",
        type == 'Missing' ~ 'Missing')) %>%  
      arrange(factor(type, levels = c('Yes', 'No', 'Missing')))
    
    battle_df <- df %>% 
      mutate(injury_in_battle = as.character(injury_in_battle)) %>% 
      mutate(injury_in_battle = replace_na(injury_in_battle, "Missing")) %>% 
      group_by(injury_in_battle) %>% 
      count(injury_in_battle) %>% 
      mutate(percentage = format_count_percent(n, total)) %>% 
      rename(type = injury_in_battle) %>% 
      select(-n) %>% 
      mutate(type = case_when(
        type == TRUE  ~ "Yes",
        type == FALSE ~ "No",
        type == 'Missing' ~ 'Missing')) %>% 
      arrange(factor(type, levels = c('Yes', 'No', 'Missing')))
    
    blast_df <- df %>% 
      mutate(injury_in_blast = as.character(injury_in_blast)) %>% 
      mutate(injury_in_blast = replace_na(injury_in_blast, "Missing")) %>% 
      group_by(injury_in_blast) %>% 
      count(injury_in_blast) %>% 
      mutate(percentage = format_count_percent(n, total)) %>% 
      rename(type = injury_in_blast) %>% 
      select(-n) %>% 
      arrange(factor(type, levels = c('Yes', 'No', 'Missing')))
    
    side_df <- df %>% 
      mutate(injury_side = as.character(injury_side)) %>% 
      mutate(injury_side = replace_na(injury_side, "Missing")) %>% 
      group_by(injury_side) %>% 
      count(injury_side) %>% 
      mutate(percentage = format_count_percent(n, total)) %>% 
      rename(type = injury_side) %>% 
      select(-n) %>% 
      arrange(factor(type, levels = c('Left', 'Right', 'Missing')))
    
    tscherne_df <- df %>% 
      mutate(injury_classification_tscherne = as.character(injury_classification_tscherne)) %>% 
      mutate(injury_classification_tscherne = replace_na(injury_classification_tscherne, "Missing")) %>% 
      group_by(injury_classification_tscherne) %>% 
      count(injury_classification_tscherne) %>% 
      mutate(percentage = format_count_percent(n, total)) %>% 
      rename(type = injury_classification_tscherne) %>% 
      select(-n)
    
    ao_df <- df %>% 
      mutate(injury_classification_ankle_ao = as.character(injury_classification_ankle_ao)) %>% 
      mutate(injury_classification_ankle_ao = replace_na(injury_classification_ankle_ao, "Missing")) %>% 
      group_by(injury_classification_ankle_ao) %>% 
      count(injury_classification_ankle_ao) %>% 
      mutate(percentage = format_count_percent(n, total)) %>% 
      rename(type = injury_classification_ankle_ao) %>% 
      select(-n)
    
    df_final <- bind_rows('Type of Injury' = type_df, 'Work Related Injury' = work_df, 'Battlefield Injury' = battle_df, 
                          'Blast Injury' = blast_df, 'Side of Study Injury' = side_df, 
                          'Tscherne Classification' = tscherne_df, 'AO Classification' = ao_df, .id = "section") %>% 
      ungroup()
    
    df_final
  }
  
  df <- analytic %>%
    filter(enrolled) %>%
    select(enrolled, treatment_arm, injury_classification_ankle_ao, injury_at_work, injury_in_battle,
           injury_in_blast, injury_date, injury_mechanism, injury_side, injury_classification_tscherne, injury_type)
  
  total <- sum(df$enrolled)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1])
  df_b <- df %>% filter(treatment_arm == arms[2])
  
  df_final_a <- inner_injury_characteristics_by_alternate_constructs(df_a)
  df_final_b <- inner_injury_characteristics_by_alternate_constructs(df_b)
  df_final_full <- inner_injury_characteristics_by_alternate_constructs(df)
  
  # The overall column has every row, so an arm with nobody in a row shows 0 (0%)
  df_table <- df_final_full %>%
    left_join(df_final_a, by = c("section", "type"), suffix = c("", "_a")) %>%
    left_join(df_final_b, by = c("section", "type"), suffix = c("", "_b")) %>%
    select(section, type, percentage_a, percentage_b, percentage) %>% 
    mutate_all(replace_na, "0 (0%)")
  
  cnames <- c(' ', paste0(arms[1], ' (n=', sum(df_a$enrolled), ')'),
              paste0(arms[2], ' (n=', sum(df_b$enrolled), ')'),
              paste0('Overall (n=', total, ')'))
  
  vis <- kable(df_table %>% select(-section), format="html", align='l',  col.names = cnames) %>%
    pack_rows(index = table(factor(df_table$section, levels = unique(df_table$section))), 
              label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = F, position="left")
  
  return(vis)
}


#' Closed Baseline Characteristics Percent 
#'
#' @description This function visualizes the categorical percentages of baseline characteristics sex, age, race, education, and military.
#' 
#' NOTE: This is a closed version of baseline_characteristics_percent, request if baseline_characteristics_percent is present in your study. 
#' See baseline_characteristics_percent for more information.
#'
#' @param analytic This is the analytic data set that must include treatment_arm enrolled, age, age_group
#' @param sex is a meta construct that is required that defaults to "sex"
#' @param race is a meta construct that is required that defaults to "race_ethnicity"
#' @param education is a meta construct that is required that defaults to "education_level"
#' @param military is a meta construct that is required that defaults to "military_status"
#' @param sex_levels sets default values and orders for sex meta construct
#' @param race_levels sets default values and orders for race meta construct
#' @param education_levels sets default values and orders for education meta construct
#' @param military_levels sets default values and orders for military meta construct
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_baseline_characteristics_percent("Replace with Analytic Tibble")
#' 
closed_baseline_characteristics_percent <- function(analytic, sex="sex", race="ethnicity_race", education="education_level", military="military_status",
                                                       sex_levels=c("Female","Male", "Missing"), 
                                                       race_levels=c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic", "Other", "Missing"), 
                                                       education_levels=c("Less than High School", "GED or High School Diploma", "More than High School", "Refused / Don't know", "Missing"), 
                                                       military_levels=c("Active Military", "Active Reserves", "Not Active Duty","Missing")){
  
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("sex", "ethnicity_race", "education_level", "age", "age_group",
                           "enrolled", "military_status", "treatment_arm"),
    example_types = c("NamedCategory['Female' 'Male' 'Missing']", "NamedCategory['Non-Hispanic White' 'Non-Hispanic Black' 'Hispanic' 'Other' 'Missing']",
                      "NamedCategory['Less than High School' 'GED or High School Diploma' 'More than High School' 'Refused / Don't know' 'Missing']",
                      "Number", "Category", "Boolean", "NamedCategory['Active Military' 'Active Reserves' 'Not Active Duty' 'Missing']",
                      "TreatmentArm")) 
  
  confirm_stability_of_related_visual("baseline_characteristics_percent", "7297d429b29f80b9dbb315fbf9d53bc2")
  
  sex_df <- tibble()
  age_df <- tibble()
  age_group_df <- tibble()
  race_df <- tibble()
  education_df <- tibble()
  military_df <- tibble()
  
  
  inner_baseline_characteristics_percent <- function(inner_analytic){
    constructs <- c(sex, race, education, military)
    
    sex_default <- tibble(type=sex_levels)
    race_default <- tibble(type=race_levels)
    education_default <- tibble(type=education_levels)
    military_default <- tibble(type=military_levels)
    
    
    df <- inner_analytic %>% 
      select(enrolled, age_group, age, all_of(constructs)) %>% 
      filter(enrolled) %>% 
      rename(sex = !!sym(sex)) %>% 
      rename(race = !!sym(race)) %>% 
      rename(education = !!sym(education)) %>% 
      rename(military = !!sym(military)) %>% 
      mutate(age = as.numeric(age))
    
    total <- sum(df$enrolled)
    
    sex_df <<- df %>% 
      mutate(sex = replace_na(sex, "Missing")) %>% 
      group_by(sex) %>% 
      count(sex) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = sex) %>% 
      full_join(sex_default) %>% 
      mutate(order = factor(type, sex_levels)) %>% 
      arrange(order) %>% 
      select(-order) %>% 
      mutate(Category = 'Sex')
    
    age_df <<- df %>% 
      summarize(type = 'Mean (SD)', percentage = format_mean_sd(age)) %>%
      mutate(percentage = ifelse(percentage == 'NaN (NA)', NA, percentage))
    
    age_group_df <<- df %>% 
      mutate(age_group = replace_na(age_group, "Missing")) %>% 
      group_by(age_group) %>% 
      count(age_group) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = age_group)%>% 
      mutate(Category = 'Age')
    
    education_df <<- df %>% 
      mutate(education = replace_na(education, "Missing")) %>% 
      group_by(education) %>% 
      count(education) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = education) %>% 
      full_join(education_default) %>% 
      mutate(order = factor(type, education_levels)) %>% 
      arrange(order) %>% 
      select(-order)%>% 
      mutate(Category = 'Education')
    
    race_df <<- df %>% 
      mutate(race = replace_na(race, "Missing")) %>% 
      group_by(race) %>% 
      count(race) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = race) %>% 
      full_join(race_default) %>% 
      mutate(order = factor(type, race_levels)) %>% 
      arrange(order) %>% 
      select(-order)%>% 
      mutate(Category = 'Race')
    
    military_df <<- df %>%
      mutate(military = ifelse(is.na(military), "Missing", military)) %>%
      group_by(military) %>%
      count(military) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = military) %>% 
      full_join(military_default) %>% 
      mutate(order = factor(type, military_levels)) %>% 
      arrange(order) %>% 
      select(-order)%>% 
      mutate(Category = 'Military')
    
    df_final <- rbind(sex_df, age_df, age_group_df, race_df, education_df, military_df) %>% 
      mutate(percentage = as.character(percentage)) %>%
      mutate(percentage = replace_na(percentage, "0 (0%)"))
    df_final
  }
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% filter(treatment_arm == arms[1])
  df_b <- analytic %>% filter(treatment_arm == arms[2])
  
  output_a <- inner_baseline_characteristics_percent(df_a) %>% mutate(percentage = replace_na(percentage, "NA")) 
  output_b <- inner_baseline_characteristics_percent(df_b) %>% mutate(percentage = replace_na(percentage, "NA"))
  output_total <- inner_baseline_characteristics_percent(analytic) %>% mutate(percentage = replace_na(percentage, "NA")) %>% ungroup() %>% mutate(o=row_number())
  
  full_output <- full_join(output_a, output_b, by = c('Category', 'type'))
  
  full_output <- full_join(full_output, output_total, by = c('Category', 'type')) %>% 
    mutate_all(replace_na, "0 (0%)") %>% 
    select(-Category) %>% 
    arrange(o) %>% 
    select(-o)
  
  colnames(full_output) <- c(" ", paste0(arms[1], " (n=",nrow(df_a %>% filter(enrolled)),")"), paste0(arms[2], " (n=",nrow(df_b %>% filter(enrolled)),")"), paste0("Total (n=",nrow(df_a %>% filter(enrolled))+nrow(df_b %>% filter(enrolled)),")"))
  
  vis <- kable(full_output, format="html", align='l') %>%
    pack_rows(index = c('Sex' = nrow(sex_df), 'Age' = (nrow(age_df) + nrow(age_group_df)), 'Race' = nrow(race_df), 
                        'Education' = nrow(education_df), 'Military' = nrow(military_df)), label_row_css = "text-align:left") %>% 
    kable_styling("striped", full_width = F, position="left") 
  
  return(vis) 
} 


#' Closed baseline characteristics percent (no military status)
#'
#' @description 
#' This is the closed version of the baseline_characteristics_percent visualization; see its documentation
#' for details.
#'
#' @param analytic analytic dataset that must include enrolled, age, age_group, treatment_arm and all 
#' the constructs specified in the following construct name parameters
#' @param sex name of the construct of the sex characteristic, defaults to "sex"
#' @param race name of the construct of the race characteristic, defaults to "ethnicity_race"
#' @param education name of the construct of the education characteristic, defaults to "education_level"
#' @param sex_levels default values and orders for sex characteristic
#' @param race_levels default values and orders for race characteristic
#' @param education_levels default values and orders for education characteristic
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_baseline_characteristics_percent_nm("Replace with Analytic Tibble")
#' closed_baseline_characteristics_percent_nm("Replace with Analytic Tibble", 
#'   race_levels=c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic", "Asian / Pacific Islander", "Other", "Missing"))
#' closed_baseline_characteristics_percent_nm("Replace with Analytic Tibble", 
#'   sex_levels=c("Male","Female", "Missing"))
#' 
closed_baseline_characteristics_percent_nm <- function(analytic, sex="sex", race="ethnicity_race", education="education_level",
                                                       sex_levels=c("Female","Male", "Missing"), 
                                                       race_levels=c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic", "Other", "Missing"), 
                                                       education_levels=c("Less than High School", "GED or High School Diploma", "More than High School", 
                                                                          "Refused / Don't know", "Missing")){
  
  confirm_stability_of_related_visual("baseline_characteristics_percent_nm", "8668d640e7765195b2c67b56693783d2")
  
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("sex", "ethnicity_race", "education_level", "age", "age_group",
                           "enrolled", 'treatment_arm'),
    example_types = c("NamedCategory['Female' 'Male' 'Missing']", "NamedCategory['Non-Hispanic White' 'Non-Hispanic Black' 'Hispanic' 'Other' 'Missing']",
                      "NamedCategory['Less than High School' 'GED or High School Diploma' 'More than High School' 'Refused / Don't know' 'Missing']",
                      "Number-U100", "Category-U5", "Boolean", 'TreatmentArm')) 
  
  inner_baseline_characteristics_percent_nm <- function(inner_analytic){
    constructs <- c(sex, race, education)
    
    sex_default <- tibble(type=sex_levels)
    race_default <- tibble(type=race_levels)
    education_default <- tibble(type=education_levels)
    
    df <- inner_analytic %>% 
      select(enrolled, age_group, age, all_of(constructs)) %>% 
      filter(enrolled) %>% 
      rename(sex = !!sym(sex)) %>% 
      rename(race = !!sym(race)) %>% 
      rename(education = !!sym(education)) %>% 
      mutate(age = as.numeric(age))
    
    total <- sum(df$enrolled)
    
    sex_df <- df %>% 
      mutate(sex = replace_na(sex, "Missing")) %>% 
      group_by(sex) %>% 
      count(sex) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = sex) %>% 
      full_join(sex_default) %>% 
      mutate(order = factor(type, sex_levels)) %>% 
      arrange(order) %>% 
      select(-order) %>% 
      mutate(Category = 'sex')
    
    age_df <<- df %>% 
      summarize( type = 'Mean (SD)', percentage = format_mean_sd(age))%>% 
      mutate(Category = 'age')
    
    age_group_df <<- df %>% 
      mutate(age_group = replace_na(age_group, "Missing")) %>% 
      group_by(age_group) %>% 
      count(age_group) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = age_group)%>% 
      mutate(Category = 'age')
    
    education_df <<- df %>% 
      mutate(education = replace_na(education, "Missing")) %>% 
      group_by(education) %>% 
      count(education) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = education) %>% 
      full_join(education_default) %>% 
      mutate(order = factor(type, education_levels)) %>% 
      arrange(order) %>% 
      select(-order)%>% 
      mutate(Category = 'education')
    
    race_df <<- df %>% 
      mutate(race = replace_na(race, "Missing")) %>% 
      group_by(race) %>% 
      count(race) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, total)) %>% 
      select(-number) %>% 
      rename(type = race) %>% 
      full_join(race_default) %>% 
      mutate(order = factor(type, race_levels)) %>% 
      arrange(order) %>% 
      select(-order)%>% 
      mutate(Category = 'race')
    
    
    df_final <- rbind(sex_df, age_df, age_group_df, race_df, education_df) %>% 
      mutate_all(replace_na, "0 (0%)") %>% 
      ungroup()
    df_final
  }
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% filter(treatment_arm == arms[1])
  df_b <- analytic %>% filter(treatment_arm == arms[2])
  
  output_a <- inner_baseline_characteristics_percent_nm(df_a) %>% mutate(percentage = replace_na(percentage, "NA")) 
  output_b <- inner_baseline_characteristics_percent_nm(df_b) %>% mutate(percentage = replace_na(percentage, "NA"))
  output_total <- inner_baseline_characteristics_percent_nm(analytic) %>% mutate(percentage = replace_na(percentage, "NA")) %>% ungroup() %>% mutate(o=row_number())
  
  
  full_output <- full_join(output_a, output_b, by = c('Category', 'type'))
  
  
  full_output <- full_join(full_output, output_total, by = c('Category', 'type')) %>% 
    reorder_rows(list(Category = c('sex', 'age', 'race', 'education'))) %>% 
    mutate_all(replace_na, "0 (0%)") %>% 
    select(-Category) %>% 
    arrange(o) %>% 
    select(-o)
  
  colnames(full_output) <- c(" ", paste0(arms[1], " (n=",nrow(df_a %>% filter(enrolled)),")"), paste0(arms[2], " (n=",nrow(df_b %>% filter(enrolled)),")"), paste0("Total (n=",nrow(df_a %>% filter(enrolled))+nrow(df_b %>% filter(enrolled)),")"))
  
  category_counts <- output_total %>%
    count(`Category`) %>%
    pull(n, name = `Category`)
  
  vis <- kable(full_output, format = "html", align = 'l') %>%
    pack_rows(
      index = c(
        'Sex' = as.numeric(category_counts['sex']), 
        'Age' = as.numeric(category_counts['age']), 
        'Race' = as.numeric(category_counts['race']), 
        'Education' = as.numeric(category_counts['education'])
      ),
      label_row_css = "text-align:left"
    ) %>%
    kable_styling("striped", full_width = F, position = "left")
  
  return(vis) 
} 


#' Closed Baseline Characteristics Percent Plus Insurance
#'
#' @description This function visualizes the categorical percentages of baseline characteristics sex, age, race, education, military, and insurance.
#' Every categorical characteristic always shows a "Missing" row, including the age_group characteristic,
#' whose "Missing" row is always ordered last.
#'
#' NOTE: This is a closed version of baseline_characteristics_percent_plus, request if baseline_characteristics_percent_plus is present in your study.
#' See baseline_characteristics_percent_plus for more information.
#'
#' @param analytic This is the analytic data set that must include treatment_arm enrolled, age, age_group
#' @param sex is a meta construct that is required that defaults to "sex"
#' @param race is a meta construct that is required that defaults to "ethnicity_race"
#' @param education is a meta construct that is required that defaults to "education_level"
#' @param military is a meta construct that is required that defaults to "military_status"
#' @param insurance is a meta construct that is required that defaults to "insurance"
#' @param sex_levels sets default values and orders for sex meta construct
#' @param race_levels sets default values and orders for race meta construct
#' @param education_levels sets default values and orders for education meta construct
#' @param military_levels sets default values and orders for military meta construct
#' @param insurance_levels sets default values and orders for insurance meta construct
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_baseline_characteristics_percent_plus("Replace with Analytic Tibble")
#'
closed_baseline_characteristics_percent_plus <- function(analytic, sex="sex", race="ethnicity_race", education="education_level", military="military_status", insurance="insurance",
                                                         sex_levels=c("Female","Male", "Missing"),
                                                         race_levels=c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic", "Other", "Missing"),
                                                         education_levels=c("Less than High School", "GED or High School Diploma", "More than High School", "Refused / Don't know", "Missing"),
                                                         military_levels=c("Active Military", "Active Reserves", "Not Active Duty","Missing"),
                                                         insurance_levels=c("Yes", "No", "Missing")){

  confirm_stability_of_related_visual("baseline_characteristics_percent_plus", "fa88e687a09cf18a20534ce4392557e0")

  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("sex", "ethnicity_race", "education_level", "insurance", "age", "age_group",
                           "enrolled", "military_status", "treatment_arm"),
    example_types = c("NamedCategory['Female' 'Male' 'Missing']", "NamedCategory['Non-Hispanic White' 'Non-Hispanic Black' 'Hispanic' 'Other' 'Missing']",
                      "NamedCategory['Less than High School' 'GED or High School Diploma' 'More than High School' 'Refused / Don't know' 'Missing']",
                      "NamedCategory['Yes' 'No' 'Missing']", "Number", "Category", "Boolean",
                      "NamedCategory['Active Military' 'Active Reserves' 'Not Active Duty' 'Missing']",
                      "TreatmentArm"))

  # A logical insurance construct renders as TRUE/FALSE, which is not a
  # publication label; map it to the Yes/No levels the table expects.
  if (is.logical(analytic[[insurance]])) {
    analytic[[insurance]] <- ifelse(is.na(analytic[[insurance]]), NA_character_,
                                    ifelse(analytic[[insurance]], "Yes", "No"))
  }

  sex_df <- tibble()
  age_df <- tibble()
  age_group_df <- tibble()
  race_df <- tibble()
  education_df <- tibble()
  military_df <- tibble()
  insurance_df <- tibble()


  inner_baseline_characteristics_percent_plus <- function(inner_analytic){
    constructs <- c(sex, race, education, military, insurance)

    sex_default <- tibble(type=sex_levels)
    race_default <- tibble(type=race_levels)
    education_default <- tibble(type=education_levels)
    military_default <- tibble(type=military_levels)
    insurance_default <- tibble(type=insurance_levels)
    age_group_default <- tibble(type="Missing")


    df <- inner_analytic %>%
      select(enrolled, age_group, age, all_of(constructs)) %>%
      filter(enrolled) %>%
      rename(sex = !!sym(sex)) %>%
      rename(race = !!sym(race)) %>%
      rename(education = !!sym(education)) %>%
      rename(military = !!sym(military)) %>%
      rename(insurance = !!sym(insurance)) %>%
      mutate(age = as.numeric(age))

    total <- sum(df$enrolled)

    sex_df <<- df %>%
      mutate(sex = replace_na(sex, "Missing")) %>%
      group_by(sex) %>%
      count(sex) %>%
      rename(number = n) %>%
      mutate(percentage = format_count_percent(number, total)) %>%
      select(-number) %>%
      rename(type = sex) %>%
      full_join(sex_default) %>%
      mutate(order = factor(type, sex_levels)) %>%
      arrange(order) %>%
      select(-order) %>%
      mutate(Category = 'Sex')

    age_df <<- df %>%
      summarize(type = 'Mean (SD)', percentage = format_mean_sd(age)) %>%
      mutate(percentage = ifelse(percentage == 'NaN (NA)', NA, percentage)) %>%
      mutate(Category = 'Age')

    age_group_df <<- df %>%
      mutate(age_group = replace_na(age_group, "Missing")) %>%
      group_by(age_group) %>%
      count(age_group) %>%
      rename(number = n) %>%
      mutate(percentage = format_count_percent(number, total)) %>%
      select(-number) %>%
      rename(type = age_group) %>%
      full_join(age_group_default) %>%
      mutate(order = type == "Missing") %>%
      arrange(order) %>%
      select(-order) %>%
      mutate(Category = 'Age')

    education_df <<- df %>%
      mutate(education = replace_na(education, "Missing")) %>%
      group_by(education) %>%
      count(education) %>%
      rename(number = n) %>%
      mutate(percentage = format_count_percent(number, total)) %>%
      select(-number) %>%
      rename(type = education) %>%
      full_join(education_default) %>%
      mutate(order = factor(type, education_levels)) %>%
      arrange(order) %>%
      select(-order) %>%
      mutate(Category = 'Education')

    race_df <<- df %>%
      mutate(race = replace_na(race, "Missing")) %>%
      group_by(race) %>%
      count(race) %>%
      rename(number = n) %>%
      mutate(percentage = format_count_percent(number, total)) %>%
      select(-number) %>%
      rename(type = race) %>%
      full_join(race_default) %>%
      mutate(order = factor(type, race_levels)) %>%
      arrange(order) %>%
      select(-order) %>%
      mutate(Category = 'Race')

    military_df <<- df %>%
      mutate(military = ifelse(is.na(military), "Missing", military)) %>%
      group_by(military) %>%
      count(military) %>%
      rename(number = n) %>%
      mutate(percentage = format_count_percent(number, total)) %>%
      select(-number) %>%
      rename(type = military) %>%
      full_join(military_default) %>%
      mutate(order = factor(type, military_levels)) %>%
      arrange(order) %>%
      select(-order) %>%
      mutate(Category = 'Military')

    insurance_df <<- df %>%
      mutate(insurance = replace_na(insurance, "Missing")) %>%
      group_by(insurance) %>%
      count(insurance) %>%
      rename(number = n) %>%
      mutate(percentage = format_count_percent(number, total)) %>%
      select(-number) %>%
      rename(type = insurance) %>%
      full_join(insurance_default) %>%
      mutate(order = factor(type, insurance_levels)) %>%
      arrange(order) %>%
      select(-order) %>%
      mutate(Category = 'Insurance')

    df_final <- rbind(sex_df, age_df, age_group_df, race_df, education_df, military_df, insurance_df) %>%
      mutate(percentage = as.character(percentage)) %>%
      mutate(percentage = replace_na(percentage, "0 (0%)"))
    df_final
  }

  # The two arm labels come from treatment_arm (sorted). With only one arm, a
  # fake arm is added and its column is filled with "." at the end.
  arm_info <- closed_arms_with_fake(analytic$treatment_arm)
  arms <- arm_info$arms
  fake_arm_added <- arm_info$fake_arm_added
  fake_arm <- arm_info$fake_arm

  df_a <- analytic %>% filter(treatment_arm == arms[1])
  df_b <- analytic %>% filter(treatment_arm == arms[2])

  # The fake arm has no one to count, so it takes the Total rows; its column is
  # filled with "." below. The Total runs last so the section row counts are its own.
  arm_output <- function(df, arm) {
    if (fake_arm_added && arm == fake_arm) return(NULL)
    inner_baseline_characteristics_percent_plus(df) %>% mutate(percentage = replace_na(percentage, "NA"))
  }
  output_a <- arm_output(df_a, arms[1])
  output_b <- arm_output(df_b, arms[2])
  output_total <- inner_baseline_characteristics_percent_plus(analytic) %>% mutate(percentage = replace_na(percentage, "NA")) %>% ungroup() %>% mutate(o=row_number())
  if (is.null(output_a)) output_a <- output_total %>% select(-o)
  if (is.null(output_b)) output_b <- output_total %>% select(-o)

  full_output <- full_join(output_a, output_b, by = c('Category', 'type'))

  full_output <- full_join(full_output, output_total, by = c('Category', 'type')) %>%
    mutate_all(replace_na, "0 (0%)") %>%
    select(-Category) %>%
    arrange(o) %>%
    select(-o)

  colnames(full_output) <- c(" ", paste0(arms[1], " (n=",nrow(df_a %>% filter(enrolled)),")"), paste0(arms[2], " (n=",nrow(df_b %>% filter(enrolled)),")"), paste0("Total (n=",nrow(df_a %>% filter(enrolled))+nrow(df_b %>% filter(enrolled)),")"))

  if (fake_arm_added) {
    full_output[[match(fake_arm, arms) + 1]] <- "."
  }

  vis <- kable(full_output, format="html", align='l') %>%
    pack_rows(index = c('Sex' = nrow(sex_df), 'Age' = (nrow(age_df) + nrow(age_group_df)), 'Race/Ethnicity' = nrow(race_df),
                        'Education' = nrow(education_df), 'Military' = nrow(military_df), 'Insurance' = nrow(insurance_df)), label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = F, position="left")

  return(vis)
}


#' Closed Number of Discontinued Participants, SAEs, and Protocol Deviations by type
#'
#' @description 
#' This is the closed version of the not_complete_sae_deviation_by_type function; see its documentation
#' for details.
#'
#' @param analytic analytic data set that must include enrolled, not_expected_reason, not_completed_reason,
#' protocol_deviation_screen_consent, protocol_deviation_procedural, protocol_deviation_administrative, 
#' sae_count, treatment_arm
#' @param include_ae boolean to include adverse events in the table, defaults to FALSE
#' @param factors dynamic argument to set a custom order in the final visualization, accepted names are 
#' not_completed, not_espected, deviation_a, deviation_p, deviation_sc and the values are character vectors
#' of final strings in desired order.
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_not_complete_sae_deviation_by_type("Replace with Analytic Tibble")
#' 
closed_not_complete_sae_deviation_by_type <- function(analytic, include_ae=FALSE, factors=list()){
  confirm_stability_of_related_visual('not_complete_sae_deviation_by_type', '975d46816dd957ecaf02a9e6ba016177')
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("enrolled", "not_expected_reason", "not_completed_reason",
                           "protocol_deviation_screen_consent", "protocol_deviation_procedural",
                           "protocol_deviation_administrative", "sae_count", "treatment_arm",
                           "not_completed", "consented", "ae_count"), 
    example_types = c("Boolean", "Category", "Category-U3", "Category-U2", "Category-U3",
                      "Category-U3", "Number-U5", "TreatmentArm", "Boolean", "Boolean", "Boolean"))
  
  n_act <- NA
  n_disc <- NA
  n_dsc <- NA
  n_dp <- NA
  n_da <- NA
  
  df_full <- analytic
  
  # The two arm labels come from treatment_arm (sorted). With only one arm, a
  # fake arm is added and its column is filled with "." at the end.
  arm_info <- closed_arms_with_fake(analytic$treatment_arm)
  arms <- arm_info$arms
  fake_arm_added <- arm_info$fake_arm_added
  fake_arm <- arm_info$fake_arm

  df_a <- analytic  %>%
    filter(treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(treatment_arm == arms[2])
  

  inner_closed_not_complete_sae_deviation_by_type <- function(inner_analytic, group){

    total <- sum(inner_analytic$enrolled, na.rm=T)
    not_completed_df <- inner_analytic %>% 
      select(enrolled, not_completed_reason, not_completed) %>% 
      mutate(not_completed_reason = ifelse(not_completed, not_completed_reason, NA)) %>% 
      select(-not_completed) %>% 
      filter(enrolled == TRUE) %>% 
      count(not_completed_reason) %>%
      rename(type = not_completed_reason) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = as.character(type)) %>% 
      mutate(cat_order=1)
    not_completed_df_tot <- tibble(type = "Not Completed", n = sum(not_completed_df$n), cat_order=2)
    
    # --- Not Expected
    not_expected_df <- inner_analytic %>% 
      select(enrolled, not_expected_reason) %>% 
      filter(enrolled == TRUE) %>% 
      count(not_expected_reason) %>%
      rename(type = not_expected_reason) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = as.character(type)) %>% 
      mutate(cat_order=3)
    not_expected_df_tot <- tibble(type = "Not Expected", n = sum(not_expected_df$n), cat_order=4)
    
    total_saes <- sum(as.numeric(analytic$sae_count[analytic$enrolled == TRUE]), na.rm = TRUE)
    sae_label <- paste("Unique participants with SAEs (of", total_saes, "total SAEs):")
    
    # --- SAE
    sae_df <- inner_analytic %>% 
      select(study_id, enrolled, sae_count) %>% 
      filter(enrolled & as.numeric(sae_count) > 0) %>% 
      mutate(sae_count = sae_label) %>% 
      count(sae_count) %>%
      rename(type = sae_count) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = as.character(type)) %>% 
      mutate(cat_order=5)
    if (nrow(sae_df) == 0) sae_df <- tibble(type = sae_label, n = 0, cat_order=5)
    
    # --- AE (optional)
    if (include_ae) {
      ae_df <- inner_analytic %>% 
        select(study_id, enrolled, ae_count) %>% 
        filter(enrolled & as.numeric(ae_count) > 0) %>% 
        mutate(ae_count = "AE") %>% 
        count(ae_count) %>% 
        rename(type = ae_count) %>% 
        filter(!is.na(type)) %>% 
        mutate(type = as.character(type)) %>% 
        mutate(cat_order=7)
      if (nrow(ae_df) == 0) ae_df <- tibble(type = "AE", n = 0, cat_order=7)
    }
    
    # --- Consented count “separator” row
    consented <- sum(inner_analytic$consented, na.rm = TRUE)
    consented_df <- tibble(type = " ", n = paste0("n=", consented, ' <sub>(Consented)</sub>'), cat_order=9)
    
    # --- Deviations (Screen & Consent)
    deviation_sc_df <- inner_analytic %>% 
      select(study_id, consented, protocol_deviation_screen_consent) %>% 
      separate_rows(protocol_deviation_screen_consent, sep = ";") %>% 
      filter(consented == TRUE) %>% 
      count(protocol_deviation_screen_consent) %>%
      rename(type = protocol_deviation_screen_consent) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = as.character(type)) %>% 
      mutate(cat_order=11)
    
    # --- Deviations (Procedural)
    deviation_p_df <- inner_analytic %>% 
      select(study_id, consented, protocol_deviation_procedural) %>% 
      separate_rows(protocol_deviation_procedural, sep = ";") %>% 
      filter(consented == TRUE) %>% 
      count(protocol_deviation_procedural) %>%
      rename(type = protocol_deviation_procedural) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = as.character(type)) %>% 
      mutate(cat_order=13)
    
    # --- Deviations (Administrative/Other)
    deviation_a_df <- inner_analytic %>% 
      select(study_id, consented, protocol_deviation_administrative) %>% 
      separate_rows(protocol_deviation_administrative, sep = ";") %>%
      filter(consented == TRUE) %>% 
      mutate(protocol_deviation_administrative = ifelse(grepl("^Other:", protocol_deviation_administrative), 
                                                              "Other", protocol_deviation_administrative)) %>% 
      count(protocol_deviation_administrative) %>%
      rename(type = protocol_deviation_administrative) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = stringr::str_replace(type, "Other: .+", "Other")) %>% 
      mutate(type = as.character(type)) %>% 
      mutate(cat_order=15)
    
    # --- Section totals for deviations
    deviation_sc_tot <- tibble::tibble(type = "Screen and Consent",     n = sum(deviation_sc_df$n), cat_order=16)
    deviation_p_tot  <- tibble::tibble(type = "Procedural",             n = sum(deviation_p_df$n), cat_order=17)
    deviation_a_tot  <- tibble::tibble(type = "Administrative/Other",   n = sum(deviation_a_df$n), cat_order=18)
    deviation_df_tot <- tibble::tibble(type = "Protocol Deviations",    n = sum(deviation_sc_df$n) + sum(deviation_p_df$n) + sum(deviation_a_df$n), cat_order=19)
    
    if (!is_empty(factors)) {
      names <- names(factors)
      
      if ('not_completed' %in% names) {
        not_completed_df <- not_completed_df %>%
          arrange(factor(type, levels = factors[['not_completed']]))
      }
      if ('not_expected' %in% names) {
        not_expected_df <- not_expected_df %>%
          arrange(factor(type, levels = factors[['not_expected']]))
      }
      if ('deviation_sc' %in% names) {
        deviation_sc_df <- deviation_sc_df %>%
          arrange(factor(type, levels = factors[['deviation_sc']]))
      }
      if ('deviation_p' %in% names) {
        deviation_p_df <- deviation_p_df %>%
          arrange(factor(type, levels = factors[['deviation_p']]))
      }
      if ('deviation_a' %in% names) {
        deviation_a_df <- deviation_a_df %>%
          arrange(factor(type, levels = factors[['deviation_a']]))
      }
    }
    
    # --- Assemble final table pieces
    if (include_ae) {
      df_final_top <- rbind(
        not_completed_df_tot, not_completed_df,
        not_expected_df_tot,  not_expected_df,
        sae_df, ae_df,
        consented_df
      ) %>% mutate(n = ifelse(type == " ", n, format_count_percent(n, total, decimals = 0)))
    } else {
      df_final_top <- rbind(
        not_completed_df_tot, not_completed_df,
        not_expected_df_tot,  not_expected_df,
        sae_df,
        consented_df
      ) %>% mutate(n = ifelse(type == " ", n, format_count_percent(n, total, decimals = 0)))
    }
    
    df_final_bottom <- rbind(
      deviation_df_tot,
      deviation_sc_tot, deviation_sc_df,
      deviation_p_tot,  deviation_p_df,
      deviation_a_tot,  deviation_a_df
    ) %>% mutate(n = case_when(
      type == " " ~ as.character(n), 
      type == "Protocol Deviations" ~ as.character(n), 
      TRUE ~ format_count_percent(n, deviation_df_tot$n, decimals = 0)))
    
    df_final <- rbind(df_final_top, df_final_bottom)
    
    # --- Child counts (already robust if any section is empty)
    n_act <<- if (exists("not_completed_df")) nrow(not_completed_df) else 0
    n_disc <<- if (exists("not_expected_df")) nrow(not_expected_df) else 0
    n_dsc <<- if (exists("deviation_sc_df")) nrow(deviation_sc_df) else 0
    n_dp  <<- if (exists("deviation_p_df"))  nrow(deviation_p_df) else 0
    n_da  <<- if (exists("deviation_a_df"))  nrow(deviation_a_df) else 0
    
    df_final
  }
  
  table_a <- inner_closed_not_complete_sae_deviation_by_type(df_a, arms[1]) %>% rename(n_a = n)
  table_b <- inner_closed_not_complete_sae_deviation_by_type(df_b, arms[2]) %>% rename(n_b = n)
  table_full <- inner_closed_not_complete_sae_deviation_by_type(df_full, 'Total') %>% rename(n_total = n)
  table_full <- table_full %>% 
    mutate(o = seq(nrow(table_full)))
  
  # Join on (cat_order, type): type alone is not unique - "Other" can appear as a
  # not-completed reason, an administrative deviation, and a free-text deviation,
  # and joining on type alone pairs every such row with every other one across
  # sections (a many-to-many explosion that also drags deviation-denominator
  # percentages into the wrong section). cat_order identifies the section, and
  # within a section every label is unique because the inner tables are count()
  # outputs. Display order comes from table_full's row order (o), which covers
  # every joined key because the full population is a superset of both arms; an
  # arm missing a row gets its columns filled as 0 (0%).
  df_final <- full_join(full_join(table_a, table_b, by = c("cat_order", "type")),
                        table_full, by = c("cat_order", "type")) %>% 
    arrange(o) %>% 
    select(-o) %>% 
    mutate(across(c(n_a, n_b, n_total), ~ replace_na(., "0 (0%)"))) %>%
    mutate(type = if_else(str_detect(type, "^Other"), "Other", type))
  
  total_saes <- sum(as.numeric(analytic$sae_count[analytic$enrolled == TRUE]), na.rm = TRUE)
  sae_label <- paste("Unique participants with SAEs (of", total_saes, "total SAEs):")
  
  # =========================
  # Robust styling by labels:
  # =========================
  parents <- c(
    "Not Completed",
    "Not Expected",
    sae_label,
    if (include_ae) "AE",
    " ",                       # "n=... (Consented)" separator
    "Protocol Deviations",
    "Screen and Consent",
    "Procedural",
    "Administrative/Other"
  )
  
  # indent every non-parent row (i.e., children under each section)
  indent_idx <- which(!(df_final$type %in% parents))
  second_indent_idx <- which(df_final$cat_order > 9 & df_final$cat_order <19)

  df_final <- df_final %>%
    select(-cat_order)

  if (fake_arm_added) {
    df_final[[c("n_a", "n_b")[match(fake_arm, arms)]]] <- "."
  }
  
  # end-of-block rows computed from actual row positions + child counts
  r_not_completed_parent <- which(df_final$type == "Not Completed")
  r_not_expected_parent  <- which(df_final$type == "Not Expected")
  r_sae                  <- which(df_final$type == sae_label)
  r_ae                   <- if (include_ae) which(df_final$type == "AE") else integer(0)
  r_consent_sep          <- which(df_final$type == " ")
  r_admin_parent         <- which(df_final$type == "Administrative/Other")
  
  r_not_completed_end <- if (length(r_not_completed_parent)) r_not_completed_parent + n_act else integer(0)
  r_not_expected_end  <- if (length(r_not_expected_parent))  r_not_expected_parent  + n_disc else integer(0)
  r_admin_end         <- if (length(r_admin_parent))         r_admin_parent         + n_da  else integer(0)
  
  # Build kable
  vis <- knitr::kable(df_final %>% select(type, n_a, n_b, n_total),
                      format = "html", align = 'l',
                      col.names = c(' ',
                                    paste0(arms[1], " (n=", nrow(df_a %>% filter(enrolled)), ", enrolled)"),
                                    paste0(arms[2], " (n=", nrow(df_b %>% filter(enrolled)), ", enrolled)"),
                                    paste0("Total (n=",  nrow(df_full %>% filter(enrolled)), ", enrolled)")),
                      escape = FALSE) %>%
    kableExtra::add_indent(indent_idx) %>%
    kableExtra::add_indent(second_indent_idx) %>%
    kableExtra::row_spec(0, extra_css = "border-bottom: 1px solid") %>%
    { if (length(r_not_completed_end)) kableExtra::row_spec(., r_not_completed_end, extra_css = "border-bottom: 1px solid") else . } %>%
    { if (length(r_not_expected_end))  kableExtra::row_spec(., r_not_expected_end,  extra_css = "border-bottom: 1px solid") else . } %>%
    { if (length(r_sae))               kableExtra::row_spec(., r_sae,               extra_css = "border-bottom: 1px solid") else . } %>%
    kableExtra::kable_styling("striped", full_width = FALSE, position = "left")
  
  if (include_ae && length(r_ae)) {
    vis <- vis %>% kableExtra::row_spec(r_ae, extra_css = "border-bottom: 1px solid")
  }
  
  if (length(r_consent_sep)) {
    vis <- vis %>% kableExtra::row_spec(r_consent_sep, extra_css = "border-bottom: 1px solid; font-weight: bold")
  }
  if (length(r_admin_end)) {
    vis <- vis %>% kableExtra::row_spec(r_admin_end, extra_css = "border-bottom: 1px solid")
  }
  
  return(vis)
}


#' Closed Number of Non-Completing Participants, SAEs, and Protocol Deviations by type
#'
#' @description Shows discontinuations and protocol deviations by treatment arm and overall.
#' The SAE and optional AE rows sum the enrolled participants' event counts within each column.
#' 
#' This is a closed version of not_complete_sae_deviation_by_type_auto_categories, request if not_complete_sae_deviation_by_type_auto_categories is present in your study. 
#' See not_complete_sae_deviation_by_type_auto_categories for more information.
#'
#' @param analytic This is the analytic data set that must include enrolled, not_expected_reason, 
#' not_completed_reason, protocol_deviation_full_data, sae_count
#' @param category_defaults a vector of category defaults to use for the protocol deviation categories, defaults to c("Safety","Informed Consent","Eligibility","Protocol Implementation","Other")
#' @param include_ae a boolean indicating whether to include the AE count in the table, defaults to FALSE

#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' closed_not_complete_sae_deviation_by_type_auto_categories("Replace with Analytic Tibble")
#' }
closed_not_complete_sae_deviation_by_type_auto_categories <- function(analytic, category_defaults=c("Safety","Informed Consent","Eligibility","Protocol Implementation","Other"), include_ae=FALSE){
  
  confirm_stability_of_related_visual('not_complete_sae_deviation_by_type_auto_categories', 'e6cdc2d95642ec68dd03011cc4738461')
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('treatment_arm', 'enrolled', "protocol_deviation_full_data", "not_expected_reason", 'not_completed', 
                           'not_completed_reason', 'sae_count', 'consented', "ae_count"), 
    example_types = c('TreatmentArm','Boolean', "(';new_row: ', '|')FacilityCode|Date|Category|Date|Category|Character", 'Category', 'Boolean',
                      'Category', 'Number', 'Boolean', "Number"))
  
  
  n_act <- NA_integer_
  n_disc <- NA_integer_
  
  df_full <- analytic
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% filter(treatment_arm == arms[1])
  df_b <- analytic %>% filter(treatment_arm == arms[2])
  
  inner_closed_not_complete_sae_deviation_by_type <- function(inner_analytic, group){
    total <- sum(analytic$enrolled, na.rm=T)
    not_completed_df <- inner_analytic %>% 
      select(enrolled, not_completed_reason, not_completed) %>% 
      mutate(not_completed_reason = ifelse(not_completed, not_completed_reason, NA)) %>% 
      select(-not_completed) %>% 
      filter(enrolled == TRUE) %>% 
      count(not_completed_reason) %>%
      rename(type=not_completed_reason) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = as.character(type))
    
    n_act <<- nrow(not_completed_df)
    
    not_completed_df_tot <- tibble(type="Not Completed", n=sum(not_completed_df$n))
    
    not_expected_df <- inner_analytic %>% 
      select(enrolled, not_expected_reason) %>% 
      filter(enrolled == TRUE) %>% 
      count(not_expected_reason) %>%
      rename(type=not_expected_reason) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = as.character(type))
    
    n_disc <<- nrow(not_expected_df)
    
    not_expected_df_tot <- tibble(type="Not Expected", n=sum(not_expected_df$n))
    
    sae_df <- inner_analytic %>% 
      filter(enrolled) %>% 
      summarise(type = "SAE", n = sum(as.numeric(as.character(sae_count)), na.rm = TRUE))
    
    if (include_ae) { 
      ae_df <- inner_analytic %>% 
        filter(enrolled) %>% 
        summarise(type = "AE", n = sum(as.numeric(as.character(ae_count)), na.rm = TRUE))
    }

    inner_analytic <- inner_analytic %>% 
      mutate(protocol_deviation_data = protocol_deviation_full_data)
    
    
    deviations_df <- inner_analytic %>% 
      select(study_id, consented, protocol_deviation_data) %>% 
      unzip_long_file(protocol_deviation_data, into = c("facilitycode", "consent_date", "category", "deviation_date", "protocol_deviation", 
                                                 "deviation_description"),
                      row_sep = ";new_row: ", col_sep = '\\|') %>% 
      filter(consented & !is.na(protocol_deviation)) %>% 
      mutate(protocol_deviation = ifelse(str_detect(protocol_deviation,"^Other:"), "Other", protocol_deviation)) %>% 
      count(category, protocol_deviation) %>%
      rename(type=protocol_deviation) %>% 
      filter(!is.na(type)) %>% 
      mutate(type = str_replace(type,"Other: .+","Other")) %>% 
      mutate(type = as.character(type))
    
    if(is.null(category_defaults)){
      category_defaults <- sort(unique(deviations_df$type))
    }
    if(is_empty(category_defaults)){
      category_defaults <- sort(unique(deviations_df$type))
    }
    
    category_defaults <- c(unique(deviations_df$category)[!unique(deviations_df$category) %in% category_defaults], category_defaults)
    
    deviation_df_tot <- tibble(type="Protocol Deviations",n=sum(deviations_df$n))
    
    consented <- sum(analytic$consented, na.rm = TRUE)
    consented_df <- tibble(type = " ", n = paste0("n=", consented, ' <sub>(Consented)</sub>'))
    
    
    # Build top section with an explicit "level" column for indentation (0 = header/total, 1 = child/type)
    if (include_ae) {
      df_final_top <- bind_rows(
        not_completed_df_tot %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=1),
        not_completed_df     %>% mutate(level = 1L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=2),
        not_expected_df_tot  %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=3),
        not_expected_df_tot  %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=4),
        sae_df               %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=5),
        ae_df                %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=6),
        consented_df         %>% mutate(level = 0L) %>% mutate(cat_order=7)
      )
    } else {
      df_final_top <- bind_rows(
        not_completed_df_tot %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=1),
        not_completed_df     %>% mutate(level = 1L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=2),
        not_expected_df_tot  %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=3),
        not_expected_df      %>% mutate(level = 1L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=4),
        sae_df               %>% mutate(level = 0L) %>% mutate(n=as.character(n)) %>% mutate(cat_order=5),
        consented_df         %>% mutate(level = 0L) %>% mutate(cat_order=6)
      )
    }
    
    # Bottom section (deviations): category headers level 0, their types level 1
    df_final_bottom <- deviation_df_tot %>% mutate(level = 0L) %>% mutate(cat_order=8)
    start_cat <- 1
    for (category_i in category_defaults) {
      category_df <- deviations_df %>%
        filter(category == category_i) %>%
        select(-category) %>%
        mutate(cat_order=10+start_cat)
      start_cat <- start_cat + 1
      
      tot_df <- tibble(type = category_i, n = sum(category_df$n)) %>% mutate(level = 0L) %>%
        mutate(cat_order=10+start_cat)
      start_cat <- start_cat + 1
      
      df_final_bottom <- bind_rows(
        df_final_bottom,
        tot_df,
        category_df %>% mutate(level = 1L)
      )
    }
    
    # Format counts -> percents
    df_final_top <- df_final_top %>%
      mutate(n = ifelse(level == 0L & type %in% c(" ", "AE", "SAE"), n, format_count_percent(n, total, decimals = 0)))

    df_final_bottom <- df_final_bottom %>%
      mutate(n = case_when(
        type == " " ~ as.character(n),
        type == "Protocol Deviations" ~ as.character(n),
        TRUE ~ format_count_percent(n, deviation_df_tot$n, decimals = 0)))
    
    # Combine and compute indent positions directly from "level"
    df_final <- bind_rows(df_final_top, df_final_bottom)
    
    return(df_final)
  }
  
  table_a   <- inner_closed_not_complete_sae_deviation_by_type(df_a,   arms[1]) %>% rename(n_a = n)
  table_b   <- inner_closed_not_complete_sae_deviation_by_type(df_b,   arms[2]) %>% rename(n_b = n)
  table_tot <- inner_closed_not_complete_sae_deviation_by_type(df_full,'Total') %>% rename(n_total = n)  %>% ungroup() %>% mutate(o = row_number())
  
  df_table <- table_tot %>%
    left_join(table_a) %>%
    left_join(table_b) %>%
    arrange(o) %>%
    select(type, n_a, n_b, n_total, level) %>%
    mutate(across(c(n_a, n_b, n_total), ~ replace_na(.x, "0 (0%)"))) %>%
    mutate(type = if_else(str_detect(type, "^Other"), "Other", type))
  
  # Indent only child rows (types) using the level flag from Total
  indents_vec <- which(df_table$level == 1L)
  if(include_ae){
    vis <- knitr::kable(df_table %>% select(type, n_a, n_b, n_total),
                        format = "html", align = 'l',
                        col.names = c(' ',
                                      paste0(arms[1], " (n=", nrow(df_a %>% filter(enrolled)), ", enrolled)"), 
                                      paste0(arms[2], " (n=", nrow(df_b %>% filter(enrolled)), ", enrolled)"), 
                                      paste0("Total (n=",  nrow(df_full %>% filter(enrolled)), ", enrolled)")),
                        escape = FALSE) %>%
      add_indent(indents_vec) %>% 
      row_spec(0, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act + 1 + n_disc, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act + 1 + n_disc + 1, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act + 1 + n_disc + 1 + 1, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act + 1 + n_disc + 1 + 1 + 1, extra_css = "border-bottom: 1px solid; font-weight: bold") %>% 
      row_spec(nrow(df_table), extra_css = "border-bottom: 1px solid") %>%
      kable_styling("striped", full_width = FALSE, position = "left")
  } else {
    vis <- knitr::kable(df_table %>% select(type, n_a, n_b, n_total),
                        format = "html", align = 'l',
                        col.names = c(' ',
                                      paste0(arms[1], " (n=", nrow(df_a %>% filter(enrolled)), ", enrolled)"), 
                                      paste0(arms[2], " (n=", nrow(df_b %>% filter(enrolled)), ", enrolled)"), 
                                      paste0("Total (n=",  nrow(df_full %>% filter(enrolled)), ", enrolled)")),
                        escape = FALSE) %>%
      add_indent(indents_vec) %>% 
      row_spec(0, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act + 1 + n_disc, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act + 1 + n_disc + 1, extra_css = "border-bottom: 1px solid") %>%
      row_spec(1 + n_act + 1 + n_disc + 1 + 1, extra_css = "border-bottom: 1px solid; font-weight: bold") %>% 
      row_spec(nrow(df_table), extra_css = "border-bottom: 1px solid") %>%
      kable_styling("striped", full_width = FALSE, position = "left")
  }
  return(vis)
}


#' Closed Complications by severity and relatedness
#'
#' @description visualizes the complications by severity and relatedness for dsmb report
#' 
#' This is a closed version of complications_by_severity_relatedness, request if complications_by_severity_relatedness is present in your study. 
#' See complications_by_severity_relatedness for more information.
#'
#' @param analytic This is the analytic data set that must include study_id, complication_data, treatment_arm
#'
#' @return html_table
#' @export
#'
#' @examples
#' closed_complications_by_severity_relatedness("Replace with Analytic Tibble")
#' 
closed_complications_by_severity_relatedness <- function(analytic){
  analytic <- if_needed_generate_example_data(analytic,
                                              example_constructs = c("complication_data", "treatment_arm"),
                                              example_types = c("(';new_row: ', '|')FollowupPeriod|Date|Category|Date|Category|Category|Boolean|Category|Character|Character", "TreatmentArm"))
  
  confirm_stability_of_related_visual('complications_by_severity_relatedness', 'a4bbc640f0a6bf43b38bc6dd536cd7ad')


  inner_closed_complications_by_severity_relatedness <- function(analytic){
    comp <- analytic %>%  select(study_id, complication_data) %>% 
      filter(!is.na(complication_data))
    
    
    unzipped_comp <- comp %>%
      unzip_long_file(complication_data, into = c("redcap_event_name", "visit_date", "complications", 
                                           "diagnosis_date", 
                                           "relatedness", "severity", "treatment_related", "new_or_previous_diagnosis",
                                           "form_notes","other_info"),
                      row_sep = ";new_row: ", col_sep = '\\|')  %>% 
      select(study_id, severity, relatedness, complications) %>% 
      mutate(severity = case_when(
        severity %in% c('Mild', 'Moderate') ~ "Grade 2,1",
        severity == "Severe and Undesirable" ~ "Grade 3",
        severity == "Life-threatening or disabling" ~ "Grade 4",
        severity == "Fatal" ~ "Unknown",
        TRUE ~ NA_character_
      )) %>% 
      group_by(study_id, relatedness, severity,complications) %>%
      summarise(Total = n()) %>%
      ungroup() %>% 
      pivot_wider(names_from = relatedness, values_from = Total) %>% 
      bind_rows(tibble(
        "Definitely related"= vector(mode="integer"),
        "Probably related" = vector(mode="integer"),
        "Possibly related" = vector(mode="integer"),
        "Unlikely related" = vector(mode="integer"),
        "Unrelated" = vector(mode="integer"),
        "Don't know" = vector(mode="integer"))) %>% 
      rename(Definitely= "Definitely related",
             Probably = "Probably related",
             Possibly = "Possibly related",
             Unlikely = "Unlikely related",
             Unrelated = "Unrelated",
             Unknown = "Don't know") %>% 
      mutate(complications = recode(complications,
                                    "Superficial-infection" = "Superficial",
                                    "Deep-Infection" = "Deep - Involving Bone", 
                                    "Deep-Infection, Not Involving Bone" = "Deep - Not Involving Bone"))
    
    total_complications <- unzipped_comp %>% 
      group_by(severity, complications) %>% 
      summarise(Definitely_c = sum(Definitely, na.rm = T), Possibly_c = sum(Possibly, na.rm = T), 
                Probably_c = sum(Probably, na.rm = T), Unlikely_c = sum(Unlikely, na.rm = T), 
                Unrelated_c = sum(Unrelated, na.rm = T), Unknown_c = sum(Unknown, na.rm = T), 
                Total_c = n()) %>% 
      ungroup() 
    
    comp_sums <- sapply(total_complications[, c("Definitely_c", "Possibly_c", "Probably_c", "Unlikely_c", "Unrelated_c", "Unknown_c")], sum)
    
    summary_comp_sums <- data.frame(t(comp_sums)) 
    
    total_ids <- unzipped_comp %>% 
      mutate(across(where(is.numeric), ~ replace_na(., 0))) %>%
      mutate(across(where(is.character), ~ replace_na(., ""))) %>% 
      group_by(severity, complications) %>% 
      summarise(Definitely_id = length(unique(study_id[Definitely > 0])) , Possibly_id = length(unique(study_id[Possibly > 0])) , 
                Probably_id = length(unique(study_id[Probably > 0])) , Unlikely_id = length(unique(study_id[Unlikely > 0])) , 
                Unrelated_id = length(unique(study_id[Unrelated > 0])) , Unknown_id = length(unique(study_id[Unknown > 0])) , 
                Total_id = length(unique(study_id))) %>% 
      ungroup()
    
    
    id_sums <- sapply(total_ids[, c("Definitely_id", "Possibly_id", "Probably_id", "Unlikely_id", "Unrelated_id", "Unknown_id")], sum)
    
    summary_id_sums <- data.frame(t(id_sums)) 
    
    
    output_complication <- full_join(total_complications, total_ids) %>% 
      mutate(across(where(is.numeric), ~ replace_na(., 0))) %>%
      mutate(across(where(is.character), ~ replace_na(., ""))) %>% 
      mutate(Definitely = paste0(Definitely_c, "[", Definitely_id, "]"),
             Probably = paste0(Probably_c, "[", Probably_id, "]"),
             Possibly = paste0(Possibly_c, "[", Possibly_id, "]"),
             Unlikely = paste0(Unlikely_c, "[", Unlikely_id, "]"),
             Unrelated = paste0(Unrelated_c, "[", Unrelated_id, "]"),
             Unknown = paste0(Unknown_c, "[", Unknown_id, "]"), 
             Total = paste0(Total_c, "[", Total_id, "]")) %>% 
      select(-ends_with("_id"), -ends_with("_c")) %>% 
      mutate_all(str_replace_all, "0\\[0\\]", "-")
    
    
    
    output_overall <- cross_join(summary_comp_sums, summary_id_sums) %>% 
      mutate(Definitely = paste0(Definitely_c, "[", Definitely_id, "]"),
             Probably = paste0(Probably_c, "[", Probably_id, "]"),
             Possibly = paste0(Possibly_c, "[", Possibly_id, "]"),
             Unlikely = paste0(Unlikely_c, "[", Unlikely_id, "]"),
             Unrelated = paste0(Unrelated_c, "[", Unrelated_id, "]"),
             Unknown = paste0(Unknown_c, "[", Unknown_id, "]")) %>% 
      mutate(Total = paste0(Definitely_c+Probably_c+Possibly_c+Unlikely_c+Unrelated_c+Unknown_c,
                            "[",Definitely_id+Probably_id+Possibly_id+Unlikely_id+Unrelated_id+Unknown_id,"]")) %>% 
      select(-ends_with("_id"), -ends_with("_c")) %>% 
      mutate(complications = "Overall")
    
    severity_categories <- c('Grade 4', 'Grade 3', 'Grade 2,1', 'Grade Unknown')
    level_order <- c("Superficial", "Deep - Involving Bone", "Deep - Not Involving Bone", "Deep- Septic Joint",
                     "Nonunion", "Malunion", "Flap Failure", "Loss of Limb/Amputation", "Fixation failure", "Peri-implant Fracture",
                     "Reaction to Hardware", "Wound Dehiscence", "Wound Seroma/Hematoma", "Tendon Injury", 
                     "Delayed Wound Healing", "Cellulitis", "DVT/PE", "Joint Arthritis", "Other")
    
    df_template <- tibble(
      severity = c(severity_categories),
    ) %>% group_by(severity) %>% 
      reframe(complications = level_order)
    
    output_complication <- left_join(df_template, output_complication)%>% 
      mutate_all(replace_na, "-")
    
    output <- bind_rows(output_overall, output_complication) %>% 
      mutate(across(everything(), ~replace(., is.na(.), "-"))) %>% 
      select(complications, everything()) %>%
      mutate(severity = factor(severity, c("-",severity_categories))) %>%
      mutate(complications = factor(complications, c("Overall",level_order))) %>%
      arrange(severity, complications)
    
    if(sum(df_template$severity!=output_complication$severity) > 0 | 
       sum(df_template$complications!=output_complication$complications) >0 ){
      stop("bad complications alignment")
    }
    
    output
  }
  
  df_full <- analytic
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(treatment_arm == arms[2])
  
  table_a <- inner_closed_complications_by_severity_relatedness(df_a)
  table_b <- inner_closed_complications_by_severity_relatedness(df_b)
  table_full <- inner_closed_complications_by_severity_relatedness(df_full)
  
  output <- cbind(table_a %>% select(-severity), 
                  table_b %>% select(-severity, -complications), 
                  table_full %>% select(-severity, -complications))
  
  
  colnames(output)[1] <- " "
  
  index_vec <- c(" " = 1, "Grade 4" = 19, "Grade 3"= 19,"Grade 2,1"= 19, "Grade Unknown"= 19)
  subindex_vec <- c(" " = 1, "Infection" = 4, " " = 15, "Infection" = 4, " " = 15, "Infection" = 4, " " = 15,
                    "Infection" = 4, " " = 15)
  table_raw<- kable(output, format="html", align='l') %>%
    pack_rows(index = index_vec, label_row_css = "text-align:left") %>% 
    pack_rows(index = subindex_vec,label_row_css = "text-align:left;padding-left: 2em;", bold = FALSE) %>% 
    add_header_above(c(" " = 1, setNames(c(7, 7), arms), "All" = 7)) %>%
    row_spec(1, extra_css = "border-bottom: 2px solid") %>% 
    kable_styling("striped", full_width = F, position="left") 
  
  return(table_raw)
}




#' Appendix A: Listing of Serious Adverse Events(SAEs) for closed report
#'
#' @description Visualizes appendix for all the serious adverse events noted for the patients.
#' Uses only the standardized sae_data construct (this construct must be prepared correctly for your study)
#' 
#' This is an appendix visualization see the other available appendices to request as well for you closed report. 
#'
#' @param analytic This is the analytic data set that must include study_id, sae_data
#'
#' @return HTML
#' @export
#'
#' @examples
#' closed_appendix_A_SAEs("Replace with Analytic Tibble")
#' 
closed_appendix_A_SAEs <- function(analytic){
  
  #NOTE: NO OPEN VERSION STABILITY CONFIRMATION NOT APPLICABLE (2024-05-22)
  
  analytic <- if_needed_generate_example_data(
    analytic,
     example_constructs = "sae_data",
     example_types = "(';new_row: ', '|')FacilityCode|TreatmentArm|Boolean|Date|Date|Number|Category|Category|Category|Category") 
  
  df <- analytic %>% 
    select(study_id, sae_data) %>% 
    filter(!is.na(sae_data))
  
  unzipped_sae <- df %>%
    unzip_long_file(sae_data, into = c("facilitycode", "treatment_arm", "treatment_received", "consent_date", "sae_dt_event", "age", "sae_relatedness_injury",
                                "sae_relatedness_treatment", "sae_outcome", "sae_describe"),
                    row_sep = ";new_row: ", col_sep = '\\|') 

  
  output_df <- unzipped_sae %>% 
    mutate(text = paste0(
      "<b>Participant ID</b>: ", study_id, "-", facilitycode, "<br /> ",
      "<b>Date Enrolled</b>: ", consent_date, "<br /> ",
      "<b>Tx Group</b>: ", treatment_arm, "<br /> ",
      "<b>Date of SAE</b>: ", sae_dt_event, "<br /> ",
      "<b>Age</b>: ", age, "<br /> ",
      "<b>Treatment Received</b>: ", treatment_received, "<br /> ",
      "<b>Related to Injury(per Site)</b>: ", sae_relatedness_injury, "<br /> ",
      "<b>Related to Treatment (per Medical Monitor)</b>: ", sae_relatedness_treatment, "<br /> ",
      "<b>Outcome</b>: ", sae_outcome, "<br /> ",
      "<b>Description</b>: ", sae_describe, "<br /> ",
      "<br />")) 

  
  if (nrow(unzipped_sae) == 0) {
    return(paste0("<br />\nNone at this time.<br />\n"))
  }
  
  output_text <- output_df %>% pull(text) %>% 
    paste(collapse = "<br />\n")
  
  return(paste0(output_text, "<br />\n<i>Treatment Received reads Yes when the event was treated in any way, including medication management; it is not limited to operative treatment.</i><br />\n"))
}


#' Appendix B: Listing of any Death for closed report
#'
#' @description 
#' Returns text describing sae data of all cases where the outcome is death. Death is determined by there
#' being a value for the death_date construct or the value Death in the sae_outcome column of the sae_data
#' long file.
#'
#' @param analytic analytic data set that must include constructs sae_data, death_date
#'
#' @return HTML.
#' @export
#'
#' @examples
#' closed_appendix_B_deaths("Replace with Analytic Tibble")
#' 
closed_appendix_B_deaths <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("sae_data", "death_date"),
    example_types = c("(';new_row: ', '|')FacilityCode|TreatmentArm|Boolean|Date|Date|Number|Category|Category|Category|Character",
                      "Date")) 
  
  #NOTE: NO OPEN VERSION STABILITY CONFIRMATION NOT APPLICABLE (2024-05-22)
  
  df <- analytic %>% 
    select(study_id, sae_data, death_date) 
  
  unzipped_death <- df %>%
    unzip_long_file(sae_data, into = c("facilitycode","treatment_arm", "treatment_received", "consent_date", "sae_dt_event", "age", "sae_relatedness_injury", 
                                "sae_relatedness_treatment", "sae_outcome", "sae_describe"),
                    row_sep = ";new_row: ", col_sep = '\\|') %>% 
    filter(sae_outcome == "Death" | !is.na(death_date))
  
  if (nrow(unzipped_death) == 0) {
    return(paste0("<br />\nNone at this time.<br />\n"))
  }
  
  output_df <- unzipped_death %>% 
    mutate(text = paste0(
      "<b>Participant ID</b>: ", study_id, "-", facilitycode, "<br /> ",
      "<b>Date Enrolled</b>: ", consent_date, "<br /> ",
      "<b>Tx Group</b>: ", treatment_arm, "<br /> ",
      "<b>Date of SAE</b>: ", sae_dt_event, "<br /> ",
      "<b>Age</b>: ", age, "<br /> ",
      "<b>Treatment Received</b>: ", treatment_received, "<br /> ",
      "<b>Related to Injury(per Site)</b>: ", sae_relatedness_injury, "<br /> ",
      "<b>Related to Treatment (per Medical Monitor)</b>: ", sae_relatedness_treatment, "<br /> ",
      "<b>Outcome</b>: ", sae_outcome, "<br /> ",
      "<b>Description</b>: ", sae_describe, "<br /> ",
      "<br />")) 
  
  output_text <- output_df$text %>% 
    paste(collapse = "<br />\n")
  
  return(paste0(output_text, "<br />\n<i>Treatment Received reads Yes when the event was treated in any way, including medication management; it is not limited to operative treatment.</i><br />\n"))
}

#' Appendix C: Listing of any Not Expected and Not completed cases for closed report
#'
#' @description This function visualizes any not completeness and not expectedness occurred during the study time period.
#' Uses the standard construct outputs for not_expected_data and not_complted data, 
#' these constructs for your study must be prepared in the appropriate manner.
#' 
#' This is an appendix visualization see the other available appendices to request as well for you closed report. 
#'
#' @param analytic This is the analytic data set that must include study_id, not_expected_data, not_completed_data
#'
#' @return HTML.
#' @export
#'
#' @examples
#' closed_appendix_C_not_expected_not_completed("Replace with Analytic Tibble")
#' 
closed_appendix_C_not_expected_not_completed <- function(analytic){
  analytic <- if_needed_generate_example_data(analytic,
                                              example_constructs = c("not_expected_data", "not_completed_data"),
                                              example_types = c("FacilityCode;TreatmentArm;Date;Date;Number;Category",
                                                                "FacilityCode;TreatmentArm;Date;Date;Number;Category"))
 
    #NOTE: NO OPEN VERSION STABILITY CONFIRMATION NOT APPLICABLE (2024-05-22)
  
  df <- analytic %>% 
    select(study_id, not_expected_data, not_completed_data) 
  
  unzipped_not_expected_data <- df %>%
    select(study_id, not_expected_data) %>% 
    filter(!is.na(not_expected_data)) %>% 
    separate(not_expected_data, into = c("facilitycode","treatment_arm", "consent_date", "not_expected_date", "age", 
                                         "not_expected_reason"), sep='\\|') %>% 
    rename(not_expected_completed_date = not_expected_date,
           not_expected_completed_reason = not_expected_reason)
  
  unzipped_not_completed_data <- df %>%
    select(study_id, not_completed_data) %>% 
    filter(!is.na(not_completed_data)) %>% 
    separate(not_completed_data, into = c("facilitycode","treatment_arm", "consent_date", "not_completed_date", "age", 
                                          "not_completed_reason"), sep='\\|') %>% 
    rename(not_expected_completed_date = not_completed_date,
           not_expected_completed_reason = not_completed_reason)
  
  unzipped_not_expected_not_completed <- rbind(unzipped_not_expected_data, unzipped_not_completed_data)
  
  output_df <- unzipped_not_expected_not_completed %>% 
    mutate(text = paste0(
      "<b>Participant ID</b>: ", study_id, "-", facilitycode, "<br /> ",
      "<b>Date Enrolled</b>: ", consent_date, "<br /> ",
      "<b>Tx Group</b>: ", treatment_arm, "<br /> ",
      "<b>Date discontinued</b>: ", not_expected_completed_date, "<br /> ",
      "<b>Age</b>: ", age, "<br /> ",
      "<b>Reason for discontinuation</b>: ", not_expected_completed_reason, "<br /> ",
      "<br />")) 
  
  if (nrow(unzipped_not_expected_not_completed) == 0) {
    return(paste0("<br />\nNone at this time.<br />\n"))
  }
  
  output_text <- output_df %>% pull(text) %>% 
    paste(collapse = "<br />\n")
  
  return(output_text)
}


#' Appendix D: Listing of any protocol deviations for closed report
#'
#' @description 
#' Returns HTML describing the information found in the protocol_deviation_data or protocol_deviation_full_data
#' long file.
#'
#' @param analytic analytic data set that must include study_id, protocol_deviation_data or protocol_deviation_full_data
#' @param by_arm defaults to FALSE. TRUE lists the deviations under a heading for each treatment_arm; needs treatment_arm
#'
#' @return HTML.
#' @export
#'
#' @examples
#' closed_appendix_D_protocol_deviation("Replace with Analytic Tibble")
#' 
closed_appendix_D_protocol_deviation <- function(analytic, by_arm = FALSE){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = "protocol_deviation_data",
    example_types = "(';new_row: ', '|')FacilityCode|Date|Date|Category|Character") 
  
  #NOTE: NO OPEN VERSION STABILITY CONFIRMATION NOT APPLICABLE (2024-05-22)
  
  if("protocol_deviation_data" %in% colnames(analytic) & !"protocol_deviation_full_data" %in% colnames(analytic)){
    df <- analytic %>% 
      select(study_id, protocol_deviation_data) %>% 
      filter(!is.na(protocol_deviation_data))
    
    unzipped_protocol_deviation <- df %>% 
      unzip_long_file(protocol_deviation_data, into = c("facilitycode", "consent_date", "deviation_date", "protocol_deviation", 
                                                 "deviation_description"),
                      row_sep = ";new_row: ", col_sep = '\\|')
  } else{
    df <- analytic %>% 
      mutate(protocol_deviation_data = protocol_deviation_full_data) %>%
      select(study_id, protocol_deviation_data) %>% 
      filter(!is.na(protocol_deviation_data))
    
    unzipped_protocol_deviation <- df %>% 
      unzip_long_file(protocol_deviation_data, into = c("facilitycode", "consent_date", "category", "deviation_date", "protocol_deviation", 
                                                 "deviation_description"),
                      row_sep = ";new_row: ", col_sep = '\\|') %>% 
      select(-category)
  }

  output_df <- unzipped_protocol_deviation %>% 
    mutate(text = paste0(
      "<b>Participant ID</b>: ", study_id, "-", facilitycode, "<br /> ",
      "<b>Date Enrolled</b>: ", consent_date, "<br /> ",
      "<b>Date of deviation</b>: ", deviation_date, "<br /> ",
      "<b>Deviation type</b>: ", protocol_deviation, "<br /> ",
      "<b>Description</b>: ", deviation_description, "<br /> ",
      "<br />")) 
  
  if (nrow(unzipped_protocol_deviation) == 0) {
    return(paste0("<br />\nNone at this time.<br />\n"))
  }
  
  if (by_arm) {
    output_df <- output_df %>% 
      left_join(analytic %>% select(study_id, listing_arm = treatment_arm), by = "study_id") %>% 
      mutate(listing_arm = replace_na(as.character(listing_arm), "No Treatment Arm Recorded")) %>% 
      group_by(listing_arm) %>% 
      summarise(text = paste0("<br />\n<b><u>", first(listing_arm), " (", n(), " deviations)</u></b><br /><br />\n", paste(text, collapse = "<br />\n")))
  }
  
  output_text <- output_df %>% pull(text) %>% 
    paste(collapse = "<br />\n")
  
  return(output_text)
}



#' Closed adherence monitoring by site
#'
#' @description 
#' This is the closed version of the ih_and_dc_crossover_monitoring_by_site function; see its documentation
#' for details.
#'
#' @param analytic This is the analytic data set that must include enrolled, df_surg_completed, 
#' ih_discharge_date, adherence_inpatient, adherence_discharge, crossover_inpatient, crossover_discharge, ih_discharge_date_on_time_zero, facilitycode, and treatment_arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_ih_and_dc_crossover_monitoring_by_site("Replace with Analytic Tibble")
#' 
closed_ih_and_dc_crossover_monitoring_by_site <- function(analytic, footnotes = NULL){
  #NOTE: STABILITY CONFIRMATION NOT RELEVANT, JUST A WRAPPER FOR THE OPEN FUNCTION (2025-10-23)
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('facilitycode', 'enrolled', 'df_surg_completed', 'ih_discharge_date', 
                           'adherence_inpatient', 'adherence_discharge', 'crossover_inpatient', 'crossover_discharge', 
                           'ih_discharge_date_on_time_zero', 'treatment_arm'), 
    example_types = c('FacilityCode', 'Boolean', 'Boolean', 'Date', 'Boolean', "Boolean", 'Boolean', "Boolean", 
                      'Boolean', 'TreatmentArm'))
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(treatment_arm == arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4>", arms[1], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site(df_a),
                  "<h4>", arms[2], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site(df_b))
  } else{
    out <- paste0("<h4>", arms[1], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site(df_a) %>% add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site(df_b) %>% add_footnote(footnotes, notation="number", escape = FALSE))
  }
  
  return(out)
}




#' Closed Status of IRB Approvals and Certification by Site
#'
#' @description This function returns a list of sites and their dates of
#' local, DOD, and METRC certifications by treatment arm
#'
#' NOTE: This is a closed version of certification_date_data, request if certification_date_data is present in your study.
#' See certification_date_data for more information.
#'
#' @param analytic This is the analytic data set that must include site_certification_data
#' @param exclude_dod whether to leave out the DoD Approval Date column, defaults to FALSE
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_certification_date_data("Replace with Analytic Tibble")
#' closed_certification_date_data("Replace with Analytic Tibble", exclude_dod = TRUE)
#'
closed_certification_date_data <- function(analytic, exclude_dod = FALSE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('treatment_arm', "site_certification_data"), 
    example_types = c('TreatmentArm', 'FacilityCode;Date;Date;Boolean;Number'))

  confirm_stability_of_related_visual('certification_date_data', '7a42b2a8a872444a93da27d21d9b499d')

  date_today <- Sys.Date()
  
  #site_certification_data is zipped as site;dod;local;metrc;days
  zipped_cols <- c('Facility', 'DoD Approval Date', 'Local (or sIRB) Approval Date',
                   'Certified by MCC to Start Screening',
                   paste0('Number of Days Certified (as of ', as.character(date_today), ')'))
  
  cols <- zipped_cols[c(1, 3, 2, 4, 5)]
  if (exclude_dod) {
    cols <- setdiff(cols, 'DoD Approval Date')
  }
  
  df <- analytic %>%
    filter(!is.na(treatment_arm)) %>%
    mutate(site_certification_data = na_if(site_certification_data, "NA")) %>%
    unzip_long_file(site_certification_data, into = zipped_cols, col_sep = ';') %>%
    select(treatment_arm, all_of(cols)) %>%
    filter(!is.na(Facility)) %>%
    distinct() %>%
    arrange(`Certified by MCC to Start Screening`)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1]) %>% select(-treatment_arm)
  df_b <- df %>% filter(treatment_arm == arms[2]) %>% select(-treatment_arm)
  
  output <- full_join(df_a, df_b, by = 'Facility', suffix = c('_a', '_b'))
  
  vis <- kable(output, format="html", align='l', col.names = c(cols, cols[-1])) %>%
    add_header_above(c(" " = 1, setNames(rep(length(cols) - 1, 2), arms))) %>%
    kable_styling("striped", full_width = F, position="left")
  
  return(vis)
}

#' Closed enrollment by site Tobra and Sextant (variable discontinued)
#'
#' @description 
#' This is the closed version of the enrollment_by_site_last_days_var_disc function; see its documentation
#' for details.
#'
#' @param analytic analytic data set that must include constructs screened, eligible, refused, consented, 
#' not_consented, not_randomized, consented_and_randomized, enrolled, site_certification_date, 
#' facilitycode, screened_date, randomized, consent_date, discontinued, treatment_arm, 
#' @param days the number of last days to include in the last days summary section of the table
#' @param discontinued the name of the construct where you can specify your discontinued construct like 
#' 'discontinued' or 'adjudicated_discontinued' (defaults to 'discontinued')
#' @param discontinued_colname this determines the label applied to the discontinued column of your 
#' choosing (defaults to 'Discontinued')
#' @param include_exclusive_safety_set this is a toggle that will include a exclusive_safety_set construct 
#' if you want it included (defaults to FALSE)
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_enrollment_by_site_last_days_var_disc("Replace with Analytic Tibble")
#' closed_enrollment_by_site_last_days_var_disc("Replace with Analytic Tibble", days = 100)
#' closed_enrollment_by_site_last_days_var_disc("Replace with Analytic Tibble", include_exclusive_safety_set = FALSE, footnotes = TRUE)
#' closed_enrollment_by_site_last_days_var_disc("Replace with Analytic Tibble", include_exclusive_safety_set = TRUE)
#' 
closed_enrollment_by_site_last_days_var_disc <- function(analytic, days = 0, 
                                                         discontinued="discontinued", 
                                                         discontinued_colname="Discontinued", 
                                                         include_exclusive_safety_set=FALSE, 
                                                         average = FALSE, 
                                                         cumulative_data = TRUE, 
                                                         footnotes=NULL){
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("consented_and_randomized", "discontinued", 
                           "enrolled", "exclusive_safety_set", 
                           "eligible", 
                           "site_certification_date", "facilitycode"), 
    example_types = c("Boolean", "Boolean", 
                      "Boolean", "Boolean", 
                      "Boolean", 
                      "Date", "FacilityCode"))
  
  #NOTE: USES OPEN VERSION IN A STACKED FORMAT, AUTOMATICALLY SYNCED (2024-11-14)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_by_site_last_days_var_disc(df_a, days, discontinued, discontinued_colname, include_exclusive_safety_set, average, cumulative_data),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_by_site_last_days_var_disc(df_b, days, discontinued, discontinued_colname, include_exclusive_safety_set, average, cumulative_data))
  } else{
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_by_site_last_days_var_disc(df_a, days, discontinued, discontinued_colname, include_exclusive_safety_set, average, cumulative_data) %>% add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_by_site_last_days_var_disc(df_b, days, discontinued, discontinued_colname, include_exclusive_safety_set, average, cumulative_data) %>% add_footnote(footnotes, notation="number", escape = FALSE))
  }

  return(out)
}



#' Closed enrollment by site Tobra and Sextant (variable discontinued)
#'
#' @description 
#' This is the closed version of the enrollment_by_site_last_days_var_disc_ii function; see its documentation
#' for details.
#'
#' @param analytic analytic data set that must include constructs screened, eligible, refused, consented, 
#' not_consented, not_randomized, consented_and_randomized, enrolled, site_certification_date, 
#' facilitycode, screened_date, randomized, consent_date, discontinued, treatment_arm, 
#' @param days the number of last days to include in the last days summary section of the table
#' @param discontinued the name of the construct where you can specify your discontinued construct like 
#' 'discontinued' or 'adjudicated_discontinued' (defaults to 'discontinued')
#' @param discontinued_colname this determines the label applied to the discontinued column of your 
#' choosing (defaults to 'Discontinued')
#' @param include_exclusive_safety_set this is a toggle that will include a exclusive_safety_set construct 
#' if you want it included (defaults to FALSE)
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_enrollment_by_site_last_days_var_disc_ii("Replace with Analytic Tibble")
#' closed_enrollment_by_site_last_days_var_disc_ii("Replace with Analytic Tibble", days = 100)
#' closed_enrollment_by_site_last_days_var_disc_ii("Replace with Analytic Tibble", include_exclusive_safety_set = FALSE, footnotes = TRUE)
#' closed_enrollment_by_site_last_days_var_disc_ii("Replace with Analytic Tibble", include_exclusive_safety_set = TRUE)
#' 
closed_enrollment_by_site_last_days_var_disc_ii <- function(analytic, discontinued="discontinued", 
                                                         discontinued_colname="Discontinued", include_exclusive_safety_set=FALSE, 
                                                         footnotes=NULL){
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("consented_and_randomized", "discontinued", 
                           "enrolled", "exclusive_safety_set", 
                           "eligible", 
                           "site_certification_date", "facilitycode"), 
    example_types = c("Boolean", "Boolean", 
                      "Boolean", "Boolean", 
                      "Boolean", 
                      "Date", "FacilityCode"))
  
  #NOTE: USES OPEN VERSION IN A STACKED FORMAT, AUTOMATICALLY SYNCED (2024-11-14)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_by_site_last_days_var_disc_ii(df_a, discontinued=discontinued, discontinued_colname=discontinued_colname, include_exclusive_safety_set=include_exclusive_safety_set),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_by_site_last_days_var_disc_ii(df_b, discontinued=discontinued, discontinued_colname=discontinued_colname, include_exclusive_safety_set=include_exclusive_safety_set))
  } else{
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_by_site_last_days_var_disc_ii(df_a, discontinued=discontinued, discontinued_colname=discontinued_colname, include_exclusive_safety_set=include_exclusive_safety_set) %>% add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_by_site_last_days_var_disc_ii(df_b, discontinued=discontinued, discontinued_colname=discontinued_colname, include_exclusive_safety_set=include_exclusive_safety_set) %>% add_footnote(footnotes, notation="number", escape = FALSE))
  }
  
  return(out)
}



#' Closed Deep Surgical Site Infection reported & adjudicated
#'
#' @description 
#' Visualizes the treatment crossover or any nonadherence occured during the Tobra
#' study by treatment arm.
#' 
#' This is a closed version of dssi_reported_adjudicated, request if dssi_reported_adjudicated is present in your study. 
#' See dssi_reported_adjudicated for more information.
#'
#' @param analytic This is the analytic data set that must include study_id, enrolled, followup_expected_6mo, 
#' dssi_reported_6mo, dssi_adjudicated_6mo, dssi_adjudication_pending_6mo, dssi_count
#' @param footnotes not used
#' @param event_window_days defaults to NULL, which counts every infection in dssi_count. A number counts only the
#' infections in dssi_reported_dates from time_zero (day 0) through that day; needs dssi_reported_dates and time_zero
#'
#' @return html table
#' @export
#'
#' @examples
#' closed_dssi_reported_adjudicated("Replace with Analytic Tibble")
#' 
closed_dssi_reported_adjudicated <- function(analytic, footnotes = NULL, event_window_days = NULL){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("enrolled", "followup_expected_6mo", "dssi_reported_6mo",
                           "dssi_adjudicated_6mo", "dssi_adjudication_pending_6mo",
                           "treatment_arm", "dssi_count"),
    example_types = c("Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "TreatmentArm", "Number-U5")) 
  
  #NOTE: NO OPEN VERSION STABILITY CONFIRMATION NOT APPLICABLE (2024-05-22)
  
  if (!is.null(event_window_days)) {
    events_in_window <- analytic %>%
      select(study_id, time_zero, dssi_reported_dates) %>%
      separate_rows(dssi_reported_dates, sep = ";") %>%
      mutate(event_day = as.numeric(as.Date(dssi_reported_dates) - as.Date(time_zero))) %>%
      filter(event_day >= 0 & event_day <= event_window_days) %>%
      count(study_id, name = "dssi_count")
    
    analytic <- analytic %>%
      select(-any_of("dssi_count")) %>%
      left_join(events_in_window, by = "study_id")
  }
  
  inner_dssi_reported_adjudicated <- function(pull) {
    
  df <- pull %>% 
    select(study_id, enrolled, followup_expected_6mo, dssi_reported_6mo, dssi_adjudicated_6mo, 
           dssi_adjudication_pending_6mo, dssi_count)
  
  total_ids_dssi <- df %>% 
    filter(dssi_reported_6mo & enrolled) %>% 
    distinct(study_id) %>% 
    nrow() 
  
  df_1 <- df %>%
    filter(enrolled) %>%
    select(-enrolled, -study_id) %>%
    mutate(dssi_count = as.numeric(dssi_count)) %>% 
    summarize(
      `Number of participants with visits expected at 6 months` = paste(sum(followup_expected_6mo, na.rm = TRUE)), 
      `Deep surgical site infections reported within 6 months (# of patients with infections)` = paste0(sum(dssi_count, na.rm = TRUE), " (", total_ids_dssi, ")"),
      `Deep surgical site infection adjudicated at 6 months` = paste(sum(dssi_adjudicated_6mo, na.rm = TRUE)),
      `Participant with infections yet to be adjudicated within 6 months from time zero` = paste(sum(dssi_adjudication_pending_6mo, na.rm = TRUE))) %>% 
    pivot_longer(everything()) %>% 
    rename(" " = name,
           "Total" = value)
  
  df_1
  }
  
  pull <- analytic %>%
    filter(enrolled) %>%
    select(study_id, enrolled, followup_expected_6mo, dssi_reported_6mo, dssi_adjudicated_6mo, 
           dssi_adjudication_pending_6mo, treatment_arm, dssi_count)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  pull_a <- pull %>% filter(treatment_arm == arms[1])
  pull_b <- pull %>% filter(treatment_arm == arms[2])
  
  combined_a <- inner_dssi_reported_adjudicated(pull_a)
  combined_b <- inner_dssi_reported_adjudicated(pull_b)
  
  combined_full <- inner_dssi_reported_adjudicated(pull) %>% ungroup() %>% mutate(o=row_number())
  
  df_table <- full_join(combined_a, combined_b, by = " ", suffix = paste0(" (", arms, ")")) %>%
    left_join(combined_full, by = " ") %>%
    select(" ", ends_with(paste0(" (", arms[1], ")")), ends_with(paste0(" (", arms[2], ")")), `Total`, o) %>%
    arrange(o) %>% 
    select(-o)
  
  output <- kable(df_table, format="html", align='l') %>%
    kable_styling("striped", full_width = F, position="left") 
  
  return(output)
}



#' Closed complications reported overall from time_zero
#'
#' @description 
#' Visualizes complication data and organizes it by treatment arm. Complications can be filtered to be
#' within a certain window using the min_days and cutoff_days parameters. See attached example table 
#' to see the format of the counts of complications. 
#' 
#' This function automatically truncates Grade 4 data if there are no Grade 4 complications.
#'
#' @param analytic analytic data set that must include study_id, complication_data, treatment_arm
#' @param min_days keyword argument to pass in the number of days to get cut off date for complications
#' @param cutoff_days keyword argument to pass in the number of days to get cut off date for complications
#' 
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_complications_overall("Replace with Analytic Tibble")
#' closed_complications_overall("Replace with Analytic Tibble", min_days = 365, cutoff_days = 730)
#' 
closed_complications_overall <- function(analytic, min_days=NULL, cutoff_days = NULL){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("complication_data", 'time_zero', 'treatment_arm'),
    example_types = c("(';new_row: ', '|')FollowupPeriod|Form|Category|Category|Character|Date|Category|Category|Character", 
                      'Date', 'TreatmentArm'))  
  
  #NOTE: NO OPEN VERSION STABILITY CONFIRMATION NOT APPLICABLE (2024-05-22)
  inner_complications_overall <- function(df){ 
    df <- df %>%  
      select(study_id, complication_data, time_zero) %>% 
      filter(!is.na(complication_data))
    
    unzipped_complication <- df %>%
      unzip_long_file(complication_data, into = c('redcap_event_name', 'form_name', 'event_type', 'complication',
                                           'notes', 'diagnosis_date', 'relatedness', 'severity', 'treatment', 'other_info'),
                      row_sep = ";new_row: ", col_sep = '\\|') 
    
    
    if(is.null(min_days)){
      df_pre_filter <- unzipped_complication 
    } else {
      df_pre_filter <- unzipped_complication %>% 
        mutate(cut_off = as.Date(time_zero) + min_days) %>% 
        filter(diagnosis_date >= cut_off)
    }
    
    
    if(is.null(cutoff_days)){
      df_pre_filter <- df_pre_filter 
    } else {
      df_pre_filter <- df_pre_filter %>% 
        mutate(cut_off = as.Date(time_zero) + cutoff_days) %>% 
        filter(diagnosis_date < cut_off)
    }
    
    df_1 <-  df_pre_filter %>% 
      mutate(severity = case_when(
        severity %in% c('Mild', 'Moderate') ~ "Grade 2,1",
        severity == "Severe and Undesirable" ~ "Grade 3",
        severity == "Life-threatening or disabling" ~ "Grade 4",
        severity == "Fatal" ~ "Unknown",
        TRUE ~ NA_character_
      )) %>% 
      select(study_id, complication, severity) %>% 
      group_by(study_id, severity,complication) %>%
      summarise(Total = n()) %>%
      ungroup() %>% 
      mutate(complication = recode(complication, 
                                   "other1" = "Other",  
                                   "other2" = "Other",
                                   "other3" = "Other",
                                   "other4" = "Other")) 
    
    
    unique_study_df <- df_1%>% 
      mutate(severity = ifelse(is.na(severity), "Unknown", severity)) %>% 
      group_by(complication, severity) %>%
      summarize(
        unique_ids = n_distinct(study_id)  
      ) %>%
      ungroup()
    
    new_df <- df_1 %>% select(-study_id) %>% 
      mutate(severity = ifelse(is.na(severity), "Unknown", severity)) %>% 
      group_by(complication, severity) %>% 
      summarize(Total = sum(Total, na.rm = TRUE))
    
    
    combined_df <- left_join(new_df, unique_study_df) %>% 
      mutate(Total = paste0(Total, "[", unique_ids, "]")) %>% 
      select(-unique_ids) %>% 
      mutate(severity = ifelse(is.na(severity), "Unknown", severity))
    
    
    severity_categories <- c('Grade 4', 'Grade 3', 'Grade 2,1', 'Unknown')
    level_order <- c("Deep Surgical Site Infection", "Cellulitis/Skin Infection", "Pin tract infection - treated with antibiotics and/or pin removal", 
                     "Nonunion", "Malunion", "Flap Failure", "Loss of limb / amputation", "Fixation failure", 
                     "Peri-implant Fracture", "Wound dehiscence", "Wound Seroma/Hematoma", "Tendon Rupture", 
                     "Symptomatic Hardware", "Reaction to Vancomycin", "Reaction to Tobramycin", "Renal Insufficiency", "Other")
    
    
    df_template <- tibble(
      severity = c(severity_categories),
    ) %>% group_by(severity) %>% 
      reframe(complication = level_order)
    
    output_complication <- left_join(df_template, combined_df) 
    
    df_table_raw <- reorder_rows(output_complication, list('severity'=c("Grade 4", "Grade 3", "Grade 2,1", "Unknown")))
    df_table_raw
  
  }
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
   filter(treatment_arm == arms[1])
  
  df_b <- analytic %>% 
   filter(treatment_arm == arms[2])
  
  analytic_final <- inner_complications_overall(analytic)
  a_final <- inner_complications_overall(df_a)
  b_final <- inner_complications_overall(df_b)
  
  colnames(b_final) <- c('sevb', 'compb', 'countb')
  colnames(analytic_final) <- c('seva', 'compa', 'counta')
  
  df_table_raw <- cbind(a_final, b_final, analytic_final) %>%
   select(severity, complication, Total, countb, counta)
 
  grade_4_all_na <- all(is.na(df_table_raw$Total[df_table_raw$severity == "Grade 4"]))
    
  if (grade_4_all_na) {
    df_table_raw <- df_table_raw %>%
      filter(severity != "Grade 4") %>%
      bind_rows(data.frame(complication = "None", severity = "Grade 4", Total = NA))
    
    df_table_raw <- reorder_rows(df_table_raw, list('severity'=c("Grade 4", "Grade 3", "Grade 2,1", "Unknown")))
    
    df_final <- df_table_raw %>% select(-severity) %>%  mutate_all(replace_na, "-")
    
    colnames(df_final) <- c('Complication', arms[1], arms[2], 'Overall')
    
    index_vec <- c("Grade 4" = 1, "Grade 3"= 17,"Grade 2,1"= 17, "Unknown"= 17)
    subindex_vec <- c(" "= 1, "Infections" = 2, "Other Complications" = 15, "Infections" = 2, 
                      "Other Complications" = 15,"Infections" = 2, "Other Complications" = 15)
    
    table_raw <- kable(df_final, format="html", align='l') %>%
      pack_rows(index = index_vec, label_row_css = "text-align:left") %>%
      pack_rows(index = subindex_vec, label_row_css = "text-align:left", bold = FALSE) %>%
      kable_styling("striped", full_width = F, position='left') 
    
  } else {
    
    df_table_raw <- reorder_rows(df_table_raw, list('severity'=c("Grade 4", "Grade 3", "Grade 2,1", "Unknown")))
    
    df_final <- df_table_raw %>% select(-severity) %>%  mutate_all(replace_na, "-")
    
    colnames(df_final) <- c('Complication', arms[1], arms[2], 'Overall')
    
    index_vec <- c("Grade 4" = 17, "Grade 3"= 17,"Grade 2,1"= 17, "Unknown"= 17)
    subindex_vec <- c("Infections" = 2, "Other Complications " = 15, "Infections" = 2, "Other Complications" = 15, "Infections" = 2, 
                      "Other Complications" = 15,"Infections" = 2, "Other Complications" = 15)
    
    table_raw <- kable(df_final, format="html", align='l') %>%
      pack_rows(index = index_vec, label_row_css = "text-align:left") %>%
      pack_rows(index = subindex_vec, label_row_css = "text-align:left", bold = FALSE) %>%
      kable_styling("striped", full_width = F, position='left') %>%
      row_spec(c(0,5,8,13,18,23,36,41), extra_css = "border-bottom: 1px solid;")
  }
  
  return(table_raw)
}



#' Closed adherence sextant
#'
#' @description 
#' This function visualizes the treatment characteristics per protocol and assignment for Sextant for
#' each treatment group. 
#' 
#' NOTE: This is a closed version of adherence_sextant, request if adherence_sextant is present in your study. See adherence_sextant for more information.
#'
#' @param analytic This is the analytic data set that must include adherence_to_intervention_dwc,
#' adherence_to_intervention_post_dwc, adherence_to_no_other_antibiotic_dwc, treatment_arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_adherence_sextant("Replace with Analytic Tibble")
#' 
closed_adherence_sextant <- function(analytic, footnotes=NULL){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("treatment_arm", "adherence_to_intervention_dwc",
                           "adherence_to_intervention_post_dwc", "adherence_to_no_other_antibiotic_dwc", 
                           "dwc_date", "enrolled"),
    example_types = c("TreatmentArm", "Boolean", "Boolean", "Boolean", 
                      "Date", "Boolean")) 
  
  confirm_stability_of_related_visual('adherence_sextant', '997c66e7a2b52dcd4c8cda00fbadeb4b')
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(treatment_arm==arms[1])
  
  df_b <- analytic %>% 
    filter(treatment_arm==arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4>", arms[1], "</h4><br />",
                  adherence_sextant(df_a),
                  "<h4>", arms[2], "</h4><br />",
                  adherence_sextant(df_b))
  } else{
    out <- paste0("<h4>", arms[1], "</h4><br />",
                  adherence_sextant(df_a) %>% add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  adherence_sextant(df_b) %>% add_footnote(footnotes, notation="number", escape = FALSE))
  }
  
  return(out)
}


#' Closed characteristics of treatment
#'
#' @description 
#' Closed version of the characteristics_treatment function; see its documentation for details.
#'
#' @param analytic analytic data set that must study_id, enrolled, df_date, df_plat_surgical_incision, 
#' df_pil_surgical_incision, df_number_procedures, adherence_to_intervention, treatment_arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_characteristics_treatment("Replace with Analytic Tibble")
#' 
closed_characteristics_treatment <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("treatment_arm", "enrolled", "df_date", "df_plat_surgical_incision",
                           "df_pil_surgical_incision", "df_number_procedures", "adherence_to_intervention"),
    example_types = c('TreatmentArm', 'Boolean', 'Date', 'Category-NS', 'Category-NS', 'Number-U2', 'Boolean'))
  
  confirm_stability_of_related_visual('characteristics_treatment', '7e2e0c4c9388ed93a37880c805cebac1')
  
  inner_characteristics_treatment <- function(df){
    total <- sum(df$enrolled, na.rm=T)
    df_total <- sum(!is.na(df$df_date))
    
    df_complete <- data.frame(type = 'Patients with Definitive Fixation Data Complete', percentage = format_count_percent(df_total, total))
    
    plat <- sum(!is.na(df$df_plat_surgical_incision))
    pil <- sum(!is.na(df$df_pil_surgical_incision))
    
    avg_stages <- df %>% 
      filter(!is.na(df_date)) %>% 
      summarize(type = 'Mean Stages (SD)', percentage = format_mean_sd(df_number_procedures))
    
    stages <- df %>% 
      filter(!is.na(df_date)) %>% 
      count(df_number_procedures) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, df_total)) %>% 
      select(-number) %>% 
      rename(type = df_number_procedures) 
    
    plat_incisions <- df %>%
      filter(!is.na(df_date)) %>% 
      mutate(plat_incisions = str_count(df_plat_surgical_incision, ";") + 1) %>% 
      summarize(type = paste0('Plateau Fractures (n = ', plat, ")"), percentage = format_mean_sd(plat_incisions))
    
    pil_incisions <- df %>%
      filter(!is.na(df_date)) %>% 
      mutate(pil_incisions = str_count(df_pil_surgical_incision, ";") + 1) %>% 
      summarize(type = paste0('Pilon Fractures (n = ', pil, ")"), percentage = format_mean_sd(pil_incisions))
    
    adherence <- df %>% 
      filter(!is.na(df_date)) %>% 
      mutate(adherence_to_intervention = as.character(adherence_to_intervention)) %>%
      mutate(adherence_to_intervention = replace_na(adherence_to_intervention, 'Missing')) %>% 
      mutate(type = recode(adherence_to_intervention, 'TRUE' = "Yes", 
                           'FALSE' = 'No')) %>% 
      count(type) %>% 
      rename(number = n) %>% 
      mutate(percentage = format_count_percent(number, df_total)) %>% 
      select(-number) %>% 
      arrange(factor(type, levels = c('Yes', 'No', 'Missing')))
    
    df_final <- rbind(df_complete, avg_stages, stages, plat_incisions, pil_incisions, adherence)
    
    df_final
  }
  
  df_all <- analytic %>% 
    select(study_id, enrolled, df_date, df_plat_surgical_incision, df_pil_surgical_incision, df_number_procedures, adherence_to_intervention, treatment_arm) %>% 
    filter(enrolled)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df_all %>% filter(treatment_arm == arms[1])
  df_b <- df_all %>% filter(treatment_arm == arms[2])
  
  all <- inner_characteristics_treatment(df_all) %>% 
    mutate(pall = percentage)
  a <- inner_characteristics_treatment(df_a) %>% 
    mutate(pa = percentage)
  b <- inner_characteristics_treatment(df_b) %>% 
    mutate(pb = percentage)
  
  total <- sum(df_all$enrolled, na.rm = TRUE)
  atot <- sum(df_a$enrolled)
  btot <- sum(df_b$enrolled)
  
  df_table <- cbind(a, b, all) %>% 
    select('type', 'pa', 'pb', 'pall')
  
  n <- nrow(df_table)
  
  cnames <- c(' ', paste0(arms[1], ' (n = ', atot, ')'), paste0(arms[2], ' (n = ', btot, ')'), paste0('Overall (n = ', total, ')'))
  header <- c(1,1,1,1)
  names(header)<-cnames
  
  vis <- kable(df_table, format="html", align='l', col.names = NULL) %>%
    add_header_above(header) %>%  
    pack_rows(index = c(" " = 1, 'Definitive Fixation' = (n-6), 'Number of Incisions [Mean (SD)]' = 2,
                        'Study Treatment Adhering to Protocol' = (3)), label_row_css = "text-align:left") %>% 
    kable_styling("striped", full_width = F, position="left") %>% 
    row_spec(0, extra_css = "border-bottom: 1px solid") %>% 
    row_spec(1, extra_css = 'border-bottom: 1px solid') %>% 
    add_indent(seq(2) + 2)
  
  return(vis)
}

#' Number of Subjects Screened, Eligible, Enrolled and Not Enrolled (Variable Discontinued)
#'
#' @description 
#' Closed version of the enrollment_status_by_site_var_discontinued function; see its documentation for
#' details.
#'
#' @param analytic This is the analytic data set that must include screened, eligible, refused, consented, 
#' enrolled, not_consented, site_certification_date, facilitycode, treatment_arm
#' @param discontinued name of the construct for discontinued status
#' @param discontinued_colname column name for discontinued to appear in visualization like "Adjudicated Discontinued"
#' @param pre_screened name of the construct for pre-screened status defaults to NULL
#' @param pre_screened_eligible name of the construct for pre-screened eligible status defaults to NULL
#' @param only_total hide all the site specific rows
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_enrollment_status_by_site_var_discontinued("Replace with Analytic Tibble")
#' closed_enrollment_status_by_site_var_discontinued("Replace with Analytic Tibble", only_total = TRUE)
#' 
closed_enrollment_status_by_site_var_discontinued <- function(analytic, discontinued="discontinued", 
                                                              discontinued_colname="Discontinued",
                                                              only_total=FALSE, footnotes = NULL){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("eligible", "consented", "enrolled", "randomized",
                           "facilitycode", "discontinued"), 
    example_types = c("Boolean", "Boolean", "Boolean", "Boolean",
                      "FacilityCode", "Boolean"))
  
  #NOTE: USES OPEN VERSION IN A STACKED FORMAT, AUTOMATICALLY SYNCED (2024-05-23)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_a, discontinued=discontinued, discontinued_colname=discontinued_colname, 
                                                             only_total=only_total),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_b, discontinued=discontinued, discontinued_colname=discontinued_colname, 
                                                             only_total=only_total))
  } else{
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_a, discontinued=discontinued, discontinued_colname=discontinued_colname,
                                                             only_total=only_total) %>% 
                    add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_b, discontinued=discontinued, discontinued_colname=discontinued_colname,
                                                             only_total=only_total) %>% 
                    add_footnote(footnotes, notation="number", escape = FALSE))
  }
  
  return(out)
}


#' Closed adherence monitoring by site since 01/01/2024
#'
#' @description Visualizes phase-level treatment non-adherence by site in hospital and at
#' discharge after 01/01/2021, by site.
#' 
#' This is a closed version of ih_and_dc_crossover_monitoring_by_site_cutoff_date, request if ih_and_dc_crossover_monitoring_by_site_cutoff_date is present in your study. 
#' See ih_and_dc_crossover_monitoring_by_site_cutoff_date for more information.
#'
#' @param analytic This is the analytic data set that must include enrolled, df_surg_completed, 
#' ih_discharge_date, adherence_inpatient, adherence_discharge, crossover_inpatient, crossover_discharge, ih_discharge_date_on_time_zero, facilitycode, treatment_arm
#'
#' @return html table
#' @export
#'
#' @examples
#' closed_ih_and_dc_crossover_monitoring_by_site_cutoff_date("Replace with Analytic Tibble")
#' 
closed_ih_and_dc_crossover_monitoring_by_site_cutoff_date <- function(analytic, footnotes = NULL){
  #NOTE: USES OPEN VERSION IN A STACKED FORMAT, AUTOMATICALLY SYNCED (2024-05-23)
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("enrolled", "df_surg_completed", "ih_discharge_date", 
                           "adherence_inpatient", "adherence_discharge", "crossover_inpatient", 
                           "crossover_discharge", "ih_discharge_date_on_time_zero",
                           "facilitycode", "treatment_arm"), 
    example_types = c("Boolean", "Boolean", "Date", 
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean",
                      "FacilityCode", "TreatmentArm"))
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(treatment_arm == arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site_cutoff_date(df_a),
                  "<h4>", arms[2], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site_cutoff_date(df_b))
  } else{
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site_cutoff_date(df_a) %>% add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  ih_and_dc_crossover_monitoring_by_site_cutoff_date(df_b) %>% add_footnote(footnotes, notation="number", escape = FALSE))
  }
  
  return(out)
}


#' Expected visit status for Overall Followup
#'
#' @description Visualizes the designated overall form(s) for a 
#' given study, as designated in the respective followup_data long file 
#' and organizes them by detected levels of followup periods. 
#' 
#' The function separates the data for the two study groups by treatment arm.
#' 
#' This is a closed version of expected_and_followup_visit_overall, request if expected_and_followup_visit_overall is present in your study. 
#' See expected_and_followup_visit_overall for more information.
#'
#' @param analytic This is the analytic data set that must include study_id, followup_data, treatment_arm
#' @param footnotes optional footnote text added below the table
#' @param pretty_cols optional display names for the followup period columns, shown as a header above that period's two arm columns
#'
#' @return html table
#' @export
#'
#' @examples
#' closed_expected_and_followup_visit_overall("Replace with Analytic Tibble")
#' 
closed_expected_and_followup_visit_overall <- function(analytic, footnotes = NULL, pretty_cols = c()){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("followup_data","treatment_arm"),
    example_types = c("(';', ',')FollowupPeriod|FollowupPeriod|Form|FollowupStatus|Date",
                      "Boolean")) 
  
  confirm_stability_of_related_visual('expected_and_followup_visit_overall', '3899aae0a055a8c38e6a4aa469aeeee9')
  
  pull <- analytic %>% 
    select(study_id, followup_data, treatment_arm) %>% 
    unzip_long_file(followup_data, into = c('redcap_event_name', 'followup_period', 'form', 'status', 'form_dates'),
                    row_sep = ";", col_sep = ",") %>% 
    mutate(status = as.character(status)) %>% 
    mutate(across(where(is.character), ~ na_if(.x, "NA")))
  
  # The two arm labels come from treatment_arm (sorted). With only one arm, a
  # fake arm is added and its column is filled with "." at the end.
  arm_info <- closed_arms_with_fake(analytic$treatment_arm)
  arms <- arm_info$arms
  fake_arm_added <- arm_info$fake_arm_added
  fake_arm <- arm_info$fake_arm

  df_a <- pull %>%
    filter(treatment_arm == arms[1])
  df_b <- pull %>%
    filter(treatment_arm == arms[2])
  
  fu_levels <- pull$followup_period %>% unique()
  fu_levels <- fu_levels[!is.na(fu_levels)]

  split_arm <- setNames(list(c(), c()), arms)
  
  arm_statuses <- function(df) {
    result_list <- list()
    for (i in fu_levels) {
      result <- df %>% 
        filter(followup_period == i,
               form == 'Overall') %>% 
        select(study_id, status) %>%
        filter(!is.na(status)) %>% 
        separate_rows(status, sep = ': ') %>% 
        count(status) %>% 
        rename(!!i := n)
      
      result_list[[i]] <- result
    }
    
    combined <- Reduce(function(x, y) full_join(x, y, by = "status"), result_list) %>%
      mutate(status = tools::toTitleCase(as.character(status))) %>%
      mutate(status = ifelse(status == 'Not_started', 'Not Started', status)) %>% 
      mutate(status = as.character(status))
    
    df_empty <- data.frame('status' = c("Not Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 'Incomplete'))
    
    final_raw <- left_join(df_empty, combined, by = 'status') %>% 
      mutate(across(everything(), ~replace_na(., 0)))
    
    summed_statuses <- c("Complete", "Incomplete", "Missed", "Not Started")
    
    expected_row <- final_raw %>%
      filter(status %in% summed_statuses) %>%
      summarize(across(-status, \(x) sum(x, na.rm = TRUE))) %>%
      mutate(status = "Expected") %>%
      select(status, everything())
    
    final_pre_pct <- rbind(expected_row, final_raw)
    
    divisor_expected <- final_pre_pct[1, -1] %>% as.numeric()
    names(divisor_expected) <- names(final_pre_pct)[-1]
    divisor_complete <- final_pre_pct[3, -1] %>% as.numeric()
    names(divisor_complete) <- names(final_pre_pct)[-1]
    
    top <- final_pre_pct %>% 
      slice_head(n=3) %>%
      slice_tail(n=1) %>% 
      mutate(across(-status, 
                    ~ format_count_percent(., divisor_expected[cur_column()]),
                    .names = "{.col}"))
    
    bottom <- final_pre_pct %>% 
      slice_tail(n=3) %>% 
      mutate(across(-status, 
                    ~ format_count_percent(., divisor_expected[cur_column()]),
                    .names = "{.col}"))
    
    middle <- final_pre_pct %>% 
      slice_head(n=5) %>% 
      slice_tail(n=2) %>% 
      mutate(across(-status, 
                    ~ format_count_percent(., divisor_complete[cur_column()]),
                    .names = "{.col}"))
    
    not_expected <- final_pre_pct %>%
      slice_head(n=2) %>%
      slice_tail(n=1)
    
    final_last <- rbind(not_expected, expected_row, top, middle, bottom) %>%       
      rename(Status = status)
    
    final_last
  }
  
  a_statuses <- arm_statuses(df_a)
  b_statuses <- arm_statuses(df_b) %>%
    select(all_of(colnames(a_statuses)))

  period_cols <- colnames(a_statuses)[-1]
  if (length(pretty_cols) > 0) {
    period_cols <- pretty_cols
  }

  if (fake_arm_added) {
    if (fake_arm == arms[1]) {
      a_statuses[, -1] <- "."
    } else {
      b_statuses[, -1] <- "."
    }
  }

  # One column per arm under each followup period: period A, period B, next period A, ...
  n_periods <- length(period_cols)
  combined_statuses <- a_statuses["Status"]
  for (i in seq_len(n_periods)) {
    combined_statuses[[paste0("a_", i)]] <- a_statuses[[i + 1]]
    combined_statuses[[paste0("b_", i)]] <- b_statuses[[i + 1]]
  }

  vis <- kable(combined_statuses, format = "html", align = 'l',
               col.names = c('Status', rep(arms, n_periods))) %>%
    add_indent(c(4, 5)) %>%
    add_header_above(setNames(c(1, rep(2, n_periods)), c(' ', period_cols))) %>%
    kable_styling("striped", full_width = F, position = 'left')

  if (!is.null(footnotes)) {
    vis <- add_footnote(vis, footnotes)
  }
  
  return(vis)
}


#' Closed Fracture Characteristics
#'
#' @description 
#' This is the closed version of the fracture_characteristics function; see its documentation for details.
#'
#' @param analytic analytic data set that must include study_id, enrolled, fracture_type, injury_gustilo,
#' treatment_arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_fracture_characteristics("Replace with Analytic Tibble")
#' 
closed_fracture_characteristics <- function(analytic){
  confirm_stability_of_related_visual('fracture_characteristics', 'fcc25c2806c7d9f9a469ec62ab6481b1')
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("enrolled", "fracture_type", "injury_gustilo", "injury_classification_tscherne",
                           "treatment_arm"), 
    example_types = c("Boolean", "NamedCategory['Tibial Plateau' 'Tibial Pilon' 'Tibial Shaft' 'Fibula' 'Unknown']", 
                      "NamedCategory['I' 'II' 'IIIA']", "NamedCategory['C0' 'CI' 'CII' 'CIII']",
                      "TreatmentArm"))
  
  inner_fracture_characteristics <- function(df) {
    total <- sum(df$enrolled)
    closed_total <- sum(df$closed)
    open_total <- sum(df$open)
    closed <- data.frame(type = 'Closed Fracture', percentage = format_count_percent(closed_total, total))
    open <- data.frame(type = 'Open Fracture', percentage = format_count_percent(open_total, total))
    
    fracture_type <- df %>%
      mutate(fracture_type = replace_na(fracture_type, "Unknown")) %>%
      separate_rows(fracture_type, sep = ";") %>% 
      group_by(fracture_type) %>%
      summarize(n = n()) %>%
      mutate(percentage = format_count_percent(n, sum(n))) %>%
      rename(type = fracture_type) %>%
      select(-n) %>%
      arrange(factor(type, levels = c('Tibial Plateau', 'Tibial Pilon', 'Tibial Shaft', 'Fibula', 'Unknown')))
    
    tscherne <- df %>% 
      filter(closed) %>% 
      group_by(injury_classification_tscherne) %>% 
      mutate(injury_classification_tscherne = recode(injury_classification_tscherne, 'C0' ='Tscherne Grade 0',
                                                     'CI' = 'Tscherne Grade 1',
                                                     'CII' = 'Tscherne Grade 2',
                                                     'CIII' = 'Tscherne Grade 3')) %>% 
      count(injury_classification_tscherne) %>% 
      mutate(percentage = format_count_percent(n, closed_total)) %>% 
      rename(type = injury_classification_tscherne) %>% 
      select(-n) %>% 
      arrange(factor(type, levels = c("Tscherne Grade 0","Tscherne Grade 1","Tscherne Grade 2","Tscherne Grade 3","N/A (low velocity GSW)")))
    
    gustilo <- df %>% 
      filter(open) %>% 
      group_by(injury_gustilo) %>% 
      mutate(injury_gustilo = recode(injury_gustilo, 'I' = 'Gustilo Type I',
                                     'II' = 'Gustilo Type II',
                                     'IIIA' = 'Gustilo Type IIIa')) %>% 
      count(injury_gustilo) %>% 
      mutate(percentage = format_count_percent(n, open_total)) %>% 
      rename(type = injury_gustilo) %>% 
      select(-n) %>% 
      arrange(factor(type, levels = c('I' = 'Gustilo Type I','II' = 'Gustilo Type II','III' = 'Gustilo Type IIIa')))
    
    df_final <- rbind(fracture_type, closed, tscherne, open, gustilo)
    
    df_final
  }
  
  df <- analytic %>%
    select(study_id, enrolled, fracture_type, injury_gustilo, injury_classification_tscherne, treatment_arm) %>%
    filter(enrolled) %>%
    mutate(closed = ifelse(!is.na(injury_classification_tscherne), TRUE, FALSE)) %>%
    mutate(open = ifelse(!is.na(injury_gustilo), TRUE, FALSE))
  
  total <- sum(df$enrolled)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1])
  df_b <- df %>% filter(treatment_arm == arms[2])
  
  df_final_a <- inner_fracture_characteristics(df_a)
  df_final_b <- inner_fracture_characteristics(df_b)
  df_final_full <- inner_fracture_characteristics(df)
  
  df_table <- full_join(df_final_a, df_final_b, by = "type") %>%
    left_join(df_final_full %>% ungroup() %>% mutate(n=row_number()), by = "type") %>%
    arrange(n) %>% 
    select(-n) %>% 
    mutate(percentage.y = ifelse(is.na(percentage.y), '0 (0%)', percentage.y)) %>% 
    mutate(percentage.x = ifelse(is.na(percentage.x), '0 (0%)', percentage.x)) %>% 
    select(type, percentage.x, percentage.y, percentage)
  
  cnames <- c(' ', paste0(arms[1], ' (n=', sum(df_a$enrolled), ')'),
              paste0(arms[2], ' (n=', sum(df_b$enrolled), ')'),
              paste0('Overall (n=', total, ')'))
  header <- c(1,1,1,1)
  names(header) <- cnames
  
  n_closed <- nrow(df_table %>% filter(str_detect(type, "Closed Fracture")))
  n_open <- nrow(df_table %>% filter(str_detect(type, "Open Fracture")))
  n_frac <- nrow(df_table %>% filter(str_detect(type, "Tibial")|str_detect(type, 'Unknown') | str_detect(type, 'Fibula')))
  n_tscherne <- nrow(df_table %>% filter(str_detect(type, "Tscherne")))
  n_gustilo <- nrow(df_table %>% filter(str_detect(type, "Type")))
  
  vis <- kable(df_table, format="html", align='l',  col.names = cnames) %>%
    pack_rows(index = c('Fractured Bone' = n_frac,
                        'Fracture Type' = (n_closed + n_tscherne + n_open + n_gustilo)),
              label_row_css = "text-align:left") %>%
    add_indent(c(seq(n_tscherne) + n_frac + n_closed, seq(n_gustilo) + n_frac + n_closed + n_open + n_tscherne)) %>%
    kable_styling("striped", full_width = F, position="left")
  
  return(vis)
}



#' Closed Followup Data Single Form and Timepoint By Site
#'
#' @description Visualizes the designated followup form status across all sites, 
#' for a single timepoint and separated by the treatment_arm variable
#' 
#' This is a closed version of followup_form_at_timepoint_by_site, request if followup_form_at_timepoint_by_site is present in your study. 
#' See followup_form_at_timepoint_by_site for more information.
#'
#' @param analytic This is the analytic data set that must include study_id, followup_data, treatment_arm
#' @param timepoint the point in time to be considered in the visualization
#' @param form_selection the form to be considered in the visualization
#' @param name optional argument for changing the name of the followup form, for aesthetic use
#'
#' @return html table
#' @export
#'
#' @examples
#' closed_followup_form_at_timepoint_by_site("Replace with Analytic Tibble")
#' 
closed_followup_form_at_timepoint_by_site <- function(analytic, timepoint, form_selection, name = NULL){
  confirm_stability_of_related_visual('followup_form_at_timepoint_by_site', 'e505710b726380fb126ce4fdf48fb551')
  analytic <- if_needed_generate_example_data(analytic, 
                                              example_constructs = c('facilitycode', "followup_data", "treatment_arm"), 
                                              example_types = c('FacilityCode', "(';new_row: ', '|')FollowupPeriod|FollowupPeriod|Form|FollowupStatus|Date", 'TreatmentArm'))
  
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("facilitycode", "followup_data", "treatment_arm"), 
    example_types = c("FacilityCode", "(';', ',')Period|Period|Form|Status|Date",
                      "TreatmentArm"))
  
  
  df <- analytic %>%
    select(study_id, facilitycode, followup_data, treatment_arm) %>% 
    unzip_long_file(followup_data, into = c('redcap_event_name', 'followup_period', 'form', 'status', 'form_dates'),
                    row_sep = ";", col_sep = ",") %>% 
    mutate_all(na_if, 'NA')
  
  df <- df %>%
    mutate(status = gsub('_', ' ', status)) %>%
    mutate(status = tools::toTitleCase(status))
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1]) %>% select(-treatment_arm)
  df_b <- df %>% filter(treatment_arm == arms[2]) %>% select(-treatment_arm)
  df <- df %>% select(-treatment_arm)
  
  inner_per_treatment_arm <- function(df) {
    form_collected <- function(form_selection, facility = 'TOTAL'){
      if (facility!='TOTAL') {
        df <- df %>%
          filter(facilitycode == facility)
      }
      
      result <- df %>% 
        filter(followup_period == timepoint,
               form == form_selection) %>% 
        select(study_id, status) %>%
        filter(!is.na(status)) %>% 
        separate_rows(status, sep = ': ') %>% 
        count(status) %>% 
        rename(!!form_selection := n)
      
      df_empty <- data.frame('status' = c("Not Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 'Incomplete'))
      
      final_raw <- left_join(df_empty, result, by = 'status') %>% 
        mutate(across(everything(), ~replace_na(., 0)))
      
      summed_statuses <- c("Complete", "Incomplete", "Missed", "Not Started")
      
      expected_row <- final_raw %>%
        filter(status %in% summed_statuses) %>%
        summarize(across(-status, sum, na.rm = TRUE)) %>%
        mutate(status = "Expected") %>%
        select(status, everything())
      
      final_pre_pct <- rbind(expected_row, final_raw)
      
      divisor_expected <- final_pre_pct[1, -1] %>% as.numeric()
      names(divisor_expected) <- names(final_pre_pct)[-1]
      divisor_complete <- final_pre_pct[3, -1] %>% as.numeric()
      names(divisor_complete) <- names(final_pre_pct)[-1]
      
      top <- final_pre_pct %>% 
        slice_head(n=3) %>%
        slice_tail(n=1) %>% 
        mutate(across(-status, 
                      ~ format_count_percent(., divisor_expected[cur_column()]),
                      .names = "{.col}"))
      
      bottom <- final_pre_pct %>% 
        slice_tail(n=3) %>% 
        mutate(across(-status, 
                      ~ format_count_percent(., divisor_expected[cur_column()]),
                      .names = "{.col}"))
      
      middle <- final_pre_pct %>% 
        slice_head(n=5) %>% 
        slice_tail(n=2) %>% 
        mutate(across(-status, 
                      ~ format_count_percent(., divisor_complete[cur_column()]),
                      .names = "{.col}"))
      
      not_expected_row <- final_pre_pct %>%
        slice_head(n=2) %>%
        slice_tail(n=1)
      
      out <- rbind(not_expected_row, expected_row, top, middle, bottom) %>%         
        rename(Status = status) %>%
        pivot_wider(values_from = -Status, names_from = Status) %>%
        mutate(Facility = facility) %>%
        select(Facility, everything())
      out
    }
    
    facilities <- df %>%
      pull(facilitycode) %>%
      unique()
    facilities <- c('TOTAL', facilities)
    facilities <- facilities[!is.na(facilities)]
    
    form_df <- tibble()
    for (code in facilities) {
      form_df <- bind_rows(form_df, form_collected(form_selection, code))
    }
    
    form_df <- form_df %>%
      filter(!is.na(Facility)&Facility!='NA')
    
    form_df
  }
  
  df_a_collected <- inner_per_treatment_arm(df_a)
  df_b_collected <- inner_per_treatment_arm(df_b)
  total_collected <- inner_per_treatment_arm(df)
  
  full_collected <- rbind(df_a_collected, df_b_collected, total_collected)
  
  header <- c(1,8)
  names(header) <- c(' ', ifelse(is.null(name),
                                 paste0(form_selection, ' Status at ', timepoint, ' Period'),
                                 paste0(name, ' Status at ', timepoint, ' Period')))
  
  
  vis <- kable(full_collected, format="html", align='l') %>%
    add_header_above(header) %>%
    pack_rows(index = c(setNames(nrow(df_a_collected), arms[1]),
                        setNames(nrow(df_b_collected), arms[2]),
                        'Total' = nrow(total_collected)),
              label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = F, position='left')
  
  return(vis)
}


#' Closed Followup Data Single Form All Timepoints By Site
#'
#' @description 
#' Closed version of the followup_form_all_timepoints_by_site function, see its documentation for 
#' details.
#'
#' @param analytic This is the analytic data set that must include study_id, followup_data, treatment_arm
#' @param form_selection the form to be considered in the visualization
#' @param included_columns the statuses you want data for. Defaults to all statuses.
#' @param footnotes optional argument for adding footnote text
#'
#' @export
#'
#' @examples
#' closed_followup_form_all_timepoints_by_site("Replace with Analytic Tibble", form_selection = "Form 2")
#' closed_followup_form_all_timepoints_by_site("Replace with Analytic Tibble", form_selection = "Form 2", included_columns = c("Complete", "Incomplete"))
#' closed_followup_form_all_timepoints_by_site("Replace with Analytic Tibble", form_selection = "Form 2", footnotes = "Test footnote: lorem ipsum dolor")
#' 
closed_followup_form_all_timepoints_by_site <- function(analytic, form_selection = 'Overall', 
                                                        included_columns=c("Not Expected", "Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 'Incomplete'),
                                                        footnotes = NULL){
  confirm_stability_of_related_visual('followup_form_all_timepoints_by_site', 'ca5da2e4e34734d5bf41885f5167b401')
  analytic <- if_needed_generate_example_data(analytic, 
                                          example_constructs = c('facilitycode', "followup_data", "treatment_arm"), 
                                          example_types = c('FacilityCode', "(';', ',')FollowupPeriod|FollowupPeriod|Form|FollowupStatus|Date", 
                                                            'TreatmentArm'))
  
  df <- analytic %>%
    select(study_id, facilitycode, followup_data, treatment_arm) %>% 
    unzip_long_file(followup_data, into = c('redcap_event_name', 'followup_period', 'form', 'status', 'form_dates'),
                    row_sep = ";", col_sep = ",") %>% 
    mutate_all(na_if, 'NA')
  
  df <- df %>%
    mutate(status = gsub('_', ' ', status)) %>%
    mutate(status = tools::toTitleCase(status))
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1]) %>% select(-treatment_arm)
  df_b <- df %>% filter(treatment_arm == arms[2]) %>% select(-treatment_arm)
  df <- df %>% select(-treatment_arm)
  
  inner_per_treatment_arm <- function(df) {
    form_collected <- function(form_selection, timepoint, facility = 'TOTAL'){
      if (facility!='TOTAL') {
        df <- df %>%
          filter(facilitycode == facility)
      }
      
      result <- df %>% 
        filter(followup_period == timepoint,
               form == form_selection) %>% 
        select(study_id, status) %>%
        filter(!is.na(status)) %>% 
        separate_rows(status, sep = ': ') %>% 
        count(status) %>% 
        rename(!!form_selection := n)
      
      df_empty <- data.frame('status' = c("Not Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 'Incomplete'))
      
      final_raw <- left_join(df_empty, result, by = 'status') %>% 
        mutate(across(everything(), ~replace_na(., 0)))
      
      summed_statuses <- c("Complete", "Incomplete", "Missed", "Not Started")
      
      expected_row <- final_raw %>%
        filter(status %in% summed_statuses) %>%
        summarize(across(-status, sum, na.rm = TRUE)) %>%
        mutate(status = "Expected") %>%
        select(status, everything())
      
      final_pre_pct <- rbind(expected_row, final_raw)
      
      divisor_expected <- final_pre_pct[1, -1] %>% as.numeric()
      names(divisor_expected) <- names(final_pre_pct)[-1]
      divisor_complete <- final_pre_pct[3, -1] %>% as.numeric()
      names(divisor_complete) <- names(final_pre_pct)[-1]
      
      top <- final_pre_pct %>% 
        slice_head(n=3) %>%
        slice_tail(n=1) %>% 
        mutate(across(-status, 
                      ~ format_count_percent(., divisor_expected[cur_column()]),
                      .names = "{.col}"))
      
      bottom <- final_pre_pct %>% 
        slice_tail(n=3) %>% 
        mutate(across(-status, 
                      ~ format_count_percent(., divisor_expected[cur_column()]),
                      .names = "{.col}"))
      
      middle <- final_pre_pct %>% 
        slice_head(n=5) %>% 
        slice_tail(n=2) %>% 
        mutate(across(-status, 
                      ~ format_count_percent(., divisor_complete[cur_column()]),
                      .names = "{.col}"))
      
      not_expected_row <- final_pre_pct %>%
        slice_head(n=2) %>%
        slice_tail(n=1)
      
      out <- rbind(not_expected_row, expected_row, top, middle, bottom) %>%         
        rename(Status = status) %>%
        pivot_wider(values_from = -Status, names_from = Status) %>%
        mutate(Facility = facility) %>%
        select(Facility, everything())
      out
    }
    
    facilities <- df %>%
      pull(facilitycode) %>%
      unique()
    facilities <- c('TOTAL', facilities)
    facilities <- facilities[!is.na(facilities)]
    
    form_df <- tibble(
      Facility = facilities
    )
    for (timepoint in timepoints) {
      period_df <- tibble()
      for (code in facilities) {
        period_df <- bind_rows(period_df, form_collected(form_selection, timepoint, code))
      }
      form_df <- full_join(form_df, period_df, by = 'Facility')
    }
    
    form_df <- form_df %>%
      filter(!is.na(Facility)&Facility!='NA')
    colnames(form_df) <- c('Facility', rep(c("Not Expected", "Expected", "Complete", "Early", "Late", 'Missed', 
                                             'Not Started', 'Incomplete'), times = length(timepoints)))
    form_df
  }
  
  timepoints <- df %>% 
    filter(form==form_selection) %>% 
    pull(followup_period) %>% 
    unique()
  timepoints <- timepoints[!is.na(timepoints)]
  
  df_a_collected <- inner_per_treatment_arm(df_a)
  df_b_collected <- inner_per_treatment_arm(df_b)
  total_collected <- inner_per_treatment_arm(df)
  
  full_collected <- rbind(df_a_collected, df_b_collected, total_collected)
  
  header <- c(1,rep(8, length(timepoints)))
  names(header) <- c(' ', timepoints)
  
  over_header <- c(1, 8*length(timepoints))
  names(over_header) <- c(' ', paste(form_selection, 'Form Status'))
  
  
  vis <- kable(full_collected, format="html", align='l') %>%
    add_header_above(header) %>%
    add_header_above(over_header) %>%
    pack_rows(index = c(setNames(nrow(df_a_collected), arms[1]),
                        setNames(nrow(df_b_collected), arms[2]),
                        'Total' = nrow(total_collected)),
              label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = F, position='left')
  
  if (!is.null(footnotes)) {
    vis <- add_footnote(vis, footnotes)
  }
  
  return(vis)
}


#' Closed Followup Data Multiple Forms and Single Timepoint By Site
#'
#' @description Visualizes the designated followup form status by site.
#' 
#' This is a closed version of followup_forms_at_timepoint_by_site, request if followup_forms_at_timepoint_by_site is present in your study. 
#' See followup_forms_at_timepoint_by_site for more information.
#'
#' @param analytic This is the analytic data set that must include study_id, followup_data
#' @param timepoint the point in time to be considered in the visualization
#' @param forms the form to be considered in the visualization
#' @param names This is the analytic data set that must include study_id, followup_data
#'
#' @return html table
#' @export
#'
#' @examples
#' closed_followup_forms_at_timepoint_by_site("Replace with Analytic Tibble", "3 Month", c("Form 2", "Form 4"))
#' 
closed_followup_forms_at_timepoint_by_site <- function(analytic, timepoint, forms, names = NULL){
  confirm_stability_of_related_visual('followup_forms_at_timepoint_by_site', 'f1e3f03df378ca69d2cc94af30b009d9')
  analytic <- if_needed_generate_example_data(analytic, 
                                              example_constructs = c('facilitycode', "followup_data", "treatment_arm"), 
                                              example_types = c('FacilityCode', "(';', ',')FollowupPeriod|FollowupPeriod|Form|FollowupStatus|Date", 
                                                                'TreatmentArm'))
  
  df <- analytic %>%
    select(study_id, facilitycode, followup_data, treatment_arm) %>% 
    unzip_long_file(followup_data, into = c('redcap_event_name', 'followup_period', 'form', 'status', 'form_dates'),
                    row_sep = ";", col_sep = ",") %>% 
    mutate_all(na_if, 'NA')
  
  df <- df %>%
    mutate(status = gsub('_', ' ', status)) %>%
    mutate(status = tools::toTitleCase(status))
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1]) %>% select(-treatment_arm)
  df_b <- df %>% filter(treatment_arm == arms[2]) %>% select(-treatment_arm)
  df <- df %>% select(-treatment_arm)
  
  inner_per_treatment_arm <- function(df){  
    output <- tibble(
      Facility = c('TOTAL', unique(df$facilitycode))
    )
    
    for (form_selection in forms) {
      form_collected <- function(form_selection, facility = 'TOTAL'){
        if (facility!='TOTAL') {
          df <- df %>%
            filter(facilitycode == facility)
        }
        
        result <- df %>% 
          filter(followup_period == timepoint,
                 form == form_selection) %>% 
          select(study_id, status) %>%
          filter(!is.na(status)) %>% 
          separate_rows(status, sep = ': ') %>% 
          count(status) %>% 
          rename(!!form_selection := n)
        
        df_empty <- data.frame('status' = c("Not Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 'Incomplete'))
        
        final_raw <- left_join(df_empty, result, by = 'status') %>% 
          mutate(across(everything(), ~replace_na(., 0)))
        
        summed_statuses <- c("Complete", "Incomplete", "Missed", "Not Started")
        
        expected_row <- final_raw %>%
          filter(status %in% summed_statuses) %>%
          summarize(across(-status, sum, na.rm = TRUE)) %>%
          mutate(status = "Expected") %>%
          select(status, everything())
        
        final_pre_pct <- rbind(expected_row, final_raw)
        
        divisor_expected <- final_pre_pct[1, -1] %>% as.numeric()
        names(divisor_expected) <- names(final_pre_pct)[-1]
        divisor_complete <- final_pre_pct[3, -1] %>% as.numeric()
        names(divisor_complete) <- names(final_pre_pct)[-1]
        
        top <- final_pre_pct %>% 
          slice_head(n=3) %>%
          slice_tail(n=1) %>% 
          mutate(across(-status, 
                        ~ format_count_percent(., divisor_expected[cur_column()]),
                        .names = "{.col}"))
        
        bottom <- final_pre_pct %>% 
          slice_tail(n=3) %>% 
          mutate(across(-status, 
                        ~ format_count_percent(., divisor_expected[cur_column()]),
                        .names = "{.col}"))
        
        middle <- final_pre_pct %>% 
          slice_head(n=5) %>% 
          slice_tail(n=2) %>% 
          mutate(across(-status, 
                        ~ format_count_percent(., divisor_complete[cur_column()]),
                        .names = "{.col}"))
        
        not_expected_row <- final_pre_pct %>%
          slice_head(n=2) %>%
          slice_tail(n=1)
        
        out <- rbind(not_expected_row, expected_row, top, middle, bottom) %>%
          rename(Status = status) %>%
          pivot_wider(values_from = -Status, names_from = Status) %>%
          mutate(Facility = facility) %>%
          select(Facility, everything())
        out
      }
      
      facilities <- df %>%
        pull(facilitycode) %>%
        unique()
      facilities <- c('TOTAL', facilities)
      facilities <- facilities[!is.na(facilities)]
      
      form_df <- tibble()
      for (code in facilities) {
        form_df <- bind_rows(form_df, form_collected(form_selection, code))
      }
      output <- full_join(output, form_df, by = 'Facility') %>%
        filter(!is.na(Facility)&Facility!='NA')
    }
    output
  }
  
  df_a_collected <- inner_per_treatment_arm(df_a)
  df_b_collected <- inner_per_treatment_arm(df_b)
  total_collected <- inner_per_treatment_arm(df)
  
  full_collected <- rbind(df_a_collected, df_b_collected, total_collected)
  
  cols <- c('Facility', rep(c("Not Expected", "Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 
                              'Incomplete'), times = length(forms)))
  colnames(full_collected) <- cols
  
  header <- c(1,rep(8, length(forms)))
  if (is.null(names)) {
    header_names <- c(' ', paste0(forms, ' Status at ', timepoint, ' Period'))
  } else {
    header_names <- c(' ', paste0(names, ' Status at ', timepoint, ' Period'))
  }
  
  names(header) <- header_names
  
  vis <- kable(full_collected, format="html", align='l') %>%
    add_header_above(header) %>%
    pack_rows(index = c(setNames(nrow(df_a_collected), arms[1]),
                        setNames(nrow(df_b_collected), arms[2]),
                        'Total' = nrow(total_collected))) %>%
    kable_styling("striped", full_width = F, position='left')
  
  return(vis)
}


#' Closed Followup Data Multiple Forms and All Timepoints
#'
#' @description Returns the designated followup forms status at a specified range of timepoints, not 
#' specified by site, separated vertically by treatment_arm
#'
#' @param analytic This is the analytic data set that must include study_id, followup_data, treatment_arm
#' @param forms followup forms to output, as found in the followup_data construct
#' @param timepoints timepoints to output, as found in the followup_data construct
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_followup_forms_all_timepoints("Replace with Analytic Tibble")
#' 
closed_followup_forms_all_timepoints <- function(analytic, forms = NULL, timepoints = NULL, vertical = TRUE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('facilitycode', "followup_data", "treatment_arm"), 
    example_types = c('FacilityCode', "(';', ',')FollowupPeriod|FollowupPeriod|Form|FollowupStatus|Date", "TreatmentArm"))
  
  confirm_stability_of_related_visual('followup_forms_all_timepoints', '5721c91c5337d6b9cc85ff976186750b')
  
  df <- analytic %>%
    select(study_id, facilitycode, followup_data, treatment_arm) %>% 
    unzip_long_file(followup_data, into = c('redcap_event_name', 'followup_period', 'form', 'status', 'form_dates'),
                    row_sep = ";", col_sep = ",") %>% 
    mutate_all(na_if, 'NA')
  
  df <- df %>%
    mutate(status = gsub('_', ' ', status)) %>%
    mutate(status = tools::toTitleCase(status))
  
  if (is.null(forms)) {
    forms <- df %>%
      pull(form) %>%
      unique()
    forms <- forms[!is.na(forms)]
  }
  if (is.null(timepoints)) {
    timepoints <- df %>%
      pull(followup_period) %>%
      unique()
    timepoints <- timepoints[!is.na(timepoints)]
  }
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1]) %>% select(-treatment_arm)
  df_b <- df %>% filter(treatment_arm == arms[2]) %>% select(-treatment_arm)
  df_all <- df %>% select(-treatment_arm)
  
  per_form <- function(form_name, in_df) {
    
    form_df <- in_df %>%
      filter(form==form_name)
    
    if (nrow(form_df)==0) {
      stop('function call asks for form not in followup_data construct!')
    }
    
    fu_levels <- timepoints
    
    result_list <- list()
    
    for (i in fu_levels) {
      result <- form_df %>% 
        filter(followup_period == i) %>% 
        select(study_id, status) %>%
        filter(!is.na(status)) %>% 
        separate_rows(status, sep = ': ') %>% 
        count(status) %>% 
        rename(!!i := n)
      
      result_list[[i]] <- result
    }
    
    combined <- Reduce(function(x, y) full_join(x, y, by = "status"), result_list) %>%
      mutate(status = tools::toTitleCase(status)) %>%
      mutate(status = ifelse(status == 'Not_started', 'Not Started', status))
    
    form_df_empty <- data.frame('status' = c("Not Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 'Incomplete'))
    
    final_raw <- left_join(form_df_empty, combined, by = 'status') %>% 
      mutate(across(everything(), ~replace_na(., 0)))
    
    summed_statuses <- c("Complete", "Incomplete", "Missed", "Not Started")
    
    expected_row <- final_raw %>%
      filter(status %in% summed_statuses) %>%
      summarize(across(-status, sum, na.rm = TRUE)) %>%
      mutate(status = "Expected") %>%
      select(status, everything())
    
    final_pre_pct <- rbind(expected_row, final_raw)
    
    divisor_expected <- final_pre_pct[1, -1] %>% as.numeric()
    names(divisor_expected) <- names(final_pre_pct)[-1]
    divisor_complete <- final_pre_pct[3, -1] %>% as.numeric()
    names(divisor_complete) <- names(final_pre_pct)[-1]
    
    top <- final_pre_pct %>% 
      slice_head(n=3) %>%
      slice_tail(n=2) %>% 
      mutate(across(-status, 
                    ~ format_count_percent(., divisor_expected[cur_column()]),
                    .names = "{.col}"))
    
    bottom <- final_pre_pct %>% 
      slice_tail(n=3) %>% 
      mutate(across(-status, 
                    ~ format_count_percent(., divisor_expected[cur_column()]),
                    .names = "{.col}"))
    
    middle <- final_pre_pct %>% 
      slice_head(n=5) %>% 
      slice_tail(n=2) %>% 
      mutate(across(-status, 
                    ~ format_count_percent(., divisor_complete[cur_column()]),
                    .names = "{.col}"))
    
    final_last <- rbind(expected_row, top, middle, bottom) %>% 
      rename(Status = status)
    
    final_last
  }
  
  per_group <- function(df) {
    out <- NULL
    for (form_name in forms) {
      if (is.null(out)) {
        out <- per_form(form_name, df)
      } else {
        out <- full_join(out, per_form(form_name, df), by = 'Status')
      }
    }
    out
  }
  
  df_a_collected <- per_group(df_a)
  df_b_collected <- per_group(df_b)
  total_collected <- per_group(df_all)
  
  full_collected <- rbind(df_a_collected, df_b_collected, total_collected)
  
  colnames(full_collected) <- c('Status', rep(timepoints, times = length(forms)))
  header <- c(1, rep(length(timepoints), times = length(forms)))
  names(header) <- c(' ', paste(forms, 'Form Status'))
  
  if (vertical) {
    out_long <- NULL
    i <- 2
    for (package in names(header[-1])) {
      colcount <- as.numeric(header[package]) - 1
      colindex <- i + colcount
      temp_df <- full_collected[i:colindex]
      if (is.null(out_long)) {
        out_long <- temp_df
      } else {
        out_long <- bind_rows(out_long, temp_df)
      }
      i <- colindex + 1
    }
    
    out_long <- out_long %>%
      mutate(across(everything(), ~replace(., is.na(.), "."))) %>%
      mutate(Status = rep(c("Expected", "Not Expected", "Complete", "Early", "Late", 'Missed', 'Not Started', 'Incomplete'), 
                          length(forms)*3)) %>%
      select(Status, everything())
    
    
    unpacked_vis <- kable(out_long, format="html", align='l')  %>%
      kable_styling("striped", full_width = F, position='left')
    
    i <- 1
    for (package in names(header[-1])) {
      vis <- unpacked_vis %>%
        pack_rows(package, i, i + 23) %>%
        pack_rows(arms[1], i, i + 7) %>%
        pack_rows(arms[2], i + 8, i + 15) %>%
        pack_rows('Total', i + 16, i + 23) %>%
        add_indent(c(i+3, i+4, i+12, i+13, i+20, i+21))
      i <- i + 24
    }
  } else if (!vertical) {
    vis <- kable(full_collected, format="html", align='l') %>%
      add_indent(c(4,5,12,13,20,21)) %>%
      add_header_above(header) %>%
      pack_rows(index = c(setNames(nrow(df_a_collected), arms[1]),
                          setNames(nrow(df_b_collected), arms[2]),
                          'Total' = nrow(total_collected))) %>%
      kable_styling("striped", full_width = F, position='left')
  }
  return(vis)
}


#' Closed Generic Characteristics
#'
#' @description 
#' Visualizes basic count statistics for a number of constructs. Missing values are 
#' given the value "Missing."
#' 
#' This is a closed version of generic_characteristics, request if generic_characteristics is present in your study. 
#' See generic_characteristics for more information.
#'
#' @param analytic This is the analytic data set 
#' @param constructs The constructs to run statistics from
#' @param names_vec The names of the constructs in the final visualization. Pass NA to attach a construct to the previous group's header without creating a new top border.
#' @param filter_cols The columns to filter the the data by (for totals and missing counts)
#' @param titlecase Changes construct values to Title Case
#' @param splits Splits the constructs if they are lists like "test_one,test_two" into two rows then counts them
#' @param subcategory_constructs This allows a characteristic to have a construct as a sub category, 
#' must be empty or specify a subcategory construct (or NA) for each construct (length of constructs == length of subcategory_constructs)
#' @param bottom_order_levels A vector of category names (e.g., "Missing", "Refused") to force to the bottom of the table, maintaining their order. Defaults to "Missing".
#' @param mean_sd A vector of construct names. If a construct is included here, it will be displayed as "Mean [SD]" with its calculated values, instead of categorical counts.
#' @param include_overall When TRUE and subcategory_constructs is used, an "All Sites" block computed over every subcategory together is shown before the per-subcategory blocks.
#' @param collapse_other_entries single flag or per-construct vector; TRUE collapses
#' free-text Other entries for that construct before counting - as a whole value for
#' an unsplit construct, and inside the list for a split one
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' generic_characteristics("Replace with Analytic Tibble", constructs="stages", names_vec="Stages")
#' }
closed_generic_characteristics <- function(analytic, constructs = c(), names_vec = c(), 
                                           filter_cols = c("enrolled"), titlecase = FALSE, splits=NULL,
                                           subcategory_constructs = c(), bottom_order_levels = c("Missing"),
                                           mean_sd = c(), include_overall = FALSE,
                                           collapse_other_entries = FALSE){
  confirm_stability_of_related_visual('generic_characteristics', '10b0d14ace6fca7a516ef7657e90fcc9')

  out <- NULL
  # The two arm labels come from treatment_arm (sorted). With only one arm, a
  # fake arm is added and its column is filled with "." at the end.
  arm_info <- closed_arms_with_fake(analytic$treatment_arm)
  arms <- arm_info$arms
  fake_arm_added <- arm_info$fake_arm_added
  fake_arm <- arm_info$fake_arm

  index_vec <- c()
  sub_index_vec <- c()
  sub_bold_index_vec <- c()
  has_border <- c()
  
  if(is.null(splits)){
    splits <- rep(NA, length(constructs))
  } else{
    if(length(splits) == 1) {
      splits <- rep(splits, length(constructs))
    }
  }

  if(length(collapse_other_entries) == 1) {
    collapse_other_entries <- rep(collapse_other_entries, length(constructs))
  }
  for (coe_i in seq_along(constructs)) {
    # A construct absent from the data is left for the construct selection below,
    # which names the missing column in its error instead of a recycling failure.
    if (isTRUE(collapse_other_entries[coe_i]) && constructs[coe_i] %in% names(analytic)) {
      # An unsplit construct's Other free text may itself contain the split
      # character, so it is collapsed as a whole value; a split construct
      # collapses the Other terms inside its list.
      analytic[[constructs[coe_i]]] <- if (is.na(splits[coe_i])) {
        collapse_other(analytic[[constructs[coe_i]]])
      } else {
        collapse_other_multi(analytic[[constructs[coe_i]]])
      }
    }
  }
  
  if(is_empty(subcategory_constructs)){
    subcategory_constructs <- rep(NA, length(constructs))
  } else{
    if(length(subcategory_constructs) == 1) {
      subcategory_constructs <- rep(subcategory_constructs, length(constructs))
    }
  }
  
  for (i in seq(length(constructs))) {
    name_str <- names_vec[i]
    construct <- constructs[i]
    sub_construct <- subcategory_constructs[i]
    
    if (!is.null(filter_cols)){
      if(length(filter_cols) == 1) {
        inner_analytic <- analytic %>%
          filter(!!sym(filter_cols)) %>%
          select(study_id, all_of(c(constructs, subcategory_constructs)[!is.na(c(constructs,subcategory_constructs))]), treatment_arm)
      } else {
        inner_analytic <- analytic %>%
          filter(!!sym(filter_cols[i])) %>%
          select(study_id, all_of(c(constructs, subcategory_constructs)[!is.na(c(constructs,subcategory_constructs))]), treatment_arm)
      }
    }
    total <- nrow(inner_analytic)
    a_total <- nrow(inner_analytic %>% filter(treatment_arm == arms[1]))
    b_total <- nrow(inner_analytic %>% filter(treatment_arm == arms[2]))
    
    if (construct %in% mean_sd) {
      vec_all <- suppressWarnings(as.numeric(inner_analytic[[construct]]))
      vec_a <- suppressWarnings(as.numeric(inner_analytic %>% filter(treatment_arm == arms[1]) %>% pull(!!sym(construct))))
      vec_b <- suppressWarnings(as.numeric(inner_analytic %>% filter(treatment_arm == arms[2]) %>% pull(!!sym(construct))))
      
      inner <- tibble::tibble(temp = "Mean [SD]", header = name_str, !!arms[1] := format_mean_sd(vec_a), !!arms[2] := format_mean_sd(vec_b), Total = format_mean_sd(vec_all))
      
      if (is.na(name_str) || name_str == "") {
        if (length(index_vec) > 0) {
          index_vec[length(index_vec)] <- index_vec[length(index_vec)] + 1
        } else {
          new <- 1; names(new) <- " "; index_vec <- c(index_vec, new); has_border <- c(has_border, FALSE)
        }
      } else {
        new <- 1; names(new) <- paste0(name_str, ' (', arms[1], '=',a_total,', ', arms[2], '=',b_total,', n=', total, ')'); index_vec <- c(index_vec, new); has_border <- c(has_border, FALSE)
      }
      
      if (is.null(out)) out <- inner else out <- rbind(out, inner)
      next
    }
    
    # ORIGINAL LOGIC BELOW (No indentation changes)
    inner <- inner_analytic %>%
      mutate(temp = !!sym(construct)) %>% 
      mutate(temp =  replace_na(as.character(temp), "Missing"))
    
    if(!is.na(sub_construct)){
      inner <- inner %>% 
        mutate(sub_temp = !!sym(sub_construct)) %>% 
        mutate(sub_temp =  replace_na(as.character(sub_temp), "Missing"))
    }
    
    inner_split <- splits[i]
    
    if(!is.na(inner_split)){
      inner <- inner %>% 
        separate_rows(temp,sep = inner_split)
    }
    
    non_bottom_temps <- sort(unique(inner$temp[!inner$temp %in% bottom_order_levels]))
    
    numeric_temps <- suppressWarnings(as.numeric(non_bottom_temps))
    is_numeric <- !is.na(numeric_temps)
    
    numeric_sort_list <- non_bottom_temps[is_numeric] %>% 
      as.numeric() %>% 
      sort() %>% 
      as.character()
    
    non_numeric_sort_list <- sort(non_bottom_temps[!is_numeric])
    
    custom_levels <- c(numeric_sort_list, non_numeric_sort_list, bottom_order_levels)
    
    if(!is.na(sub_construct)){
      if (include_overall) {
        inner <- bind_rows(inner %>% mutate(sub_temp = "All Sites"), inner)
      }
      sub_cats <- sort(unique(inner$sub_temp))
      sub_cats <- c(sub_cats[!sub_cats %in% bottom_order_levels], intersect(bottom_order_levels, sub_cats))
      if (include_overall) sub_cats <- c("All Sites", sub_cats[sub_cats != "All Sites"])
      row_count <- ifelse(is.null(out),0,nrow(out))
      new_row_count <- 0
      for(sub_cat in sub_cats){
        category_df <- inner %>% 
          filter(sub_temp==sub_cat) %>% 
          select(-sub_temp) %>% 
          group_by(temp, treatment_arm) %>% 
          count(temp)
        
        category_df_all <- inner %>% 
          filter(sub_temp==sub_cat) %>% 
          select(-sub_temp) %>% 
          group_by(temp) %>% 
          count(temp) %>% 
          mutate(Total = format_count_percent(n, sum(category_df$n))) %>% 
          mutate(header = name_str) %>%
          mutate(temp = factor(temp, levels = custom_levels)) %>% 
          arrange(temp) %>%
          mutate(temp = as.character(temp))
        
        category_tot <- sum(category_df_all$n)
        category_tot_a <- sum(category_df %>% filter(treatment_arm == arms[1]) %>% pull(n))
        category_tot_b <- sum(category_df %>% filter(treatment_arm == arms[2]) %>% pull(n))
        tot_df <- tibble(temp=sub_cat, header=name_str,
                         !!arms[1] := format_count_percent(category_tot_a, a_total),
                         !!arms[2] := format_count_percent(category_tot_b, b_total),
                         Total=format_count_percent(category_tot, total))
        
        category_df <- category_df    %>% 
          mutate(percentage = 
                   ifelse(treatment_arm == arms[1], 
                          format_count_percent(n,  category_tot_a),
                          ifelse(treatment_arm == arms[2], format_count_percent(n,  category_tot_b), NA)
                   )
          ) %>% 
          select(-n) %>%
          mutate(header = name_str) %>%
          pivot_wider(
            names_from = treatment_arm,
            values_from = percentage,
            values_fill = "0 (0%)"
          )
        
        category_df <- full_join(category_df_all %>% select(-n), category_df)
        
        if(!arms[1] %in% colnames(category_df)){
          category_df <- category_df %>% 
            mutate(!!arms[1] := "0 (0%)")
        }
        if(!arms[2] %in% colnames(category_df)){
          category_df <- category_df %>% 
            mutate(!!arms[2] := "0 (0%)")
        }
        
        category_df <- category_df %>%
          select(temp, header, all_of(arms), Total)
        
        if (titlecase) {
          category_df <- category_df %>%
            mutate(temp = str_to_title(temp))
        }
        
        if (is.null(out)) {
          out <- bind_rows(tot_df, category_df)
        } else {
          out <- rbind(out, tot_df, category_df)
        }
        sub_bold_index_vec <- c(sub_bold_index_vec, row_count+1)
        sub_index_vec <- c(sub_index_vec, seq(nrow(category_df))+ row_count+1)
        row_count <- row_count + nrow(category_df) + 1
        new_row_count <- new_row_count + nrow(category_df) + 1
      }
      new <- new_row_count
      names(new) <- paste0(name_str, ' (', arms[1], '=',a_total,', ', arms[2], '=',b_total,', n=', total, ')')
      index_vec <- c(index_vec, new)
      has_border <- c(has_border, TRUE)
    } else{
      inner_some <- inner %>% 
        group_by(temp, treatment_arm) %>% 
        count(temp) %>% 
        mutate(percentage = case_when(
          treatment_arm == arms[1] ~ format_count_percent(n, a_total),
          treatment_arm == arms[2] ~ format_count_percent(n, b_total),
          TRUE ~ NA_character_)) %>% 
        select(-n) %>%
        mutate(header = name_str) %>%
        pivot_wider(
          names_from = treatment_arm,
          values_from = percentage,
          values_fill = "0 (0%)"
        )%>%
        select(temp, header, any_of(arms))

      inner_all <- inner %>%
        group_by(temp) %>% 
        count(temp) %>% 
        mutate(Total = format_count_percent(n, total)) %>% 
        select(-n) %>%
        mutate(header = name_str) %>%
        mutate(temp = factor(temp, levels = custom_levels)) %>% 
        arrange(temp) %>%
        mutate(temp = as.character(temp))
      
      inner <- full_join(inner_all, inner_some)
      # The fake arm has no rows, so pivot_wider gives it no column; it is
      # filled with "." at the end.
      if (fake_arm_added && !fake_arm %in% colnames(inner)) {
        inner[[fake_arm]] <- NA_character_
      }
      inner <- inner %>%
        select(temp, header, all_of(arms), Total)
      
      
      if (titlecase) {
        inner <- inner %>%
          mutate(temp = str_to_title(temp))
      }
      
      new <- nrow(inner)
      names(new) <- paste0(name_str, ' (', arms[1], '=',a_total,', ', arms[2], '=',b_total,', n=', total, ')')
      index_vec <- c(index_vec, new)
      has_border <- c(has_border, TRUE)
      
      if (is.null(out)) {
        out <- inner
      } else {
        out <- rbind(out, inner)
      }
    }
  }
  out <- out %>%
    select(-header)

  if (fake_arm_added) {
    out[[fake_arm]] <- "."
  }

  all_group_starts <- if(length(index_vec) > 1) c(1, cumsum(index_vec[1:(length(index_vec)-1)]) + 1) else c(1)
  border_rows <- all_group_starts[has_border]
  
  if(is_empty(sub_bold_index_vec)){
    vis <- kable(out, format="html", align='l', col.names = c(" ", arms[1], arms[2], "Total")) %>%
      add_indent(c(seq(nrow(out)))) %>% 
      { if(length(border_rows) > 0) row_spec(., border_rows, extra_css = "border-top: 1px solid") else . } %>%  
      pack_rows(index = index_vec, label_row_css = "text-align:left", escape = FALSE) %>% 
      kable_styling("striped", full_width = F, position="left")
  }else{
    vis <- kable(out, format="html", align='l', col.names = c(" ", arms[1], arms[2], "Total")) %>%
      add_indent(c(seq(nrow(out)))) %>% 
      add_indent(sub_index_vec) %>% 
      row_spec(sub_bold_index_vec, bold = TRUE) %>% 
      { if(length(border_rows) > 0) row_spec(., border_rows, extra_css = "border-top: 1px solid") else . } %>%  
      pack_rows(index = index_vec, label_row_css = "text-align:left", escape = FALSE) %>% 
      kable_styling("striped", full_width = F, position="left")
  }
  
  return(vis)
}

#' Number of Subjects Screened, Eligible, Enrolled and Not Enrolled
#'
#' @description Visualizes the enrollment totals for each site.
#' 
#' This is a closed version of enrollment_status_by_site, request if enrollment_status_by_site is present in your study. 
#' See enrollment_status_by_site for more information.
#'
#' @param analytic This is the analytic data set that must include screened, 
#' eligible, refused, consented, enrolled, not_consented, discontinued_pre_randomization, site_certification_date, 
#' facilitycode, late_ineligible
#'
#' @return html table
#' @export
#'
#' @examples
#' closed_enrollment_status_by_site("Replace with Analytic Tibble")
#' 
closed_enrollment_status_by_site <- function(analytic){
  #NOTE: USES OPEN VERSION IN A STACKED FORMAT, AUTOMATICALLY SYNCED (2024-05-23)
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c('screened', 'eligible', 'refused', 'consented', 'enrolled', 
                           'not_consented', 'discontinued_pre_randomization', 'site_certification_date', 
                           'facilitycode', 'late_ineligible', 'treatment_arm'),
    example_types = c('Boolean', 'Boolean', "Boolean", "Boolean", 'Boolean', 'Boolean', 
                      'Boolean', 'Number', 'FacilityCode', 'Boolean', 'TreatmentArm'))

  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[2])
  
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_status_by_site(df_a),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_status_by_site(df_b))
  
  return(out)
}

#' Closed Weight Bearing ALL characteristics for Main paper
#'
#' @description Closed version of wbs_main_paper_all_characteristics; see it's documentation for details.
#'
#' @param analytic This is the analytic dataset that must include enrolled, injury_type,
#' sex, age, ethnicity_race, education_level,
#' preinjury_productive_activity, preinjury_work_demand, preinjury_work_hours,
#' tobacco_use, bmi, preinjury_health, insurance,
#' injury_gustilo, injury_classification_ankle_ota, soft_tissue_closure,
#' injury_mechanism, injury_randomization_days, pre_randomization_mobilization_type, treatment_arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_wbs_main_paper_all_characteristics("Replace with Analytic Tibble")
#' 
closed_wbs_main_paper_all_characteristics <- function(analytic){
  confirm_stability_of_related_visual('wbs_main_paper_all_characteristics', '14cde0254184c406d64c17cd3a549db0')
  inner_wbs_characteristics <- function(df){
    total <- nrow(df)
    
    df_age_missing <- df %>%
      select(age) %>%
      mutate(age = ifelse(is.na(age), "Missing", age)) %>%
      filter(age == "Missing") %>%
      count(age) %>%
      rename(heading = age) %>%
      mutate(Category = "Age",
             n = format_count_percent(n, total))
    
    df_age_stats <- df %>%
      filter(!is.na(age)) %>%
      summarise(n = format_mean_sd(as.numeric(age))) %>%
      mutate(Category = "Age",
             heading = "Mean (SD)")
    
    df_age_final <- rbind(df_age_stats, df_age_missing)
    
    df_sex <- df %>%
      count(sex) %>%
      rename(heading = sex) %>%
      mutate(Category = "Sex",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_race_ethnicity <- df %>%
      count(ethnicity_race) %>%
      rename(heading = ethnicity_race) %>%
      mutate(Category = "Race Ethnicity",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_education <- df %>%
      count(education_level) %>%
      rename(heading = education_level) %>%
      mutate(Category = "Education Level",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_usual_major_activity <- df %>%
      mutate(preinjury_productive_activity = ifelse(is.na(preinjury_productive_activity), "Missing", preinjury_productive_activity)) %>%
      count(preinjury_productive_activity) %>%
      rename(heading = preinjury_productive_activity) %>%
      mutate(Category = "Major Activity",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_physical_demand <- df %>%
      count(preinjury_work_demand) %>%
      rename(heading = preinjury_work_demand) %>%
      mutate(Category = "Work Demand",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_work_hours_missing <- df %>%
      mutate(preinjury_work_hours = ifelse(is.na(preinjury_work_hours), "Missing", preinjury_work_hours)) %>%
      filter(preinjury_work_hours == "Missing") %>%
      count(preinjury_work_hours) %>%
      rename(heading = preinjury_work_hours) %>%
      mutate(Category = "Work Hours",
             n = format_count_percent(n, total))
    
    df_work_hours_stats <- df %>%
      filter(!is.na(preinjury_work_hours)) %>%
      summarise(n = format_mean_sd(as.numeric(preinjury_work_hours))) %>%
      mutate(Category = "Work Hours",
             heading = "Mean (SD)")
    
    df_work_hours_final <- rbind(df_work_hours_stats, df_work_hours_missing)
    
    df_tobacco <- df %>%
      count(tobacco_use) %>%
      rename(heading = tobacco_use) %>%
      mutate(Category = "Tobacco Use",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_bmi_missing <- df %>%
      mutate(bmi = ifelse(is.na(bmi), "Missing", bmi)) %>%
      filter(bmi == "Missing") %>%
      count(bmi) %>%
      rename(heading = bmi) %>%
      mutate(Category = "BMI",
             n = format_count_percent(n, total))
    
    df_bmi_stats <- df %>%
      filter(!is.na(bmi)) %>%
      summarise(n = format_mean_sd(bmi)) %>%
      mutate(Category = "BMI",
             heading = "Mean (SD)")
    
    df_bmi_final <- rbind(df_bmi_stats, df_bmi_missing)
    
    df_preinjury_health <- df %>%
      count(preinjury_health) %>%
      rename(heading = preinjury_health) %>%
      mutate(Category = "Health",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_insurance <- df %>%
      mutate(insurance = ifelse(insurance == TRUE, 'Yes', 'No')) %>% 
      count(insurance) %>%
      rename(heading = insurance) %>%
      mutate(Category = "Insurance",
             n = format_count_percent(n, total))
    
    df_injury_ota <- df %>%
      mutate(ota_class = case_when(
        injury_classification_ankle_ota %in% c('44A2','44A3') ~ '44 A2/A3',
        injury_classification_ankle_ota %in% c('44B2','44B3') ~ '44 B2/B3',
        injury_classification_ankle_ota %in% c('44C1','44C2','44C3') ~ '44 C1/C2/C3',
        TRUE ~ injury_classification_ankle_ota)) %>%
      count(ota_class) %>%
      rename(heading = ota_class) %>%
      mutate(Category = "OTA Classification",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_gustilo <- df %>%
      count(injury_gustilo) %>%
      rename(heading = injury_gustilo) %>%
      mutate(Category = "Gustilo Type",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_soft_tissue <- df %>%
      separate_rows(soft_tissue_closure, sep = ";") %>%
      mutate(soft_tissue_closure = recode(soft_tissue_closure, "Primary"="Primary closure")) %>%
      count(soft_tissue_closure) %>%
      rename(heading = soft_tissue_closure) %>%
      mutate(Category = "Tissue Closure",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_mechanism_raw <- df %>%
      mutate(injury_mechanism = ifelse(str_starts(injury_mechanism, "Other"), "Other", injury_mechanism)) %>%
      count(injury_mechanism) %>%
      rename(heading = injury_mechanism) %>%
      mutate(Category = "Mechanism",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_mechanism <- bind_rows(
      df_mechanism_raw %>% filter(heading != "Other"),
      df_mechanism_raw %>% filter(heading == "Other"))
    
    df_days_missing <- df %>%
      mutate(injury_randomization_days = ifelse(is.na(injury_randomization_days), "Missing", injury_randomization_days)) %>%
      filter(injury_randomization_days == "Missing") %>%
      count(injury_randomization_days) %>%
      rename(heading = injury_randomization_days) %>%
      mutate(Category = "Days",
             n = format_count_percent(n, total))
    
    df_days_stats <- df %>%
      filter(!is.na(injury_randomization_days)) %>%
      summarise(n = format_mean_sd(injury_randomization_days)) %>%
      mutate(Category = "Days",
             heading = "Mean (SD)")
    
    df_days_final <- rbind(df_days_stats, df_days_missing)
    
    df_immobilization <- df %>%
      count(pre_randomization_immobilization_type) %>%
      rename(heading = pre_randomization_immobilization_type) %>%
      mutate(Category = "Immobilization",
             heading = ifelse(is.na(heading), "Missing", heading),
             n = format_count_percent(n, total))
    
    df_final <- rbind(
      df_age_final, df_sex, df_race_ethnicity, df_education,
      df_usual_major_activity, df_physical_demand, df_work_hours_final,
      df_tobacco, df_bmi_final, df_preinjury_health, df_insurance,
      df_injury_ota, df_gustilo, df_soft_tissue,
      df_mechanism, df_days_final, df_immobilization)
    
    df_final
  }
  
  df_all <- analytic %>%
    select(enrolled, injury_type, sex, age, ethnicity_race, education_level,
           preinjury_productive_activity, preinjury_work_demand, preinjury_work_hours,
           tobacco_use, bmi, preinjury_health, insurance,
           injury_gustilo, injury_classification_ankle_ota, soft_tissue_closure,
           injury_mechanism, injury_randomization_days, pre_randomization_immobilization_type,
           treatment_arm) %>%
    filter(enrolled, injury_type == 'ankle')
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- filter(df_all, treatment_arm == arms[1])
  df_b <- filter(df_all, treatment_arm == arms[2])
  
  sum_all <- inner_wbs_characteristics(df_all) %>% select(Category, heading, n) %>% rename(pall = n)
  sum_a <- inner_wbs_characteristics(df_a) %>% select(Category, heading, n) %>% rename(pa = n)
  sum_b <- inner_wbs_characteristics(df_b) %>% select(Category, heading, n) %>% rename(pb = n)
  
  total <- nrow(df_all)
  atot  <- nrow(df_a)
  btot  <- nrow(df_b)
  
  df_table <- sum_all %>%
    left_join(sum_a, by = c("Category","heading")) %>%
    left_join(sum_b, by = c("Category","heading")) %>%
    mutate(
      pa = replace_na(pa, format_count_percent(0, atot)),
      pb = replace_na(pb, format_count_percent(0, btot)))
  
  df_for_table <- df_table %>%
    select(heading, pa, pb, pall) %>%
    rename(Characteristic = heading)
  
  cnames <- c('Characteristic',
              paste0(arms[1], ' (n = ', atot, ')'),
              paste0(arms[2], ' (n = ', btot, ')'),
              paste0('Overall (n = ', total, ')'))
  header <- setNames(rep(1, length(cnames)), cnames)
  
  rec <- rle(as.character(df_table$Category))
  index_vec <- setNames(rec$lengths, rec$values)
  
  vis <- kable(df_for_table, format="html", align='l', col.names = NULL) %>%
    add_header_above(header) %>%
    pack_rows(index = index_vec, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(0, extra_css = "border-bottom: 1px solid;")
  
  return(vis)
}

#' Closed Weight Bearing BPI for Main Paper
#'
#' @description Closed version of wbs_main_paper_bpi; see it's documentation for details. 
#'
#' @param analytic enrolled, 
#' bpi_severity_score_6wk, bpi_severity_score_3mo, bpi_severity_score_6mo, bpi_severity_score_12mo, 
#' bpi_interference_score_6wk, bpi_interference_score_3mo, bpi_interference_score_6mo, bpi_interference_score_12mo, treatment_arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_wbs_main_paper_bpi("Replace with Analytic Tibble")
#' 
closed_wbs_main_paper_bpi <- function(analytic){
  confirm_stability_of_related_visual('wbs_main_paper_bpi', '8a84c6eb589e2d5494b7a5b7a9ae00eb')
  inner_bpi <- function(df){
    sev <- df %>%
      select(starts_with("bpi_severity_score")) %>%
      pivot_longer(everything(), names_to = "timepoint", values_to = "score") %>%
      mutate(timepoint = recode(timepoint,
                                bpi_severity_score_6wk  = "6 Weeks",
                                bpi_severity_score_3mo  = "3 Months",
                                bpi_severity_score_6mo  = "6 Months",
                                bpi_severity_score_12mo = "12 Months")) %>%
      filter(!is.na(score))
    
    sev_stats <- sev %>%
      group_by(timepoint) %>%
      summarise(n = n(),
        mean_sd = format_mean_sd(score)) %>%
      ungroup() %>%
      mutate(Category = "Pain Severity",
        heading  = timepoint) %>%
      select(Category, heading, n, mean_sd)
    
    intf <- df %>%
      select(starts_with("bpi_interference_score")) %>%
      pivot_longer(everything(), names_to = "timepoint", values_to = "score") %>%
      mutate(timepoint = recode(timepoint,
                                bpi_interference_score_6wk  = "6 Weeks",
                                bpi_interference_score_3mo  = "3 Months",
                                bpi_interference_score_6mo  = "6 Months",
                                bpi_interference_score_12mo = "12 Months")) %>%
      filter(!is.na(score))
    
    intf_stats <- intf %>%
      group_by(timepoint) %>%
      summarise(n = n(),
        mean_sd = format_mean_sd(score)) %>%
      ungroup() %>%
      mutate(Category = "Pain Interference",
        heading  = timepoint) %>%
      select(Category, heading, n, mean_sd)
    
    bind_rows(sev_stats, intf_stats)
  }
  
  df_all <- analytic %>%
    select(enrolled,
           starts_with("bpi_severity_score"),
           starts_with("bpi_interference_score"),
           treatment_arm) %>%
    filter(enrolled)
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df_all %>% filter(treatment_arm == arms[1])
  df_b <- df_all %>% filter(treatment_arm == arms[2])
  
  sum_all <- inner_bpi(df_all) %>% rename(pall_n = n, pall_mean = mean_sd)
  sum_a <- inner_bpi(df_a) %>% rename(pa_n = n, pa_mean = mean_sd)
  sum_b <- inner_bpi(df_b) %>% rename(pb_n = n, pb_mean = mean_sd)
  
  total <- nrow(df_all)
  atot <- nrow(df_a)
  btot <- nrow(df_b)
  
  df_table <- sum_all %>%
    left_join(sum_a, by = c("Category","heading")) %>%
    left_join(sum_b, by = c("Category","heading")) %>%
    mutate(
      pa_n = replace_na(pa_n, 0),
      pa_mean = replace_na(pa_mean, "NA"),
      pb_n = replace_na(pb_n, 0),
      pb_mean = replace_na(pb_mean, "NA"))
  
  df_for_table <- df_table %>%
    select(heading, pa_n, pa_mean, pb_n, pb_mean, pall_n, pall_mean)
  
  second_names <- c(" ",
    rep(c("n", "Overall Scores, Mean (SD)"), times = 3))
  
  cnames <- c(1, 2, 2, 2)
  names(cnames) <- c(" ",
    paste0(arms[1], " (n = ", atot, ")"),
    paste0(arms[2], " (n = ", btot, ")"),
    paste0("Overall (n = ", total, ")"))
  
  rec <- rle(df_table$Category)
  index_vec <- setNames(rec$lengths, rec$values)
  
  vis <- kable(df_for_table, format = "html", align = rep('l', ncol(df_for_table)), col.names = second_names) %>%
    add_header_above(cnames) %>%
    pack_rows(index = index_vec, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(cumsum(c(0, rec$lengths)), extra_css = "border-bottom: 1px solid;")
  
  return(vis)
}

#' Closed Weight Bearing AOS for Main Paper
#'
#' @description Closed version of wbs_main_paper_aos; see it's documentation for details. 
#'
#' @param analytic enrolled, 
#' aos_disability_score_injured_leg_12mo, aos_disability_score_injured_leg_3mo, aos_disability_score_injured_leg_6mo, aos_disability_score_injured_leg_6wk, 
#' aos_pain_score_injured_leg_12mo, aos_pain_score_injured_leg_3mo, aos_pain_score_injured_leg_6mo, aos_pain_score_injured_leg_6wk, 
#' aos_score_injured_leg_12mo, aos_score_injured_leg_3mo, aos_score_injured_leg_6mo, aos_score_injured_leg_6wk,
#' treatment_arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_wbs_main_paper_aos("Replace with Analytic Tibble")
#' 
closed_wbs_main_paper_aos <- function(analytic){
  confirm_stability_of_related_visual('wbs_main_paper_aos', '9a72b7201ae021c5a18c8b0a29d82b22')
  inner_bpi <- function(df){
    overall <- df %>%
      select(starts_with("aos_score")) %>%
      pivot_longer(everything(), names_to = "timepoint", values_to = "score") %>%
      mutate(timepoint = recode(timepoint,
                                aos_score_injured_leg_6wk  = "6 Weeks",
                                aos_score_injured_leg_3mo  = "3 Months",
                                aos_score_injured_leg_6mo  = "6 Months",
                                aos_score_injured_leg_12mo = "12 Months")) %>%
      filter(!is.na(score))
    
    overall_stats <- overall %>%
      group_by(timepoint) %>%
      summarise(n = n(),
                mean_sd = format_mean_sd(score)) %>%
      ungroup() %>%
      mutate(Category = "Overall Score",
             heading = timepoint) %>%
      select(Category, heading, n, mean_sd)
    
    disability <- df %>%
      select(starts_with("aos_disability")) %>%
      pivot_longer(cols = starts_with("aos_disability"), names_to = "timepoint", values_to = "score") %>%
      mutate(timepoint = recode(timepoint,
                                aos_disability_score_injured_leg_6wk  = "6 Weeks",
                                aos_disability_score_injured_leg_3mo  = "3 Months",
                                aos_disability_score_injured_leg_6mo  = "6 Months",
                                aos_disability_score_injured_leg_12mo = "12 Months")) %>%
      filter(!is.na(score))
    
    disability_stats <- disability %>%
      group_by(timepoint) %>%
      summarise(n = n(),
                mean_sd = format_mean_sd(score)) %>%
      ungroup() %>%
      mutate(Category = "Disability Score",
             heading  = timepoint) %>%
      select(Category, heading, n, mean_sd)
    
    pain <- df %>%
      select(starts_with("aos_pain")) %>%
      pivot_longer(cols = starts_with("aos_pain"), names_to = "timepoint", values_to = "score") %>%
      mutate(timepoint = recode(timepoint,
                                aos_pain_score_injured_leg_6wk  = "6 Weeks",
                                aos_pain_score_injured_leg_3mo  = "3 Months",
                                aos_pain_score_injured_leg_6mo  = "6 Months",
                                aos_pain_score_injured_leg_12mo = "12 Months")) %>%
      filter(!is.na(score))
    
    pain_stats <- pain %>%
      group_by(timepoint) %>%
      summarise(n = n(),
                mean_sd = format_mean_sd(score)) %>%
      ungroup() %>%
      mutate(Category = "Pain Score",
             heading  = timepoint) %>%
      select(Category, heading, n, mean_sd)
    
    bind_rows(overall_stats, disability_stats, pain_stats)
  }
  
  df_all <- analytic %>%
    select(enrolled,
           aos_disability_score_injured_leg_12mo, aos_disability_score_injured_leg_3mo, aos_disability_score_injured_leg_6mo, aos_disability_score_injured_leg_6wk, 
           aos_pain_score_injured_leg_12mo, aos_pain_score_injured_leg_3mo, aos_pain_score_injured_leg_6mo, aos_pain_score_injured_leg_6wk, 
           aos_score_injured_leg_12mo, aos_score_injured_leg_3mo, aos_score_injured_leg_6mo, aos_score_injured_leg_6wk,
           treatment_arm) %>%
    filter(enrolled)
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df_all %>% filter(treatment_arm == arms[1])
  df_b <- df_all %>% filter(treatment_arm == arms[2])
  
  sum_all <- inner_bpi(df_all) %>% rename(pall_n = n, pall_mean = mean_sd)
  sum_a <- inner_bpi(df_a) %>% rename(pa_n = n, pa_mean = mean_sd)
  sum_b <- inner_bpi(df_b) %>% rename(pb_n = n, pb_mean = mean_sd)
  
  total <- nrow(df_all)
  atot <- nrow(df_a)
  btot <- nrow(df_b)
  
  df_table <- sum_all %>%
    left_join(sum_a, by = c("Category","heading")) %>%
    left_join(sum_b, by = c("Category","heading")) %>%
    mutate(
      pa_n = replace_na(pa_n, 0),
      pa_mean = replace_na(pa_mean, "NA"),
      pb_n = replace_na(pb_n, 0),
      pb_mean = replace_na(pb_mean, "NA"))
  
  df_for_table <- df_table %>%
    select(heading, pa_n, pa_mean, pb_n, pb_mean, pall_n, pall_mean)
  
  second_names <- c(" ",
                    rep(c("n", "Overall Scores, Mean (SD)"), times = 3))
  
  cnames <- c(1, 2, 2, 2)
  names(cnames) <- c(" ",
                     paste0(arms[1], " (n = ", atot, ")"),
                     paste0(arms[2], " (n = ", btot, ")"),
                     paste0("Overall (n = ", total, ")"))
  
  rec <- rle(df_table$Category)
  index_vec <- setNames(rec$lengths, rec$values)
  
  vis <- kable(df_for_table, format = "html", align = rep('l', ncol(df_for_table)), col.names = second_names) %>%
    add_header_above(cnames) %>%
    pack_rows(index = index_vec, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(cumsum(c(0, rec$lengths)), extra_css = "border-bottom: 1px solid;")
  
  return(vis)
}


#' closed PROMIS stats by time
#'
#' @description 
#' Returns stat data on promis scores, including sample size, mean, and standard deviation. This is the
#' closed_version of promis_stats_by_time
#' 
#' @param analytic enrolled, promis_pf 6wk - 12mo constructs, promis_pain_interference 6wk - 12mo constructs
#' 
#' @return An HTML table.
#' @export
#'
#' @examples
#' wbs_main_paper_aos("Replace with Analytic Tibble")
#' 
closed_promis_stats_by_time <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('enrolled', 'treatment_arm',
                           'promis_pf_6wk', 'promis_pf_3mo', 'promis_pf_6mo', 'promis_pf_12mo', 
                           'promis_pain_interference_6wk', 'promis_pain_interference_3mo', 'promis_pain_interference_6mo', 
                           'promis_pain_interference_12mo'), 
    example_types = c("Boolean", "TreatmentArm", "Number","Number","Number","Number","Number","Number","Number","Number"))

  confirm_stability_of_related_visual('promis_stats_by_time', 'f2c48bbef9d1db4bf01995900ce6c18d')

  df <- analytic %>%
    select(enrolled, treatment_arm,
           promis_pf_6wk, promis_pf_3mo, promis_pf_6mo, promis_pf_12mo, 
           promis_pain_interference_6wk, promis_pain_interference_3mo, promis_pain_interference_6mo, 
           promis_pain_interference_12mo) %>%
    filter(enrolled)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- df %>% filter(treatment_arm == arms[1]) 
  df_b <- df %>% filter(treatment_arm == arms[2])
  
  inner_data_extractor <- function(prefix, inner_df) {
    recode_map <- setNames(
      c("6 Weeks", "3 Months", "6 Months", "12 Months"),
      paste0(prefix, c("6wk", "3mo", "6mo", "12mo"))
    )
    
    long <- inner_df %>% 
      select(paste0(prefix, c("6wk", "3mo", "6mo", "12mo"))) %>% 
      pivot_longer(cols = everything(),
                   names_to = "timepoint",
                   values_to = "score") %>%
      mutate(timepoint = recode(timepoint, !!!recode_map))
    
    mean_sd <- long %>% 
      group_by(timepoint) %>% 
      filter(!is.na(score)) %>%
      summarise(n = format_mean_sd(score))
    
    counts <- long %>% 
      group_by(timepoint) %>% 
      filter(!is.na(score)) %>% 
      count(timepoint)
    
    final <- left_join(counts, mean_sd, by = 'timepoint') %>% 
      mutate(timepoint = factor(timepoint, c("6 Weeks", "3 Months", "6 Months", "12 Months"))) %>% 
      arrange(timepoint)
    
    final
  }
  
  pf_a <- inner_data_extractor('promis_pf_', df_a)
  pf_b <- inner_data_extractor('promis_pf_', df_b)[,2:3]
  pf_tot <- inner_data_extractor('promis_pf_', df)[,2:3]
  
  pf_final <- cbind(pf_a, pf_b, pf_tot)
  
  pi_a <- inner_data_extractor('promis_pain_interference_', df_a)
  pi_b <- inner_data_extractor('promis_pain_interference_', df_b)[,2:3]
  pi_tot <- inner_data_extractor('promis_pain_interference_', df)[,2:3]
  
  pi_final <- cbind(pi_a, pi_b, pi_tot)
  
  final <- rbind(pf_final, pi_final)
  
  colnames(final) <- c('', paste0('n (', arms[1], ')'), paste0('Overall Scores, Mean (SD) (', arms[1], ')'), paste0('n (', arms[2], ')'), 
                       paste0('Overall Scores, Mean (SD) (', arms[2], ')'), 'n ', 'Overall Scores, Mean (SD)')
  
  index_vec_a <- c(
    "PROMIS Physical Function" = nrow(pf_final),
    "PROMIS Pain Interference" = nrow(pi_final))
  
  border_rows <- c(0, cumsum(index_vec_a))
  
  table_raw <- kable(final, format="html", align='l') %>%
    pack_rows(index = index_vec_a, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(border_rows, extra_css = "border-bottom: 1px solid;")
  
  return(table_raw)
}


#' Closed Survival Analysis Kaplan-Meier
#'
#' @description This function outputs a table with the specified injury characteristics and patient characteristics
#' for enrolled patients with "Ankle" injuries. This table is produced for Weight bearing main paper. 
#'
#' @param analytic This is the analytic dataset that must include enrolled and treatment_arm
#' @param type_construct the name of the column of the analytic dataset that must include whether the outcome for that participant was a check or event
#' @param days_construct the name of the column of the analytic dataset that must include the number of days till check or event
#' @param outcome_length number of days for this outcome
#' @param pre_filter_construct defaults to NULL but can be used to filter the participants using the name or names of other columns of the analytic dataset
#' @param remove_zero_day_events defaults to TRUE removes zero day events to match STATA behavior
#' @param non_inferiority defaults to FALSE lowers confidence interval on difference to 90 percent
#' @param hazard_ratio adds a coxph hazard ratio and p value
#' @param arm_labels named chr vec, c("0" = "Early Weight bearing","1" = "Restricted Weight bearing"). 0 is control_arm and 1 is the other arm
#' @param cumulative_incidence defaults to FALSE, which reports event-free survival. TRUE reports the probability of the event (1 - survival) and its difference
#' @param ratio defaults to FALSE. TRUE adds the ratio of the two estimates shown (1 over 0) with a two-sided 95 percent CI from the delta method on the log scale
#' @param round_p defaults to FALSE. TRUE shows the hazard ratio to 2 decimals and its p value to 3 (or <0.001)
#' @param control_arm treatment_arm value coded 0, defaults to "Group B"; the other arm is coded 1
#' @param analyzed_n defaults to FALSE, which prints every participant kept by the filters as n. TRUE prints the number the
#' model used, leaving out participants with no outcome type or no days. The estimates are the same either way
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_survival_analysis_kaplan_meier("Replace with Analytic Tibble")
#' 
closed_survival_analysis_kaplan_meier <- function(analytic, type_construct, days_construct, outcome_length, pre_filter_constructs=NULL, remove_zero_day_events=TRUE, non_inferiority=FALSE, hazard_ratio=FALSE, arm_labels = c(`0` = "Control", `1` = "Treatment"), outcome_label="Outcome", cumulative_incidence=FALSE, ratio=FALSE, round_p=FALSE, control_arm="Group B", analyzed_n=FALSE){
  confirm_stability_of_related_visual('survival_analysis_kaplan_meier', '8597355f4d5d4a0b0f3efd8529f16c12')
  other_arm <- setdiff(unique(stats::na.omit(analytic$treatment_arm[analytic$enrolled %in% TRUE])), control_arm)
  if (length(other_arm) > 1) {
    stop(sprintf("expected one treatment_arm besides control_arm \"%s\", found %d (%s)",
                 control_arm, length(other_arm), paste(sort(other_arm), collapse = ", ")))
  }
  # ── Prep data ───────────────────────────────────────────────────────────
  df <- analytic %>%
    filter(enrolled == 1) %>%
    rename(type = !!sym(type_construct),
           days = !!sym(days_construct)) %>%
    mutate(
      outcome = case_when(
        type == "event"  ~ 1,
        type == "check"  ~ 0,
        TRUE             ~ NA_real_
      ),
      days   = as.numeric(days),
      trt    = case_when(
        treatment_arm %in% other_arm    ~ 1,
        treatment_arm %in% control_arm  ~ 0,
        TRUE             ~ NA_real_
      )
    )
  
  # optional additional filters
  if (!is.null(pre_filter_constructs)) {
    for (pre_filter_col in pre_filter_constructs) {
      df <- df %>% filter(!!sym(pre_filter_col)==TRUE)
    }
  }
  
  if (remove_zero_day_events) {
    df <- df %>% filter(!(outcome == 1 & days == 0))
  }
  # ── Kaplan–Meier fit ────────────────────────────────────────────────────
  fit <- survfit(Surv(days, outcome) ~ trt, data = df, conf.type="log-log")
  
  if(hazard_ratio){
    coxph_fit <- coxph(Surv(days, outcome) ~ trt, data = df)
    summary_coxph_fit <- summary(coxph_fit)
    hz_ratio <- summary_coxph_fit$coefficients[2]
    hz_p <- summary_coxph_fit$coefficients[5]
    hz_low <- summary_coxph_fit$conf.int[3]
    hz_high <- summary_coxph_fit$conf.int[4]
  }
  # ── Extract per-arm KM estimates & n ─────────────────────────────────────
  summary_fit <- summary(fit, times = outcome_length, extend = TRUE)
  
  # Pull out the stratum label (e.g. "trt=0") and keep only the number after "="
  arm_code <- as.integer(sub(".*=", "", summary_fit$strata))
  
  # Sample size straight from the data
  if (analyzed_n) {
    df <- df %>% filter(!is.na(outcome), !is.na(days))
  }
  n_counts <- df %>% count(trt)         # tibble: trt | n
  
  est <- tibble(
    trt      = arm_code,
    surv     = summary_fit$surv,
    std.err  = summary_fit$std.err
  ) %>%
    left_join(n_counts, by = "trt") %>%     # add n
    arrange(trt)       
  
  # difference & 90 % CI
  surv_diff  <- est$surv[2] - est$surv[1]             
  se_diff    <- sqrt(summary_fit$std.err[2]^2 + summary_fit$std.err[1]^2)
  if(non_inferiority){
    zValue        <- qnorm(0.95)
    diff_text <- "Difference (two-sided 90% CI)"
  } else{
    zValue        <- qnorm(0.975)
    diff_text <- "Difference (two-sided 95% CI)"
  }
  lower95    <- summary_fit$lower
  upper95    <- summary_fit$upper
  diff_low   <- surv_diff - zValue * se_diff
  diff_high  <- surv_diff + zValue * se_diff
  
  estimate <- est$surv
  if(cumulative_incidence){
    # 1 - survival: the limits swap ends and the difference changes sign
    estimate   <- 1 - est$surv
    lower95    <- 1 - summary_fit$upper
    upper95    <- 1 - summary_fit$lower
    surv_diff  <- -surv_diff
    diff_low   <- surv_diff - zValue * se_diff
    diff_high  <- surv_diff + zValue * se_diff
  }
  
  # ── Build table ─────────────────────────────────────────────────────────
  make_cell <- function(p, lo, hi) {
    sprintf("%.1f (%.1f, %.1f)", 100 * p, 100 * lo, 100 * hi)
  }
  
  zero_col <- make_cell(estimate[1], lower95[1], upper95[1])
  one_col  <- make_cell(estimate[2], lower95[2], upper95[2])
  diff_col  <- sprintf("%.1f (%.1f, %.1f)",
                       100 * surv_diff, 100 * diff_low, 100 * diff_high)
  
  hdr_zero <- sprintf("%s (n=%d) (%%)", arm_labels["0"], est$n[1])
  hdr_one  <- sprintf("%s (n=%d) (%%)", arm_labels["1"], est$n[2])
  
  
  out_tbl <- tibble(
    " " = outcome_label,
    !!hdr_one    := one_col,
    !!hdr_zero   := zero_col,
    !!diff_text  := diff_col
  )
  
  header <- c(" " = 1, "Kaplan-Meier Estimate (95% CI)" = 2, "Treatment effect" = 1)
  
  if(hazard_ratio){
    hz_col  <- sprintf("%.1f (%.1f, %.1f)",
                       hz_ratio, hz_low, hz_high)
    p_col <- hz_p
    if(round_p){
      hz_col <- sprintf("%.2f (%.2f, %.2f)", hz_ratio, hz_low, hz_high)
      p_col <- if(hz_p < 0.001) "<0.001" else sprintf("%.3f", hz_p)
    }
    out_tbl <- tibble(
      " " = outcome_label,
      !!hdr_one    := one_col,
      !!hdr_zero   := zero_col,
      !!diff_text  := diff_col,
      "Hazard Ratio" := hz_col,
      "P value" := p_col
    )
    
    header <- c(" " = 1, "Kaplan-Meier Estimate (95% CI)" = 2, "Treatment effect" = 2, " " = 1)
  } 
  
  if(ratio){
    # The standard error of 1 - survival equals that of survival
    ratio_est <- estimate[2] / estimate[1]
    se_log_ratio <- sqrt((est$std.err[2] / estimate[2])^2 + (est$std.err[1] / estimate[1])^2)
    ratio_col <- if(all(estimate > 0)) {
      sprintf("%.2f (%.2f, %.2f)", ratio_est, ratio_est * exp(-qnorm(0.975) * se_log_ratio), 
              ratio_est * exp(qnorm(0.975) * se_log_ratio))
    } else {
      "Not estimable"
    }
    out_tbl <- out_tbl %>% 
      mutate("Ratio (two-sided 95% CI)" = ratio_col, .after = all_of(diff_text))
    header[["Treatment effect"]] <- header[["Treatment effect"]] + 1
  }
  
  table <- kable(out_tbl, format = "html", align = "l") %>%
    add_header_above(header) %>% 
    kable_styling("striped", full_width = FALSE, position = "left")
  
  return(table)
}


#' Closed pathogen Characteristics
#'
#' @description 
#' Closed version of pathogen_characteristics, see that function for details.
#'
#' @param analytic This is the analytic data set that must include dssi_data
#'
#' @return An HTML table styled with kableExtra.
#' @export
#'
#' @examples
#' \dontrun{
#' }
closed_pathogen_characteristics <- function(analytic){
  confirm_stability_of_related_visual('pathogen_characteristics', '9345f25988dacdb135e795c1e2ab2201')

  inner_analytic <- analytic %>% filter(enrolled == TRUE)
  enrolled_tot <- nrow(inner_analytic)
  arms <- closed_arm_labels(analytic$treatment_arm)
  a_tot <- inner_analytic %>% filter(treatment_arm == arms[1]) %>% nrow()
  b_tot <- inner_analytic %>% filter(treatment_arm == arms[2]) %>% nrow()
  
  long_dssi_full <- inner_analytic %>%
    select(study_id, dssi_data, treatment_arm) %>%
    separate_rows(dssi_data, sep = ';;') %>%
    separate(dssi_data, into = c("redcap_repeat_instance", "date", "culture",
                                 "group", "id", "organism"), sep = ',,')
  long_dssi_a <- long_dssi_full %>% filter(treatment_arm == arms[1])
  long_dssi_b <- long_dssi_full %>% filter(treatment_arm == arms[2])
  
  cons_full <- inner_analytic %>%
    select(study_id, deep_ssi_any_gram_negative,
           deep_ssi_any_gram_positive, deep_ssi_polymicrobrial, deep_ssi_no_growth, treatment_arm)
  cons_a <- cons_full %>% filter(treatment_arm == arms[1])
  cons_b <- cons_full %>% filter(treatment_arm == arms[2])
  
  ids_full <- tibble(
    `Pathogen Type` = c("Any gram-positive organism", "Any gram-negative organism", "Polymicrobial infection",
                        "Culture negative", "Missing"),
    `N (% Enrolled)` = c(format_count_percent(sum(cons_full$deep_ssi_any_gram_positive, na.rm=TRUE), enrolled_tot),
                         format_count_percent(sum(cons_full$deep_ssi_any_gram_negative, na.rm=TRUE), enrolled_tot),
                         format_count_percent(sum(cons_full$deep_ssi_polymicrobrial, na.rm=TRUE), enrolled_tot),
                         format_count_percent(sum(cons_full$deep_ssi_no_growth, na.rm=TRUE), enrolled_tot),
                         format_count_percent(nrow(long_dssi_full %>% filter(is.na(id))), enrolled_tot))
  )
  ids_a <- tibble(
    `Pathogen Type` = c("Any gram-positive organism", "Any gram-negative organism", "Polymicrobial infection",
                        "Culture negative", "Missing"),
    `N (% Enrolled)` = c(format_count_percent(sum(cons_a$deep_ssi_any_gram_positive, na.rm=TRUE), a_tot),
                         format_count_percent(sum(cons_a$deep_ssi_any_gram_negative, na.rm=TRUE), a_tot),
                         format_count_percent(sum(cons_a$deep_ssi_polymicrobrial, na.rm=TRUE), a_tot),
                         format_count_percent(sum(cons_a$deep_ssi_no_growth, na.rm=TRUE), a_tot),
                         format_count_percent(nrow(long_dssi_a %>% filter(is.na(id))), a_tot))
  )
  ids_b <- tibble(
    `Pathogen Type` = c("Any gram-positive organism", "Any gram-negative organism", "Polymicrobial infection",
                        "Culture negative", "Missing"),
    `N (% Enrolled)` = c(format_count_percent(sum(cons_b$deep_ssi_any_gram_positive, na.rm=TRUE), b_tot),
                         format_count_percent(sum(cons_b$deep_ssi_any_gram_negative, na.rm=TRUE), b_tot),
                         format_count_percent(sum(cons_b$deep_ssi_polymicrobrial, na.rm=TRUE), b_tot),
                         format_count_percent(sum(cons_b$deep_ssi_no_growth, na.rm=TRUE), b_tot),
                         format_count_percent(nrow(long_dssi_b %>% filter(is.na(id))), b_tot))
  )
  
  top_microbes_full <- long_dssi_full %>%
    filter(organism!="NA" & (id=='gram_positive'|id=='gram_negative'|id=='enterococci'|
                               id=='staphylococci'|id=='streptococci'|id == 'candida'))
  top_microbes_a <- long_dssi_a %>%
    filter(organism!="NA" & (id=='gram_positive'|id=='gram_negative'|id=='enterococci'|
                               id=='staphylococci'|id=='streptococci'|id == 'candida'))
  top_microbes_b <- long_dssi_b %>%
    filter(organism!="NA" & (id=='gram_positive'|id=='gram_negative'|id=='enterococci'|
                               id=='staphylococci'|id=='streptococci'|id == 'candida'))
  
  top_positive_full <- top_microbes_full %>%
    filter(id=='gram_positive'|id=='enterococci'|id=='staphylococci'|id=='streptococci'|
             id == 'candida') %>%
    mutate(id = (str_to_title(str_replace_all(id, '_', ' ')))) %>%
    mutate(organism = paste0(id, ': ', organism)) %>%
    count(organism) %>%
    arrange(desc(n)) %>%
    slice_head(n=5) %>%
    rename(`Top Pathogens Detected (Gram Positive)`=organism) %>%
    rename("(N)"=n)
  top_negative_full <- top_microbes_full %>%
    filter(id=='gram_negative') %>%
    mutate(id = (str_to_title(str_replace_all(id, '_', ' ')))) %>%
    mutate(organism = paste0(id, ': ', organism)) %>%
    count(organism) %>%
    arrange(desc(n)) %>%
    slice_head(n=5) %>%
    rename(`Top Pathogens Detected (Gram Negative)`=organism) %>%
    rename("(N)"=n)
  top_positive_a <- top_microbes_a %>%
    filter(id=='gram_positive'|id=='enterococci'|id=='staphylococci'|id=='streptococci'|
             id == 'candida') %>%
    mutate(id = (str_to_title(str_replace_all(id, '_', ' ')))) %>%
    mutate(organism = paste0(id, ': ', organism)) %>%
    count(organism) %>%
    arrange(desc(n)) %>%
    slice_head(n=5) %>%
    rename(`Top Pathogens Detected (Gram Positive)`=organism) %>%
    rename("(N)"=n)
  top_negative_a <- top_microbes_a %>%
    filter(id=='gram_negative') %>%
    mutate(id = (str_to_title(str_replace_all(id, '_', ' ')))) %>%
    mutate(organism = paste0(id, ': ', organism)) %>%
    count(organism) %>%
    arrange(desc(n)) %>%
    slice_head(n=5) %>%
    rename(`Top Pathogens Detected (Gram Negative)`=organism) %>%
    rename("(N)"=n)
  top_positive_b <- top_microbes_b %>%
    filter(id=='gram_positive'|id=='enterococci'|id=='staphylococci'|id=='streptococci'|
             id == 'candida') %>%
    mutate(id = (str_to_title(str_replace_all(id, '_', ' ')))) %>%
    mutate(organism = paste0(id, ': ', organism)) %>%
    count(organism) %>%
    arrange(desc(n)) %>%
    slice_head(n=5) %>%
    rename(`Top Pathogens Detected (Gram Positive)`=organism) %>%
    rename("(N)"=n)
  top_negative_b <- top_microbes_b %>%
    filter(id=='gram_negative') %>%
    mutate(id = (str_to_title(str_replace_all(id, '_', ' ')))) %>%
    mutate(organism = paste0(id, ': ', organism)) %>%
    count(organism) %>%
    arrange(desc(n)) %>%
    slice_head(n=5) %>%
    rename(`Top Pathogens Detected (Gram Negative)`=organism) %>%
    rename("(N)"=n)
  
  ids_b <- ids_b %>%
    select(-`Pathogen Type`)
  
  top_positive_a <- top_positive_a %>% mutate(row = row_number())
  top_negative_a <- top_negative_a %>% mutate(row = row_number())
  top_positive_b <- top_positive_b %>% mutate(row = row_number())
  top_negative_b <- top_negative_b %>% mutate(row = row_number())
  ids_a <- ids_a %>% mutate(row = row_number())
  ids_b <- ids_b %>% mutate(row = row_number())
  
  out <- ids_a %>%
    full_join(ids_b, by = "row") %>%
    full_join(top_positive_a, by = "row") %>%
    full_join(top_negative_a, by = "row") %>%
    full_join(top_positive_b, by = "row") %>%
    full_join(top_negative_b, by = "row") %>%
    select(-row)
  colnames(out) <- c(
    "Pathogen Type", "N (% Enrolled)", "N (% Enrolled)",
    "Top Gram Positive", "N", 
    "Top Gram Negative", "N",
    "Top Gram Positive", "N",
    "Top Gram Negative", "N"
  )
  header <- c(" " = 1, setNames(c(1, 1, 4, 4), rep(arms, 2)))
  
  table <- kable(out, format = "html", align = 'l') %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_header_above(header) %>% 
    column_spec(4, extra_css = "border-left: 1px solid black;")
  return(table)
}

#' Overall complications closed
#'
#' @description 
#' Returns a table of the overall complications separated by Treatment Arm (Group A vs Group B).
#' Ordered by complication alphabetically (Other at bottom), then by relatedness, then by severity.
#'
#' @param analytic analytic data set that must include study_id, treatment_arm, complication_data
#' @param relatedness includes that column
#' @param WB if the study is Weight Bearing
#' @param breakout_other boolean. If TRUE, replaces "Other" with "Other: [other_info]". Defaults to FALSE.
#'
#' @return html table
#' @export
closed_overall_complications <- function(analytic, relatedness=TRUE, WB=NULL, breakout_other=FALSE, cols_spec=NULL){
  
  confirm_stability_of_related_visual('overall_complications', 'd7f60fa888f343b367ca11bf74556a5f')
  
  if (is.null(WB)) {
    df <- analytic %>%
      select(study_id, treatment_arm, complication_data) %>% 
      unzip_long_file(complication_data, into = c("redcap_event_name", "form_name", "event_type",
                                           "complication", "notes", "diagnosis_date", "relatedness_val",
                                           "severity_val", "treatment", "other_info"),
                      row_sep = ';new_row: ', col_sep = '\\|', fill = "right")
  } else {
    df <- analytic %>%
      select(study_id, treatment_arm, complication_data) %>% 
      unzip_long_file(complication_data, into = c("redcap_event_name", "visit_date", "complication", "diagnosis_date", 
                                           "relatedness_val", "severity_val", "treatment_related", "new_or_previous_diagnosis", 
                                           "form_notes", "other_info"),
                      row_sep = ';new_row: ', col_sep = '\\|', fill = "right")
  }
  
  rel_levels <- c("Definitely related", 
                  "Probably related", 
                  "Possibly related", 
                  "Unlikely related", 
                  "Unrelated", 
                  "Don't know")
  
  sev_levels <- c("Mild", 
                  "Moderate", 
                  "Severe and Undesirable", 
                  "Life-threatening or disabling", 
                  "Fatal")
  
  clean_df <- df %>%
    filter(!is.na(complication)) %>% 
    mutate(complication = str_trim(complication),
           relatedness_val = str_trim(relatedness_val),
           severity_val = str_trim(severity_val),
           other_info = str_trim(other_info)) %>%
    mutate(across(c(relatedness_val, severity_val), ~na_if(., ""))) %>%
    mutate(relatedness_val = factor(relatedness_val, levels = rel_levels), 
           severity_val = factor(severity_val, levels = sev_levels))
  
  if (breakout_other) {
    clean_df <- clean_df %>%
      mutate(complication = case_when(
        complication == "Other" & !is.na(other_info) & other_info != "" ~ paste0("Other: ", other_info),
        TRUE ~ complication))
  }
  
  # The two arm labels come from treatment_arm (sorted). With only one arm, a
  # fake arm is added and its column is filled with "." at the end.
  arm_info <- closed_arms_with_fake(analytic$treatment_arm)
  arms <- arm_info$arms
  fake_arm_added <- arm_info$fake_arm_added
  fake_arm <- arm_info$fake_arm

  if (relatedness) {
    table_data <- clean_df %>%
      group_by(complication, relatedness_val, severity_val) %>%
      summarise(N_A = sum(treatment_arm == arms[1], na.rm = TRUE),
                PTs_A = n_distinct(study_id[treatment_arm == arms[1]]),
                N_B = sum(treatment_arm == arms[2], na.rm = TRUE),
                PTs_B = n_distinct(study_id[treatment_arm == arms[2]]),
                .groups = 'drop') %>%
      arrange(complication == "Other",
              complication,
              relatedness_val,
              desc(severity_val))
    
  } else {
    table_data <- clean_df %>%
      group_by(complication, severity_val) %>%
      summarise( N_A = sum(treatment_arm == arms[1], na.rm = TRUE),
                 PTs_A = n_distinct(study_id[treatment_arm == arms[1]]),
                 N_B = sum(treatment_arm == arms[2], na.rm = TRUE),
                 PTs_B = n_distinct(study_id[treatment_arm == arms[2]]),
                 .groups = 'drop') %>%
      arrange(complication == "Other",
              complication, 
              desc(severity_val))
  }
  
  final_table <- table_data %>%
    mutate(
      !!paste0(arms[1], " (N[PTs])") := sprintf("%d[%d]", N_A, PTs_A),
      !!paste0(arms[2], " (N[PTs])") := sprintf("%d[%d]", N_B, PTs_B)
    ) %>%
    select(-N_A, -PTs_A, -N_B, -PTs_B) %>%
    rename(`Complication` = complication,
           `Severity` = severity_val)
  
  if(relatedness) {
    final_table <- final_table %>% rename(`Relatedness` = relatedness_val)
  }

  if (fake_arm_added) {
    final_table[[paste0(fake_arm, " (N[PTs])")]] <- "."
  }

  if (!is.null(cols_spec)) {
    final_table <- final_table %>%
      rename_with(~ unlist(cols_spec)[.x], .cols = names(cols_spec))
  }
  
  output <- kable(final_table, format = "html", align = 'l') %>%
    kable_styling("striped", full_width = F, position = "left") 
  
  return(output)
}

#' Overall serious adverse events by relatedness closed
#'
#' @description
#' This is the closed version of the overall_saes_by_relatedness function; see its documentation for details.
#'
#' @param analytic analytic data set that must include study_id, treatment_arm, sae_data
#' @param five_levels defaults to FALSE, which shows the medical monitor's seven levels. TRUE groups them into
#' Definitely, Probably, Possibly, Unlikely (possibly not and probably not related) and Unrelated (definitely not
#' related), and keeps Unable to Determine and Not Yet Assessed as their own rows
#'
#' @return html table
#' @export
#'
#' @examples
#' closed_overall_saes_by_relatedness("Replace with Analytic Tibble")
closed_overall_saes_by_relatedness <- function(analytic, five_levels = FALSE){
  confirm_stability_of_related_visual('overall_saes_by_relatedness', '16d02e11ee0959ff8073b91a742607b0')
  
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("treatment_arm", "sae_data"),
    example_types = c("TreatmentArm", "(';new_row: ', '|')FacilityCode|Character|Boolean|Date|Date|Number|NamedCategory['Possibly Related' 'Unrelated']|NamedCategory['Definitely Related' 'Probably Related' 'Possibly Related' 'Unable to Determine' 'Possibly Not Related' 'Probably Not Related' 'Definitely Not Related']|Category|Category"))
  
  rel_levels <- c("Definitely Related", "Probably Related", "Possibly Related", "Unable to Determine",
                  "Possibly Not Related", "Probably Not Related", "Definitely Not Related", "Not Yet Assessed")
  
  arms <- closed_arms_with_fake(analytic$treatment_arm)$arms
  
  # sae_data carries its own placeholder treatment_arm field, so it is renamed here
  sae_df <- analytic %>%
    select(study_id, treatment_arm, sae_data) %>%
    filter(!is.na(sae_data)) %>%
    unzip_long_file(sae_data, into = c("facilitycode", "sae_treatment_arm", "treatment_received", "consent_date",
                                       "sae_dt_event", "age", "sae_relatedness_injury", "sae_relatedness_treatment",
                                       "sae_outcome", "sae_describe"),
                    row_sep = ";new_row: ", col_sep = "\\|") %>%
    mutate(relatedness_val = ifelse(sae_relatedness_treatment %in% rel_levels, sae_relatedness_treatment, "Not Yet Assessed"))
  
  if (five_levels) {
    rel_levels <- c("Definitely Related", "Probably Related", "Possibly Related", "Unlikely Related", "Unrelated",
                    "Unable to Determine", "Not Yet Assessed")
    sae_df <- sae_df %>%
      mutate(relatedness_val = case_when(
        relatedness_val %in% c("Possibly Not Related", "Probably Not Related") ~ "Unlikely Related",
        relatedness_val == "Definitely Not Related" ~ "Unrelated",
        TRUE ~ relatedness_val))
  }
  
  final_table <- sae_df %>%
    mutate(relatedness_val = factor(relatedness_val, levels = rel_levels)) %>%
    group_by(relatedness_val, .drop = FALSE) %>%
    summarise(N_A = sum(treatment_arm %in% arms[1]),
              PTs_A = n_distinct(study_id[treatment_arm %in% arms[1]]),
              N_B = sum(treatment_arm %in% arms[2]),
              PTs_B = n_distinct(study_id[treatment_arm %in% arms[2]]),
              .groups = "drop") %>%
    transmute(`Relatedness to Treatment (per Medical Monitor)` = as.character(relatedness_val),
              !!paste0(arms[1], " (N[PTs])") := sprintf("%d[%d]", N_A, PTs_A),
              !!paste0(arms[2], " (N[PTs])") := sprintf("%d[%d]", N_B, PTs_B))
  
  output <- kable(final_table, format = "html", align = "l") %>%
    kable_styling("striped", full_width = F, position = "left")
  
  return(output)
}


#' Closed enrollment by site Tobra and Sextant (variable discontinued)
#'
#' @description 
#' This is the closed version of the enrollment_status_by_site_consent_pre_screening_ii function; see its documentation
#' for details.
#'
#' @param analytic analytic data set that must include constructs screened, eligible, refused, consented, 
#' not_consented, not_randomized, consented_and_randomized, enrolled, site_certification_date, 
#' facilitycode, screened_date, randomized, consent_date, discontinued, treatment_arm, 
#' @param days the number of last days to include in the last days summary section of the table
#' @param discontinued the name of the construct where you can specify your discontinued construct like 
#' 'discontinued' or 'adjudicated_discontinued' (defaults to 'discontinued')
#' @param discontinued_colname this determines the label applied to the discontinued column of your 
#' choosing (defaults to 'Discontinued')
#' @param include_exclusive_safety_set this is a toggle that will include a exclusive_safety_set construct 
#' if you want it included (defaults to FALSE)
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_enrollment_status_by_site_consent_pre_screening_ii("Replace with Analytic Tibble")
#' closed_enrollment_status_by_site_consent_pre_screening_ii("Replace with Analytic Tibble", only_total = TRUE)
#' 
closed_enrollment_status_by_site_consent_pre_screening_ii <- function(analytic, discontinued="discontinued", 
                                                                      discontinued_colname="Discontinued", 
                                                                      only_total=FALSE, footnotes = NULL){
  
  
  #NOTE: USES OPEN VERSION IN A STACKED FORMAT, AUTOMATICALLY SYNCED (2026-05-13)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_status_by_site_consent_pre_screening_ii(df_a,discontinued=discontinued,discontinued_colname=discontinued_colname,only_total=only_total),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_status_by_site_consent_pre_screening_ii(df_b,discontinued=discontinued,discontinued_colname=discontinued_colname,only_total=only_total))
  } else{
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_status_by_site_consent_pre_screening_ii(df_a,discontinued=discontinued,discontinued_colname=discontinued_colname,only_total=only_total) %>% add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_status_by_site_consent_pre_screening_ii(df_b,discontinued=discontinued,discontinued_colname=discontinued_colname,only_total=only_total) %>% add_footnote(footnotes, notation="number", escape = FALSE))
  }
  
  return(out)
}



#' Closed enrollment by site Tobra and Sextant (variable discontinued)
#'
#' @description 
#' This is the closed version of the enrollment_status_by_site_var_discontinued_ii function; see its documentation
#' for details.
#'
#' @param analytic analytic data set that must include constructs screened, eligible, refused, consented, 
#' not_consented, not_randomized, consented_and_randomized, enrolled, site_certification_date, 
#' facilitycode, screened_date, randomized, consent_date, discontinued, treatment_arm, 
#' @param days the number of last days to include in the last days summary section of the table
#' @param discontinued the name of the construct where you can specify your discontinued construct like 
#' 'discontinued' or 'adjudicated_discontinued' (defaults to 'discontinued')
#' @param discontinued_colname this determines the label applied to the discontinued column of your 
#' choosing (defaults to 'Discontinued')
#' @param include_exclusive_safety_set this is a toggle that will include a exclusive_safety_set construct 
#' if you want it included (defaults to FALSE)
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_enrollment_status_by_site_var_discontinued_ii("Replace with Analytic Tibble")
#' closed_enrollment_status_by_site_var_discontinued_ii("Replace with Analytic Tibble", only_totals = TRUE)
#' 
closed_enrollment_status_by_site_var_discontinued_ii <- function(analytic, discontinued="discontinued", 
                                                       discontinued_colname="Discontinued", only_total=FALSE, footnotes = NULL){
  
  
  #NOTE: USES OPEN VERSION IN A STACKED FORMAT, AUTOMATICALLY SYNCED (2026-05-13)
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  df_a <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[1])
  
  df_b <- analytic %>% 
    filter(is.na(treatment_arm)|treatment_arm == arms[2])
  
  if(is.null(footnotes)){
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_a, discontinued=discontinued, discontinued_colname=discontinued_colname,only_total=only_total),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_b, discontinued=discontinued, discontinued_colname=discontinued_colname,only_total=only_total))
  } else{
    out <- paste0("<h4> </h4><br /><h4>", arms[1], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_a, discontinued=discontinued, discontinued_colname=discontinued_colname,only_total=only_total) %>% add_footnote(footnotes, notation="number", escape = FALSE),
                  "<h4>", arms[2], "</h4><br />",
                  enrollment_status_by_site_var_discontinued_ii(df_b, discontinued=discontinued, discontinued_colname=discontinued_colname,only_total=only_total) %>% add_footnote(footnotes, notation="number", escape = FALSE))
  }
  
  return(out)
}


#' Closed Survival Analysis Bayesian Poisson Noninferiority
#'
#' @description This function divides the time to event (event or time to last observation) into
#' prespecified intervals and performs a Bayesian Poisson regression (the Poisson representation of a
#' piecewise-exponential proportional-hazards model) to estimate the hazard of an event through
#' outcome_length days. Hazards are converted to proportions, and the group difference with its 95
#' percent credible interval is used to apply a noninferiority decision rule.
#'
#' Requires the brms package (and the cmdstanr package when backend = "cmdstanr"; by default
#' CmdStan must already be installed and configured; the function never installs it).
#' All installation, compilation, and sampling output is suppressed; the only output is the
#' returned HTML table.
#'
#' @param analytic This is the analytic dataset that must include enrolled, treatment_arm, and study_id
#' @param type_construct the name of the column of the analytic dataset that must include whether the outcome for that participant was a check or event
#' @param days_construct the name of the column of the analytic dataset that must include the number of days till check or event
#' @param outcome_length number of days for this outcome (defaults to 365)
#' @param minimum_days participants whose follow-up is at or below this many days are dropped before the interval split (defaults to 0). A participant with no follow-up time enters no interval, so the default drops only those. Raising it also drops any event that occurred at or before the threshold, and applies delayed entry: follow-up before minimum_days contributes no person-time, interval boundaries at or below it are dropped, and the baseline hazard (and the risk it integrates to) starts at minimum_days. Ignored when entry_construct is supplied.
#' @param entry_construct optional name of a column holding each participant's risk-entry DAY on the analysis time scale (e.g. definitive-fixation day 90 expressed on the Time Zero clock). When supplied, entry is participant-specific and the entry day itself is inclusive: risk begins at the start of that day, so an event on the entry day has nonzero exposure. Participants with a qualifying event before their entry day are excluded from the risk set (the event ends primary follow-up), as are participants censored before entry. The first hazard interval runs from each participant's entry to the first value of cuts and so has participant-specific width; cuts must then be the fixed interval stop points ONLY (e.g. c(180, 270, 365)), strictly increasing, ending at outcome_length, with every value greater than every entry day. Posterior risks are standardized over the participant-specific risk-window widths, averaged across all risk-set participants.
#' @param cuts interval boundaries for the piecewise baseline hazard; must start at 0 and end at outcome_length.
#' These should be selected and locked before unmasking (defaults to quarterly intervals c(0, 90, 180, 270, 365))
#' @param ni_margin noninferiority margin for the risk difference (defaults to 0.10)
#' @param control_arm value of treatment_arm treated as the control group (defaults to "Group A")
#' @param baseline_prior_mean prior mean for each log baseline-hazard interval coefficient (defaults to -8.24, the SAP's prospectively calibrated center anchored to the 8.25 percent planning risk)
#' @param baseline_prior_sd prior standard deviation for each interval coefficient (defaults to 0.75, per the SAP)
#' @param treatment_prior_sd prior standard deviation for the treatment log hazard ratio, centered at no effect (defaults to 1)
#' @param arm_labels named chr vec, c("0" = "Control", "1" = "Treatment")
#' @param outcome_label label for the outcome row of the table
#' @param chains number of MCMC chains (defaults to 4)
#' @param iter total iterations per chain (defaults to 4000)
#' @param warmup warmup iterations per chain (defaults to 2000)
#' @param cores number of cores for sampling (defaults to 4)
#' @param seed random seed for sampling (defaults to 20260713)
#' @param adapt_delta target acceptance rate passed to the sampler (defaults to 0.95)
#' @param backend brms backend, "cmdstanr" or "rstan" (defaults to "cmdstanr")
#' @param return_fit when TRUE, return a list carrying the fitted brms object, the
#'   person- and interval-level data the model saw, the transformed posterior draws,
#'   sampler diagnostics, and all settings, alongside the result table (as
#'   \code{result_table}). Defaults to FALSE, returning only the HTML table.
#' @param show_ni_decision when TRUE (the default), the result table carries the
#'   Noninferior Yes/No verdict column. Set FALSE for supportive, sensitivity,
#'   and subgroup tables: the noninferiority decision applies only to the
#'   primary analysis, so those tables keep Pr(Difference < margin) but drop
#'   the verdict cell. Display-only: the model, the diagnostic gate, and the
#'   returned posterior (including \code{noninferior}) are unchanged.
#' @param blinded when TRUE, ignores the real treatment_arm and deterministically reassigns
#' arms from the digit sum of study_id (even = "Group A", odd = "Group B") so the table can be
#' produced without unmasking (defaults to FALSE)
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_survival_analysis_bayes_poisson("Replace with Analytic Tibble",
#'                                        type_construct = "surgery_or_healed_type",
#'                                        days_construct = "surgery_or_healed_days")
#' }
closed_survival_analysis_bayes_poisson <- function(analytic, type_construct, days_construct,
                                                   outcome_length = 365,
                                                   minimum_days = 0,
                                                   entry_construct = NULL,
                                                   cuts = c(0, 90, 180, 270, 365),
                                                   ni_margin = 0.10,
                                                   control_arm = "Group A",
                                                   baseline_prior_mean = -8.24,
                                                   baseline_prior_sd = 0.75,
                                                   treatment_prior_sd = 1,
                                                   arm_labels = c(`0` = "Control", `1` = "Treatment"),
                                                   outcome_label = "Outcome",
                                                   chains = 4, iter = 4000, warmup = 2000, cores = 4,
                                                   seed = 20260713, adapt_delta = 0.95,
                                                   backend = "cmdstanr",
                                                   blinded = FALSE,
                                                   show_ni_decision = TRUE,
                                                   return_fit = FALSE){
  if (!requireNamespace("brms", quietly = TRUE)) {
    stop("closed_survival_analysis_bayes_poisson requires the brms package; please install it.")
  }
  if (backend == "cmdstanr" && !requireNamespace("cmdstanr", quietly = TRUE)) {
    stop("backend = \"cmdstanr\" requires the cmdstanr package; please install it or use backend = \"rstan\".")
  }
  if (is.null(entry_construct)) {
    if (cuts[1] != 0 || cuts[length(cuts)] != outcome_length) {
      stop("cuts must start at 0 and end at outcome_length")
    }
  } else {
    if (any(diff(cuts) <= 0) || cuts[length(cuts)] != outcome_length) {
      stop("with entry_construct, cuts must be strictly increasing fixed stop points ending at outcome_length")
    }
  }
  
  # CmdStan itself is deliberately NOT installed here: runtime installation
  # belongs in environment setup, not inside the statistical workhorse. With
  # backend = "cmdstanr", a working CmdStan toolchain is a precondition.

  # ── Blinded mode: deterministic dummy arms from study_id ────────────────
  if (blinded) {
    dummy_labels <- blinded_arm_labels(analytic$treatment_arm, control_arm)
    assign_group <- function(study_id) {
      digit_sum <- sapply(
        strsplit(gsub("[^0-9]", "", as.character(study_id)), ""),
        function(d) sum(as.integer(d))
      )
      if_else(digit_sum %% 2 == 0, dummy_labels[1], dummy_labels[2])
    }

    analytic <- analytic %>%
      mutate(treatment_arm = assign_group(study_id))
  }
  
  analytic <- analytic %>%
    select(study_id, enrolled, treatment_arm, !!sym(type_construct), !!sym(days_construct),
           any_of(entry_construct))

  # ── Validate the arm labels ─────────────────────────────────────────────
  # Every non-control level would otherwise be treated as the treatment arm,
  # which silently misclassifies a typo or an unexpected third level. The
  # estimand is treatment minus control, so the mapping must be exact.
  arm_levels <- unique(stats::na.omit(analytic %>% filter(enrolled) %>% pull(treatment_arm)))
  if (!control_arm %in% arm_levels) {
    stop(sprintf("control_arm \"%s\" does not appear in treatment_arm (levels found: %s)",
                 control_arm, paste(arm_levels, collapse = ", ")))
  }
  if (length(arm_levels) != 2) {
    stop(sprintf("expected exactly two treatment arms, found %d (%s)",
                 length(arm_levels), paste(arm_levels, collapse = ", ")))
  }

  # ── Prep data ───────────────────────────────────────────────────────────
  dat <- analytic %>%
    filter(enrolled) %>%
    rename(type = !!sym(type_construct),
           days = !!sym(days_construct)) %>%
    mutate(
      days  = as.numeric(days),
      # Treatment indicator: control arm = 0, treatment = 1
      trt   = as.integer(treatment_arm != control_arm),
      # Primary event must occur within outcome_length days. A favorable_event
      # (healed carry-forward) is event-free follow-up, not an event.
      event = as.integer(!type %in% c("check", "favorable_event") & !is.na(days) & days <= outcome_length),
      # Follow-up time is event day for events;
      # otherwise last known event-free day, capped at outcome_length
      time  = ifelse(event == 1, days, pmin(days, outcome_length))
    ) %>%
    filter(!is.na(time) & !is.na(trt))

  if (is.null(entry_construct)) {
    # Participants whose follow-up is at or below minimum_days are dropped. At the
    # default of 0 this drops only participants with no follow-up time, who enter
    # no interval and so contribute no exposure and no events and have no row in
    # the interval split.
    dat <- dat %>%
      filter(time > minimum_days)

    # Delayed entry: follow-up before minimum_days contributes no person-time, so
    # the piecewise baseline hazard begins at minimum_days and cut points at or
    # below it are dropped. With minimum_days = 0 the cuts are unchanged. The
    # posterior risks then integrate the hazard over (minimum_days, outcome_length]
    # only, so no interval is left with exposure but structurally zero events.
    cuts <- c(minimum_days, cuts[cuts > minimum_days])

    dat <- dat %>% mutate(entry_boundary = cuts[1])
  } else {
    # Participant-specific delayed entry. The entry day itself is inclusive, so
    # the continuous risk boundary is the start of the entry day: entry_day - 1.
    # A qualifying event before the entry day ends primary follow-up and the
    # participant never enters the risk set; a censoring at or before the
    # boundary contributes nothing.
    dat <- dat %>%
      mutate(entry_day = suppressWarnings(as.numeric(.data[[entry_construct]])),
             entry_boundary = entry_day - 1) %>%
      filter(!is.na(entry_day)) %>%
      filter(!(event == 1 & time < entry_day)) %>%
      filter(time > entry_boundary)

    if (nrow(dat) > 0 && any(cuts[1] <= max(dat$entry_boundary))) {
      stop("with entry_construct, every value of cuts must exceed every participant's entry boundary")
    }
  }

  if (anyDuplicated(dat$study_id) > 0) {
    stop("duplicate study_id rows in the analysis data; each participant must appear exactly once")
  }
  if (any(is.infinite(dat$time))) {
    stop("non-finite follow-up times in the analysis data")
  }
  if (length(unique(dat$trt)) < 2) {
    stop("after delayed-entry filtering, only one treatment arm remains in the risk set")
  }
  stopifnot(all(dat$trt %in% c(0, 1)))
  stopifnot(all(dat$event %in% c(0, 1)))
  stopifnot(all(dat$time <= outcome_length))

  if (is.null(entry_construct)) {
    interval_start <- head(cuts, -1)
    interval_stop  <- tail(cuts, -1)
  } else {
    # First interval runs from each participant's own entry boundary to cuts[1];
    # its start is participant-specific, so only the stops are global here.
    interval_start <- c(NA_real_, head(cuts, -1))
    interval_stop  <- cuts
  }
  interval_width <- interval_stop - interval_start
  number_intervals <- length(interval_stop)

  # ── Convert each participant into interval records ─────────────────────
  split_participant <- function(i) {

    starts_i <- interval_start
    if (!is.null(entry_construct)) starts_i[1] <- dat$entry_boundary[i]

    # Include every interval entered by this participant
    entered <- starts_i < dat$time[i]

    starts <- starts_i[entered]
    stops  <- interval_stop[entered]

    data.frame(
      study_id = dat$study_id[i],
      trt      = dat$trt[i],
      interval = factor(
        which(entered),
        levels = seq_len(number_intervals)
      ),

      # Amount of time contributed during the interval
      exposure = pmin(stops, dat$time[i]) - starts,

      # Event occurs only in the interval containing the event time
      event = as.integer(
        dat$event[i] == 1 &
          dat$time[i] > starts &
          dat$time[i] <= stops
      )
    )
  }
  long_data <- do.call(
    rbind,
    lapply(seq_len(nrow(dat)), split_participant)
  )

  stopifnot(all(long_data$exposure > 0))

  # SAP 11.3: every event must appear exactly once, and summed interval
  # exposure must equal each participant's observed primary risk time.
  exposure_sums <- tapply(long_data$exposure, as.character(long_data$study_id), sum)
  expected_time <- setNames(dat$time - dat$entry_boundary, as.character(dat$study_id))
  stopifnot(max(abs(exposure_sums[names(expected_time)] - expected_time)) < 1e-8)
  event_sums <- tapply(long_data$event, as.character(long_data$study_id), sum)
  stopifnot(all(event_sums[as.character(dat$study_id)] == dat$event))

  # ── Priors ──────────────────────────────────────────────────────────────
  # Interval priors are broad log baseline-hazard priors; the treatment
  # prior is centered at no treatment effect.
  model_priors <- do.call(c, c(
    lapply(seq_len(number_intervals), function(k) {
      brms::prior_string(
        sprintf("normal(%s, %s)", baseline_prior_mean, baseline_prior_sd),
        class = "b", coef = paste0("interval", k)
      )
    }),
    list(brms::prior_string(
      sprintf("normal(0, %s)", treatment_prior_sd),
      class = "b", coef = "trt"
    ))
  ))

  # ── Fit the Bayesian piecewise-exponential model ────────────────────────
  # capture.output + silent/refresh keep compilation and sampling progress
  # off the console so the returned table is the only output
  # Compilation/progress chatter is captured, but sampler WARNINGS are not
  # suppressed: a warning from the sampler is evidence about the fit.
  invisible(utils::capture.output(suppressMessages(
    primary_fit <- brms::brm(
      event ~ 0 + interval + trt + offset(log(exposure)),
      data    = long_data,
      family  = poisson(link = "log"),
      prior   = model_priors,
      chains  = chains,
      iter    = iter,
      warmup  = warmup,
      cores   = cores,
      seed    = seed,
      backend = backend,
      control = list(adapt_delta = adapt_delta),
      silent  = 2,
      refresh = 0
    )
  ), type = "output"))

  # ── Posterior draws (chain structure retained for diagnostics) ──────────
  dd <- posterior::as_draws_df(primary_fit)
  draws <- as.data.frame(dd)

  baseline_names <- paste0("b_interval", seq_len(number_intervals))

  missing_parameters <- setdiff(c(baseline_names, "b_trt"), names(draws))
  if (length(missing_parameters) > 0) {
    stop(
      "Expected posterior parameters were not found: ",
      paste(missing_parameters, collapse = ", "),
      ". Check the coefficient names produced by brms."
    )
  }

  # ── Risks and risk difference ───────────────────────────────────────────
  # Each interval coefficient is the log baseline hazard for the control
  # group during that interval.
  baseline_hazards <- exp(as.matrix(draws[, baseline_names, drop = FALSE]))

  hazard_ratio_draws <- exp(draws$b_trt)

  if (is.null(entry_construct)) {
    control_cumulative_hazard <- as.numeric(baseline_hazards %*% interval_width)

    treatment_cumulative_hazard <- control_cumulative_hazard * hazard_ratio_draws

    control_risk   <- 1 - exp(-control_cumulative_hazard)
    treatment_risk <- 1 - exp(-treatment_cumulative_hazard)
  } else {
    # Interval hazards are integrated over each participant's risk-window widths
    # (the first width is participant-specific), and arm-level posterior risks
    # are the average of those participant-level risks over every risk-set
    # participant, per the revised SAP. width_matrix is participants x intervals.
    width_matrix <- matrix(rep(interval_width, each = nrow(dat)), nrow = nrow(dat))
    width_matrix[, 1] <- interval_stop[1] - dat$entry_boundary

    cumulative_hazard_by_participant <- baseline_hazards %*% t(width_matrix)  # draws x participants

    control_risk   <- rowMeans(1 - exp(-cumulative_hazard_by_participant))
    treatment_risk <- rowMeans(1 - exp(-cumulative_hazard_by_participant * hazard_ratio_draws))
  }

  # Primary estimand
  risk_difference <- treatment_risk - control_risk

  # ── Noninferiority decision rule ────────────────────────────────────────
  upper_credible_limit <- unname(quantile(risk_difference, 0.975))
  posterior_probability_below_margin <- mean(risk_difference < ni_margin)
  noninferior <- upper_credible_limit < ni_margin

  # ── Diagnostic gate (fail-closed, always on) ────────────────────────────
  # Criteria originate in the study statistician's analysis package,
  # strengthened per SAP_Issues_and_Questions.md section 5. A fit that cannot
  # demonstrate trustworthy sampling must not produce a reported result, so
  # any failure stops with an explanation instead of returning a table.
  # Failed diagnostic extraction counts as failure, never as a pass.
  gate_failures <- character(0)
  gate <- function(ok, msg) if (!isTRUE(ok)) gate_failures <<- c(gate_failures, msg)

  np <- tryCatch(brms::nuts_params(primary_fit), error = function(e) NULL)
  if (is.null(np)) {
    gate(FALSE, "sampler diagnostics could not be extracted")
    divergences <- NA_real_; treedepth_hits <- NA_real_; ebfmi <- NA_real_
  } else {
    divergences    <- sum(np$Value[np$Parameter == "divergent__"])
    treedepth_hits <- sum(np$Value[np$Parameter == "treedepth__"] >= 10)
    en    <- np[np$Parameter == "energy__", ]
    ebfmi <- sapply(split(en$Value, en$Chain),
                    function(e) sum(diff(e)^2) / length(e) / stats::var(e))
    gate(divergences == 0, sprintf("divergent transitions: %d (must be 0)", divergences))
    gate(treedepth_hits == 0, sprintf("maximum-treedepth hits: %d (must be 0)", treedepth_hits))
    gate(all(is.finite(ebfmi)) && all(ebfmi >= 0.2),
         sprintf("E-BFMI by chain: %s (every chain must be >= 0.2)",
                 paste(round(ebfmi, 2), collapse = ", ")))
  }

  par_summary <- tryCatch(posterior::summarise_draws(
    posterior::subset_draws(posterior::as_draws_array(primary_fit),
                            variable = c(baseline_names, "b_trt")),
    "rhat", "ess_bulk", "ess_tail"), error = function(e) NULL)
  derived_draws <- tryCatch(posterior::as_draws_df(data.frame(
    .chain = dd$.chain, .iteration = dd$.iteration, .draw = dd$.draw,
    control_risk = control_risk, treatment_risk = treatment_risk,
    risk_difference = risk_difference)), error = function(e) NULL)
  derived_summary <- tryCatch(posterior::summarise_draws(
    derived_draws, "rhat", "ess_bulk", "ess_tail"), error = function(e) NULL)

  for (summ in list(model = par_summary, derived = derived_summary)) {
    if (is.null(summ)) {
      gate(FALSE, "R-hat / effective-sample-size diagnostics could not be computed")
    } else {
      gate(all(is.finite(summ$rhat)) && all(summ$rhat <= 1.01),
           sprintf("R-hat above 1.01: %s",
                   paste(sprintf("%s=%.3f", summ$variable, summ$rhat)[!is.finite(summ$rhat) | summ$rhat > 1.01], collapse = ", ")))
      gate(all(is.finite(summ$ess_bulk)) && all(summ$ess_bulk >= 400),
           sprintf("bulk effective sample size below 400: %s",
                   paste(sprintf("%s=%.0f", summ$variable, summ$ess_bulk)[!is.finite(summ$ess_bulk) | summ$ess_bulk < 400], collapse = ", ")))
      gate(all(is.finite(summ$ess_tail)) && all(summ$ess_tail >= 400),
           sprintf("tail effective sample size below 400: %s",
                   paste(sprintf("%s=%.0f", summ$variable, summ$ess_tail)[!is.finite(summ$ess_tail) | summ$ess_tail < 400], collapse = ", ")))
    }
  }

  # The decision must be simulation-stable: if the risk difference's 97.5th
  # percentile sits within 3 Monte Carlo standard errors of the margin,
  # sampling noise could change the verdict - sample more instead of reporting.
  mcse_q975 <- tryCatch(unname(posterior::mcse_quantile(
    posterior::extract_variable_matrix(derived_draws, "risk_difference"),
    probs = 0.975)), error = function(e) NA_real_)
  gate(is.finite(mcse_q975),
       "the Monte Carlo standard error of the risk-difference 97.5th percentile could not be computed")
  if (is.finite(mcse_q975)) {
    gate(abs(upper_credible_limit - ni_margin) > 3 * mcse_q975,
         sprintf("the risk-difference 97.5th percentile (%.4f) is within 3 Monte Carlo standard errors (MCSE %.5f) of the %.2f margin; increase iter until the noninferiority decision is simulation-stable",
                 upper_credible_limit, mcse_q975, ni_margin))
  }

  if (length(gate_failures) > 0) {
    stop("Diagnostic gate failed - the fit must not produce a reported result:\n- ",
         paste(gate_failures, collapse = "\n- "))
  }

  # ── Build table ─────────────────────────────────────────────────────────
  make_cell <- function(x, percent = TRUE) {
    scale <- if (percent) 100 else 1
    sprintf("%.1f (%.1f, %.1f)",
            scale * median(x),
            scale * unname(quantile(x, 0.025)),
            scale * unname(quantile(x, 0.975)))
  }

  n_counts <- dat %>% count(trt)
  n_zero <- n_counts$n[n_counts$trt == 0]
  n_one  <- n_counts$n[n_counts$trt == 1]
  ev_zero <- sum(dat$event[dat$trt == 0])
  ev_one  <- sum(dat$event[dat$trt == 1])

  hdr_zero <- sprintf("%s (n=%d) (%%)", arm_labels["0"], n_zero)
  hdr_one  <- sprintf("%s (n=%d) (%%)", arm_labels["1"], n_one)

  # First row carries the raw observed counts so the modeled risks below can
  # always be read against the data that produced them.
  out_tbl <- tibble(
    " " = c("Observed events / n", outcome_label),
    !!hdr_one  := c(sprintf("%d / %d", ev_one, n_one), make_cell(treatment_risk)),
    !!hdr_zero := c(sprintf("%d / %d", ev_zero, n_zero), make_cell(control_risk)),
    "Difference (95% CrI)"   := c("", make_cell(risk_difference)),
    "Hazard Ratio (95% CrI)" := c("", make_cell(hazard_ratio_draws, percent = FALSE)),
    !!sprintf("Pr(Difference < %.0f%%)", 100 * ni_margin) := c("", sprintf("%.4f", posterior_probability_below_margin))
  )
  # The Noninferior Yes/No verdict cell appears only when requested: the
  # decision rule belongs to the primary analysis alone (8/30 statistician
  # direction). The posterior probability against the margin stays in every
  # table; only the verdict is primary-specific.
  if (show_ni_decision) {
    out_tbl <- out_tbl %>%
      mutate("Noninferior" := c("", ifelse(noninferior, "Yes", "No")))
  }

  header <- c(" " = 1)
  header[sprintf("Bayesian %d-Day Risk (95%% Credible Interval)", outcome_length)] <- 2
  header["Treatment Effect"] <- 2
  header["Noninferiority"] <- if (show_ni_decision) 2 else 1

  table <- kable(out_tbl, format = "html", align = "l") %>%
    add_header_above(header) %>%
    kable_styling("striped", full_width = FALSE, position = "left")

  if (return_fit) {
    # Opt-in analysis object: the fitted model, the exact data it saw, the
    # transformed posterior, sampler diagnostics, and every setting - what a
    # reviewer needs to check, reproduce, or explain the result. The default
    # return stays the HTML table so existing callers are untouched.
    diagnostics <- list(
      model_summary   = par_summary,
      derived_summary = derived_summary,
      divergences     = divergences,
      treedepth_hits  = treedepth_hits,
      ebfmi           = ebfmi,
      mcse_rd_q975    = mcse_q975,
      gate            = "passed"
    )
    return(list(
      result_table  = table,
      fit           = primary_fit,
      person_data   = dat,
      interval_data = long_data,
      posterior = list(
        control_risk    = control_risk,
        treatment_risk  = treatment_risk,
        risk_difference = risk_difference,
        hazard_ratio    = hazard_ratio_draws,
        upper_credible_limit = upper_credible_limit,
        posterior_probability_below_margin = posterior_probability_below_margin,
        noninferior     = noninferior
      ),
      diagnostics = diagnostics,
      settings = list(
        type_construct = type_construct, days_construct = days_construct,
        entry_construct = entry_construct, cuts = cuts, outcome_length = outcome_length,
        minimum_days = minimum_days, ni_margin = ni_margin, control_arm = control_arm,
        arm_labels = arm_labels, baseline_prior_mean = baseline_prior_mean,
        baseline_prior_sd = baseline_prior_sd, treatment_prior_sd = treatment_prior_sd,
        chains = chains, iter = iter, warmup = warmup, cores = cores, seed = seed,
        backend = backend, adapt_delta = adapt_delta, blinded = blinded,
        versions = list(
          R = as.character(getRversion()),
          VisualizationLibrary = tryCatch(as.character(utils::packageVersion("VisualizationLibrary")), error = function(e) NA_character_),
          brms = tryCatch(as.character(utils::packageVersion("brms")), error = function(e) NA_character_),
          backend_pkg = tryCatch(as.character(utils::packageVersion(backend)), error = function(e) NA_character_)
        ),
        person_data_hash   = tryCatch(rlang::hash(dat), error = function(e) NA_character_),
        interval_data_hash = tryCatch(rlang::hash(long_data), error = function(e) NA_character_)
      )
    ))
  }

  return(table)
}


#' closed Persistent pain
#'
#' @description
#' Returns the persistent pain shell for a trial's secondary outcomes, split by
#' partially unmasked treatment assignment. BPI severity and BPI interference at 3,
#' 6 and 12 months, reported as n, mean (SD), and the proportion with severe pain.
#' Severe is a subscale score of 7 or above, per SAP section 11.2. This is the
#' closed version of persistent_pain.
#'
#' @param analytic enrolled, treatment_arm, bpi_severity_score and bpi_interference_score 3mo - 12mo constructs
#' @param include_severe include the categorised Severe (7-10) columns (defaults to TRUE).
#' Set FALSE for a trial whose SAP analyses BPI only as a continuous scale.
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_persistent_pain("Replace with Analytic Tibble")
#'
closed_persistent_pain <- function(analytic, include_severe = TRUE){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c('enrolled', 'treatment_arm',
                           'bpi_severity_score_3mo', 'bpi_severity_score_6mo', 'bpi_severity_score_12mo',
                           'bpi_interference_score_3mo', 'bpi_interference_score_6mo',
                           'bpi_interference_score_12mo'),
    example_types = c("Boolean", "TreatmentArm", "Number", "Number", "Number",
                      "Number", "Number", "Number"))

  confirm_stability_of_related_visual('persistent_pain', 'f214e3dfb779c808e402085333c32ed6')

  df <- analytic %>%
    select(enrolled, treatment_arm,
           bpi_severity_score_3mo, bpi_severity_score_6mo, bpi_severity_score_12mo,
           bpi_interference_score_3mo, bpi_interference_score_6mo, bpi_interference_score_12mo) %>%
    filter(enrolled)

  # The two arm labels are detected from the treatment_arm column (sorted);
  # anything but exactly two non-missing levels stops loudly instead of
  # rendering a table of zeros.
  arms <- sort(unique(stats::na.omit(analytic$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }

  df_a <- df %>% filter(treatment_arm == arms[1])
  df_b <- df %>% filter(treatment_arm == arms[2])

  inner_data_extractor <- function(prefix, inner_df) {
    recode_map <- setNames(c("3 Months", "6 Months", "12 Months"),
                           paste0(prefix, c("3mo", "6mo", "12mo")))

    long <- inner_df %>%
      select(paste0(prefix, c("3mo", "6mo", "12mo"))) %>%
      pivot_longer(cols = everything(), names_to = "timepoint", values_to = "score") %>%
      mutate(timepoint = recode(timepoint, !!!recode_map),
             score = as.numeric(score)) %>%
      filter(!is.na(score))

    # A timepoint with no observed scores in an arm must still produce a row, or
    # the cbind against the other arm silently misaligns the timepoints.
    stats <- long %>%
      group_by(timepoint) %>%
      summarise(n = n(),
                mean_sd = format_mean_sd(score),
                severe = paste0(sum(score >= 7), " (",
                                trimws(format(round(100 * mean(score >= 7), 1), nsmall = 1)), "%)"),
                .groups = 'drop')

    tibble(timepoint = c("3 Months", "6 Months", "12 Months")) %>%
      left_join(stats, by = 'timepoint') %>%
      mutate(n = ifelse(is.na(n), 0, n),
             mean_sd = ifelse(is.na(mean_sd), '-', mean_sd),
             severe = ifelse(is.na(severe), '-', severe)) %>%
      mutate(timepoint = factor(timepoint, c("3 Months", "6 Months", "12 Months"))) %>%
      arrange(timepoint)
  }

  sev_a   <- inner_data_extractor('bpi_severity_score_', df_a)
  sev_b   <- inner_data_extractor('bpi_severity_score_', df_b)[, 2:4]
  sev_tot <- inner_data_extractor('bpi_severity_score_', df)[, 2:4]
  sev_final <- cbind(sev_a, sev_b, sev_tot)

  int_a   <- inner_data_extractor('bpi_interference_score_', df_a)
  int_b   <- inner_data_extractor('bpi_interference_score_', df_b)[, 2:4]
  int_tot <- inner_data_extractor('bpi_interference_score_', df)[, 2:4]
  int_final <- cbind(int_a, int_b, int_tot)

  final <- rbind(sev_final, int_final)

  # The severe columns sit at positions 4, 7 and 10 of the three cbound blocks.
  if (!include_severe) {
    final <- final[, -c(4, 7, 10)]
  }

  colnames(final) <- if (include_severe) {
    c('',
      paste0('n (', arms[1], ')'), paste0('Score, Mean (SD) (', arms[1], ')'), paste0('Severe (7-10), n (%) (', arms[1], ')'),
      paste0('n (', arms[2], ')'), paste0('Score, Mean (SD) (', arms[2], ')'), paste0('Severe (7-10), n (%) (', arms[2], ')'),
      'n ', 'Score, Mean (SD)', 'Severe (7-10), n (%)')
  } else {
    c('',
      paste0('n (', arms[1], ')'), paste0('Score, Mean (SD) (', arms[1], ')'),
      paste0('n (', arms[2], ')'), paste0('Score, Mean (SD) (', arms[2], ')'),
      'n ', 'Score, Mean (SD)')
  }

  index_vec_a <- c("BPI Severity" = nrow(sev_final),
                   "BPI Interference" = nrow(int_final))

  border_rows <- c(0, cumsum(index_vec_a))

  table_raw <- kable(final, format = "html", align = 'l') %>%
    pack_rows(index = index_vec_a, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(border_rows, extra_css = "border-bottom: 1px solid;")

  return(table_raw)
}


#' closed Opioid days
#'
#' @description
#' Returns the opioid utilisation shell for a trial's secondary outcomes, split by
#' partially unmasked treatment assignment. Total days of reported opioid use at
#' baseline, 3, 6 and 12 months, reported as n and mean (SD). This is the closed
#' version of opioid_days.
#'
#' @param analytic enrolled, treatment_arm, opioid_days baseline - 12mo constructs
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_opioid_days("Replace with Analytic Tibble")
#'
closed_opioid_days <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c('enrolled', 'treatment_arm', 'opioid_days_baseline',
                           'opioid_days_3mo', 'opioid_days_6mo', 'opioid_days_12mo'),
    example_types = c("Boolean", "TreatmentArm", "Number", "Number", "Number", "Number"))

  confirm_stability_of_related_visual('opioid_days', '1334e478227e46e0e50b15b6c551ef3b')

  df <- analytic %>%
    select(enrolled, treatment_arm, opioid_days_baseline, opioid_days_3mo,
           opioid_days_6mo, opioid_days_12mo) %>%
    filter(enrolled)

  # The two arm labels are detected from the treatment_arm column (sorted);
  # anything but exactly two non-missing levels stops loudly instead of
  # rendering a table of zeros.
  arms <- sort(unique(stats::na.omit(analytic$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }

  df_a <- df %>% filter(treatment_arm == arms[1])
  df_b <- df %>% filter(treatment_arm == arms[2])

  inner_data_extractor <- function(inner_df) {
    recode_map <- setNames(c("Baseline", "3 Months", "6 Months", "12 Months"),
                           paste0('opioid_days_', c("baseline", "3mo", "6mo", "12mo")))

    long <- inner_df %>%
      select(paste0('opioid_days_', c("baseline", "3mo", "6mo", "12mo"))) %>%
      pivot_longer(cols = everything(), names_to = "timepoint", values_to = "days") %>%
      mutate(timepoint = recode(timepoint, !!!recode_map),
             days = as.numeric(days)) %>%
      filter(!is.na(days))

    stats <- long %>%
      group_by(timepoint) %>%
      summarise(n = n(), mean_sd = format_mean_sd(days), .groups = 'drop')

    tibble(timepoint = c("Baseline", "3 Months", "6 Months", "12 Months")) %>%
      left_join(stats, by = 'timepoint') %>%
      mutate(n = ifelse(is.na(n), 0, n),
             mean_sd = ifelse(is.na(mean_sd), '-', mean_sd)) %>%
      mutate(timepoint = factor(timepoint, c("Baseline", "3 Months", "6 Months", "12 Months"))) %>%
      arrange(timepoint)
  }

  days_a   <- inner_data_extractor(df_a)
  days_b   <- inner_data_extractor(df_b)[, 2:3]
  days_tot <- inner_data_extractor(df)[, 2:3]

  final <- cbind(days_a, days_b, days_tot)

  colnames(final) <- c('',
                       paste0('n (', arms[1], ')'), paste0('Opioid Days, Mean (SD) (', arms[1], ')'),
                       paste0('n (', arms[2], ')'), paste0('Opioid Days, Mean (SD) (', arms[2], ')'),
                       'n ', 'Opioid Days, Mean (SD)')

  index_vec_a <- c("Days of Reported Opioid Use" = nrow(final))

  border_rows <- c(0, cumsum(index_vec_a))

  table_raw <- kable(final, format = "html", align = 'l') %>%
    pack_rows(index = index_vec_a, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(border_rows, extra_css = "border-bottom: 1px solid;")

  return(table_raw)
}




#' closed Reported side effects
#'
#' @description
#' Returns the analgesic side effect burden shell split by partially unmasked
#' treatment assignment: the number and percentage of enrolled participants in each
#' arm, and overall, reporting each category of side effect through three months.
#' Categories, the major-row composition, the day-90 window, and the None row all
#' match reported_side_effects, of which this is the closed version; the Total
#' column reproduces it exactly. Participants with a missing treatment_arm appear
#' in the Total column only.
#'
#' @param analytic enrolled, treatment_arm, clinical_events_data constructs
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_reported_side_effects("Replace with Analytic Tibble")
#' }
closed_reported_side_effects <- function(analytic, max_days = 90, include_deaths = FALSE, group_label = NULL){
  confirm_stability_of_related_visual('reported_side_effects', 'c36d740b752328c3317f098d9802bf17')

  # SAP Safety Outcomes: major is renal impairment and/or gastric ulcer. Add
  # 'Bleeding' here if the secondary outcomes table reading is adopted instead.
  # With include_deaths = TRUE the table is the combined "side effects and
  # adverse events" presentation (8/29 team decision): whole period when
  # max_days = NULL (undated events included), Surgical/Wound broken out, and
  # a Deaths row from the dead construct appended.
  major_categories <- c('Renal', 'Gastric')
  named_categories <- c('Bleeding', 'Renal', 'Thromboembolic', 'Gastric', 'Allergy', 'Minor Allergy')
  other_categories <- c('Surgical/Wound', 'NEEDS REVIEW', 'UNMAPPED')
  if (include_deaths) {
    named_categories <- c('Surgical/Wound', named_categories)
    other_categories <- setdiff(other_categories, 'Surgical/Wound')
  }

  row_order <- c('None', 'Major NSAID Related', named_categories, 'All Others')

  arm_counts <- function(df){
    enrolled_df <- df %>% filter(enrolled)
    denominator <- nrow(enrolled_df)
    counts <- event_category_counts(
      unpack_clinical_events(df),
      denominator,
      row_order,
      composites = list(`Major NSAID Related` = major_categories),
      other_label = 'All Others', other_categories = other_categories,
      max_days = max_days, none_label = 'None') %>%
      select(Category, pct)
    if (include_deaths) {
      deaths_n <- sum(enrolled_df$dead %in% TRUE)
      counts <- bind_rows(counts, tibble(Category = 'Deaths',
                       pct = paste0(deaths_n, " (",
                                    trimws(format(round(ifelse(denominator > 0, 100 * deaths_n / denominator, 0), 1),
                                                  nsmall = 1)), "%)")))
    }
    counts
  }

  # The two arm labels are detected from the treatment_arm column (sorted);
  # anything but exactly two non-missing levels stops loudly instead of
  # rendering a table of zeros.
  arms <- sort(unique(stats::na.omit(analytic$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }

  final <- arm_counts(analytic %>% filter(treatment_arm == arms[1])) %>%
    left_join(arm_counts(analytic %>% filter(treatment_arm == arms[2])), by = 'Category') %>%
    left_join(arm_counts(analytic), by = 'Category')

  colnames(final) <- c('', paste0('N (%) (', arms[1], ')'), paste0('N (%) (', arms[2], ')'), 'N (%)')

  if (is.null(group_label)) {
    group_label <- if (is.null(max_days)) "Reported Side Effects and Adverse Events, Whole Study"
                   else sprintf("Reported Side Effects, through %d Days", as.integer(max_days))
    if (!is.null(max_days) && max_days == 90) group_label <- "Reported Side Effects, through 3 Months"
  }

  table_raw <- kable(final, format = "html", align = 'l') %>%
    pack_rows(index = setNames(nrow(final), group_label),
              label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(c(0, nrow(final)), extra_css = "border-bottom: 1px solid;")

  return(table_raw)
}


#' closed Adverse events
#'
#' @description
#' Returns the adverse event shell split by partially unmasked treatment
#' assignment: the number and percentage of enrolled participants in each arm, and
#' overall, with an event in each category across the whole study period. Deaths
#' come from the dead construct, as in adverse_events, of which this is the closed
#' version; the Total column reproduces it exactly. Participants with a missing
#' treatment_arm appear in the Total column only.
#'
#' @param analytic enrolled, treatment_arm, dead, clinical_events_data constructs
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_adverse_events("Replace with Analytic Tibble")
#' }
closed_adverse_events <- function(analytic){
  confirm_stability_of_related_visual('adverse_events', '3ed1d4cddef1146b97865feb30dfb89d')

  named_categories <- c('Surgical/Wound', 'Thromboembolic', 'Renal', 'Gastric', 'Bleeding')
  other_categories <- c('Allergy', 'Minor Allergy', 'NEEDS REVIEW', 'UNMAPPED')

  row_order <- c(named_categories, 'Other Medical')

  arm_final <- function(df){
    enrolled_df <- df %>% filter(enrolled)
    denominator <- nrow(enrolled_df)

    counts <- event_category_counts(
      unpack_clinical_events(df), denominator, row_order,
      other_label = 'Other Medical', other_categories = other_categories) %>%
      select(Category, pct)

    deaths_n <- sum(enrolled_df$dead %in% TRUE)
    deaths <- tibble(Category = 'Deaths',
                     pct = paste0(deaths_n, " (",
                                  trimws(format(round(ifelse(denominator > 0, 100 * deaths_n / denominator, 0), 1),
                                                nsmall = 1)), "%)"))

    bind_rows(deaths, counts)
  }

  arms <- closed_arm_labels(analytic$treatment_arm)
  final <- arm_final(analytic %>% filter(treatment_arm == arms[1])) %>%
    left_join(arm_final(analytic %>% filter(treatment_arm == arms[2])), by = 'Category') %>%
    left_join(arm_final(analytic), by = 'Category')

  colnames(final) <- c('', paste0('N (%) (', arms[1], ')'), paste0('N (%) (', arms[2], ')'), 'N (%)')

  table_raw <- kable(final, format = "html", align = 'l') %>%
    pack_rows(index = c("Adverse Events, Whole Study" = nrow(final)),
              label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = 'left') %>%
    row_spec(c(0, nrow(final)), extra_css = "border-bottom: 1px solid;")

  return(table_raw)
}


#' Preflight check for the delayed-entry noninferiority model
#'
#' @description
#' Mirrors the filters closed_survival_analysis_bayes_poisson applies in
#' entry_construct mode so a stratum that cannot support a fit is reported as
#' such instead of halting a knit. The entry day itself is inclusive; a
#' qualifying event before the entry day ends primary follow-up and the
#' participant never enters the risk set.
#'
#' @param analytic analytic data set that must include enrolled, treatment_arm,
#' surgery_or_healed_type, surgery_or_healed_days, and the entry column
#' @param entry_col name of the participant-specific entry-day column
#' @param outcome_length upper follow-up horizon in days
#'
#' @return list(ok, n, reason): ok is TRUE when a two-arm fit is possible,
#' n is the risk-set size, reason explains a FALSE.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_ni_fit_preflight(analytic)
#' }
closed_ni_fit_preflight <- function(analytic, entry_col = "primary_entry_day", outcome_length = 365) {
  d <- analytic %>%
    filter(enrolled) %>%
    mutate(days  = suppressWarnings(as.numeric(surgery_or_healed_days)),
           event = as.integer(!surgery_or_healed_type %in% c("check", "favorable_event") &
                                !is.na(days) & days <= outcome_length),
           time  = ifelse(event == 1, days, pmin(days, outcome_length)),
           entry_day = suppressWarnings(as.numeric(.data[[entry_col]]))) %>%
    filter(!is.na(time), !is.na(entry_day)) %>%
    filter(!(event == 1 & time < entry_day)) %>%
    filter(time > entry_day - 1)

  if (nrow(d) == 0) {
    return(list(ok = FALSE, n = 0,
                reason = "no participants enter the participant-specific primary risk set"))
  }
  arm_count <- length(unique(stats::na.omit(d$treatment_arm)))
  if (arm_count < 2) {
    return(list(ok = FALSE, n = nrow(d), reason = "only one treatment arm is represented"))
  }
  list(ok = TRUE, n = nrow(d), reason = NA_character_)
}


#' Supportive Bayesian Cox proportional-hazards model
#'
#' @description
#' The SAP's supportive hazard ratio, computed with the study statistician's
#' own estimator (ported verbatim 8/29 from his seven-code validation harness,
#' settings confirmed by him the same day): a deterministic one-dimensional
#' grid posterior over the Breslow partial likelihood with participant-specific
#' left truncation and a Normal(0, treatment_prior_sd) prior on the treatment
#' log hazard ratio. Reports the hazard ratio only; the SAP applies no
#' noninferiority margin to it. Deterministic: identical inputs give identical
#' output, no sampling. Replaces the brms full-likelihood Cox, which both
#' analysis engines found non-convergent at this trial's event count (R-hat
#' near 3.7, bulk ESS near 4, every draw at maximum treedepth). Fail-closed:
#' the statistician's boundary checks (posterior log-density drop from the
#' grid maximum to the grid edges above boundary_drop_min, and total posterior
#' mass in the outermost 100 grid points on each side below boundary_mass_max)
#' stop the run instead of returning a table.
#'
#' @param analytic analytic data set that must include enrolled, treatment_arm,
#' the outcome constructs, and the entry column
#' @param type_construct outcome type column name
#' @param days_construct outcome day column name
#' @param outcome_length upper follow-up horizon in days
#' @param entry_construct participant-specific entry-day column
#' @param control_arm treatment_arm value coded 0
#' @param treatment_prior_sd prior standard deviation on the treatment log hazard ratio
#' @param grid_range,grid_step the log-hazard-ratio grid runs from -grid_range to
#' grid_range in steps of grid_step
#' @param boundary_drop_min,boundary_mass_max the statistician-confirmed
#' boundary-check thresholds
#' @param blinded when TRUE, refits on the study_id digit-sum dummy arm
#' @param return_fit when TRUE, returns the audit record alongside the table:
#' the exact person-level data, the full grid posterior, the boundary
#' diagnostics, and all settings including the package version and
#' input-data hash (the frozen-stack requirement of the unblinding memo).
#' Defaults to FALSE, returning only the HTML table.
#' @param outcome_label row label naming the outcome
#' @param arm_labels column labels, c("0" = control_arm's label, "1" = the other arm's label)
#' @param posterior_probability defaults to FALSE. TRUE adds the posterior probability that the hazard ratio is below 1
#'
#' @return An HTML table (hazard ratio and per-arm events / n), or the audit
#' record list when return_fit = TRUE (the table as \code{result_table}).
#' @export
#'
#' @examples
#' \dontrun{
#' closed_bayes_cox_supportive(analytic, 'surgery_or_healed_type', 'surgery_or_healed_days')
#' }
closed_bayes_cox_supportive <- function(analytic, type_construct, days_construct,
                                        outcome_length = 365, entry_construct = "primary_entry_day",
                                        control_arm = "Group A", treatment_prior_sd = 1,
                                        grid_range = 12, grid_step = 0.001,
                                        boundary_drop_min = 30, boundary_mass_max = 1e-8,
                                        blinded = FALSE, return_fit = FALSE,
                                        outcome_label = "Secondary Surgery to Promote Union",
                                        arm_labels = c(`0` = "Control", `1` = "Treatment"),
                                        posterior_probability = FALSE) {

  # Mirrors the blinding in closed_survival_analysis_bayes_poisson so the supportive
  # model runs on the same dummy arm as the tables above.
  if (blinded) {
    dummy_labels <- blinded_arm_labels(analytic$treatment_arm, control_arm)
    digit_sum <- sapply(strsplit(gsub("[^0-9]", "", as.character(analytic$study_id)), ""),
                        function(d) sum(as.integer(d)))
    analytic <- analytic %>% mutate(treatment_arm = ifelse(digit_sum %% 2 == 0, dummy_labels[1], dummy_labels[2]))
  }

  # Arm-label validation, replicated from closed_survival_analysis_bayes_poisson:
  # a mislabeled control_arm otherwise classifies every participant as treated.
  arm_levels <- unique(stats::na.omit(analytic$treatment_arm[analytic$enrolled %in% TRUE]))
  if (!control_arm %in% arm_levels) {
    stop(sprintf("control_arm \"%s\" does not appear in treatment_arm (levels found: %s)",
                 control_arm, paste(arm_levels, collapse = ", ")))
  }
  if (length(arm_levels) != 2) {
    stop(sprintf("expected exactly two treatment arms, found %d (%s)",
                 length(arm_levels), paste(arm_levels, collapse = ", ")))
  }

  dat <- analytic %>%
    filter(enrolled) %>%
    rename(type = !!sym(type_construct), days = !!sym(days_construct)) %>%
    mutate(days  = as.numeric(days),
           trt   = as.integer(treatment_arm != control_arm),
           event = as.integer(!type %in% c("check", "favorable_event") & !is.na(days) & days <= outcome_length),
           time  = ifelse(event == 1, days, pmin(days, outcome_length))) %>%
    mutate(entry_boundary = suppressWarnings(as.numeric(.data[[entry_construct]])) - 1) %>%
    # The entry day itself is inclusive; a qualifying event before it ends primary
    # follow-up, so that participant never enters the risk set.
    filter(!is.na(time), !is.na(trt), !is.na(entry_boundary)) %>%
    filter(!(event == 1 & time < entry_boundary + 1)) %>%
    filter(time > entry_boundary)

  if (nrow(dat) == 0 || length(unique(dat$trt)) != 2) {
    stop("Supportive Cox model has an empty or one-arm risk set.", call. = FALSE)
  }

  event_times <- sort(unique(dat$time[dat$event == 1]))
  if (length(event_times) == 0) stop("Supportive Cox model has no events.", call. = FALSE)

  # The statistician's estimator, verbatim: delayed-entry risk sets by event day,
  # Breslow handling for tied event days, one-dimensional grid posterior.
  risk0 <- risk1 <- deaths <- death_trt <- numeric(length(event_times))
  for (j in seq_along(event_times)) {
    at_risk <- dat$entry_boundary < event_times[j] & dat$time >= event_times[j]
    at_event <- dat$event == 1 & dat$time == event_times[j]
    risk0[j] <- sum(at_risk & dat$trt == 0)
    risk1[j] <- sum(at_risk & dat$trt == 1)
    deaths[j] <- sum(at_event)
    death_trt[j] <- sum(dat$trt[at_event])
  }
  if (any(risk0 + risk1 < deaths)) stop("Invalid delayed-entry Cox risk sets.", call. = FALSE)

  beta <- seq(-grid_range, grid_range, by = grid_step)
  log_likelihood <- beta * sum(death_trt)
  for (j in seq_along(event_times)) {
    log_likelihood <- log_likelihood -
      deaths[j] * log(risk0[j] + risk1[j] * exp(beta))
  }
  log_posterior <- log_likelihood +
    stats::dnorm(beta, mean = 0, sd = treatment_prior_sd, log = TRUE)
  weights <- exp(log_posterior - max(log_posterior))
  weights <- weights / sum(weights)
  cdf <- cumsum(weights)
  qbeta_grid <- function(p) {
    stats::approx(c(0, cdf), c(beta[1], beta), xout = p, ties = "ordered")$y
  }
  hr <- exp(c(median = qbeta_grid(0.50), lower = qbeta_grid(0.025), upper = qbeta_grid(0.975)))

  # Fail-closed boundary gate, thresholds confirmed by the statistician 8/29.
  boundary_drop <- max(log_posterior) -
    max(log_posterior[c(1, length(log_posterior))])
  boundary_mass <- sum(weights[c(seq_len(100), (length(weights) - 99):length(weights))])
  if (!(is.finite(boundary_drop) && boundary_drop > boundary_drop_min && boundary_mass < boundary_mass_max)) {
    stop("Cox grid gate failed - the fit must not produce a reported result: boundary log-density drop=",
         signif(boundary_drop, 6), "; boundary mass=", signif(boundary_mass, 6), call. = FALSE)
  }

  ev_counts <- dat %>% group_by(trt) %>% summarise(ev = sum(event), n = dplyr::n())
  out_tbl <- tibble(
    " " = outcome_label,
    !!paste(arm_labels[["1"]], "(events / n)") := sprintf("%d / %d", ev_counts$ev[ev_counts$trt == 1], ev_counts$n[ev_counts$trt == 1]),
    !!paste(arm_labels[["0"]], "(events / n)") := sprintf("%d / %d", ev_counts$ev[ev_counts$trt == 0], ev_counts$n[ev_counts$trt == 0]),
    "Hazard Ratio (95% CrI)" = sprintf("%.2f (%.2f, %.2f)",
                                       hr["median"], hr["lower"], hr["upper"]))

  if (posterior_probability) {
    # The grid point at a log hazard ratio of 0 is split evenly between the two sides
    at_null <- abs(beta) < grid_step / 2
    pr_below_1 <- sum(weights[beta < 0 & !at_null]) + sum(weights[at_null]) / 2
    out_tbl[["Pr(HR < 1)"]] <- if (pr_below_1 > 0.999) ">0.999" else if (pr_below_1 < 0.001) "<0.001" else sprintf("%.3f", pr_below_1)
  }

  result_table <- kable(out_tbl, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left")

  if (!return_fit) return(result_table)

  # Audit record for the frozen-stack requirement of the unblinding memo:
  # deterministic estimator, so the grid posterior itself plus the input-data
  # hash and code version fully reproduce the result.
  list(
    result_table = result_table,
    person_data = dat,
    posterior = list(hazard_ratio = hr, grid = beta, weights = weights),
    diagnostics = list(boundary_drop = boundary_drop, boundary_mass = boundary_mass,
                       gate = "passed"),
    settings = list(type_construct = type_construct, days_construct = days_construct,
                    outcome_length = outcome_length, entry_construct = entry_construct,
                    control_arm = control_arm, treatment_prior_sd = treatment_prior_sd,
                    grid_range = grid_range, grid_step = grid_step,
                    boundary_drop_min = boundary_drop_min, boundary_mass_max = boundary_mass_max,
                    blinded = blinded,
                    versions = list(
                      VisualizationLibrary = tryCatch(as.character(utils::packageVersion("VisualizationLibrary")), error = function(e) NA_character_)),
                    person_data_hash = tryCatch(rlang::hash(dat), error = function(e) NA_character_)))
}


#' Analysis-specific covariate balance (absolute standardized mean differences)
#'
#' @description
#' The balance table behind the draft SAP covariate-adjustment section
#' (statistician's 8/30 request): absolute standardized mean differences with
#' the Austin (2009) pooled-standard-deviation definitions, one column per
#' analytic population, no significance tests. Continuous covariates use
#' (m1 - m0) / sqrt((s1^2 + s0^2) / 2) over non-missing values; every level of
#' a categorical or check-all covariate becomes a binary indicator with
#' (p1 - p0) / sqrt((p1(1-p1) + p0(1-p0)) / 2); each covariate also gets a
#' missingness-indicator row. Values at or above flag_threshold are marked
#' with an asterisk. Population columns show per-arm Ns. Equivalent to cobalt
#' with binary = "std", continuous = "std", s.d.denom = "pooled".
#'
#' @param population_list named list of data frames; each must carry smd_arm
#' (0 = control-coded, 1 = treatment-coded) plus the covariate columns
#' @param covariates list of list(construct, label, type) entries with type one
#' of "continuous", "categorical", or "multi" (a "; "-separated check-all field)
#' @param flag_threshold absolute SMD at or above which a value is flagged
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_covariate_balance_smd(population_list, covariates)
#' }
closed_covariate_balance_smd <- function(population_list, covariates, flag_threshold = 0.10) {
  smd_continuous <- function(x, arm) {
    keep <- !is.na(x)
    x <- x[keep]; arm <- arm[keep]
    if (sum(arm == 1) < 2 || sum(arm == 0) < 2) return(NA_real_)
    m1 <- mean(x[arm == 1]); m0 <- mean(x[arm == 0])
    s1 <- stats::sd(x[arm == 1]); s0 <- stats::sd(x[arm == 0])
    pooled <- sqrt((s1^2 + s0^2) / 2)
    if (!is.finite(pooled) || pooled == 0) return(NA_real_)
    abs(m1 - m0) / pooled
  }
  smd_binary <- function(ind, arm) {
    keep <- !is.na(ind)
    ind <- ind[keep]; arm <- arm[keep]
    if (sum(arm == 1) == 0 || sum(arm == 0) == 0) return(NA_real_)
    p1 <- mean(ind[arm == 1]); p0 <- mean(ind[arm == 0])
    pooled <- sqrt((p1 * (1 - p1) + p0 * (1 - p0)) / 2)
    if (!is.finite(pooled) || pooled == 0) return(if (p1 == p0) 0 else NA_real_)
    abs(p1 - p0) / pooled
  }
  fmt <- function(v) ifelse(is.na(v), "",
                            paste0(trimws(format(round(v, 3), nsmall = 3)),
                                   ifelse(v >= flag_threshold, "*", "")))

  # Level universes come from all populations together so every column shares rows.
  level_values <- function(cov) {
    vals <- unlist(lapply(population_list, function(d) as.character(d[[cov$construct]])))
    vals <- vals[!is.na(vals)]
    if (cov$type == "multi") {
      vals <- unlist(strsplit(vals, ";"))
      vals <- trimws(vals)
      vals <- vals[nzchar(vals)]
    }
    sort(unique(vals))
  }

  rows <- list(); group_index <- c()
  n_header <- vapply(population_list, function(d)
    sprintf("(n = %d / %d)", sum(d$smd_arm == 0), sum(d$smd_arm == 1)), character(1))

  for (cov in covariates) {
    cov_rows <- list()
    if (cov$type == "continuous") {
      cov_rows[["Mean difference"]] <- vapply(population_list, function(d)
        smd_continuous(suppressWarnings(as.numeric(d[[cov$construct]])), d$smd_arm), numeric(1))
    } else {
      for (lvl in level_values(cov)) {
        cov_rows[[lvl]] <- vapply(population_list, function(d) {
          raw <- as.character(d[[cov$construct]])
          ind <- if (cov$type == "multi") {
            ifelse(is.na(raw), NA,
                   vapply(strsplit(raw, ";"), function(p) lvl %in% trimws(p), logical(1)))
          } else {
            ifelse(is.na(raw), NA, raw == lvl)
          }
          smd_binary(ind, d$smd_arm)
        }, numeric(1))
      }
    }
    cov_rows[["Missing"]] <- vapply(population_list, function(d)
      smd_binary(is.na(d[[cov$construct]]) * 1L, d$smd_arm), numeric(1))
    for (nm in names(cov_rows)) {
      rows[[length(rows) + 1]] <- c(nm, fmt(cov_rows[[nm]]))
    }
    group_index <- c(group_index, stats::setNames(length(cov_rows), cov$label))
  }

  final <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  colnames(final) <- c(" ", paste0(names(population_list), "<br>", n_header))

  kable(final, format = "html", align = "l", escape = FALSE, row.names = FALSE) %>%
    pack_rows(index = group_index, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    row_spec(0, extra_css = "border-bottom: 1px solid;")
}


#' NSAID analysis-specific covariate balance table
#'
#' @description
#' Builds the five NSAID analytic populations of the draft covariate-adjustment
#' section and hands them to closed_covariate_balance_smd with the
#' pre-randomization covariates of the report's baseline tables: ITT (enrolled),
#' adherer per-protocol (adherent), as-treated (adherers to either regimen,
#' grouped by treatment received), and the two BPI day-90 responder
#' populations. ITT, per-protocol, and BPI populations group by randomized
#' assignment; as-treated groups by treatment received. Check-all covariates
#' collapse free-text Other entries before level indicators are built.
#'
#' @param analytic analytic data set with the baseline-table constructs plus
#' enrolled, treatment_arm, adherent, crossover, and the day-90 BPI scores
#' @param control_arm treatment_arm value coded 0
#' @param blinded when TRUE, uses the study_id digit-sum dummy arm
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_nsaid_covariate_balance(analytic)
#' }
closed_nsaid_covariate_balance <- function(analytic, control_arm = "Group A", blinded = FALSE) {
  if (blinded) {
    dummy_labels <- blinded_arm_labels(analytic$treatment_arm, control_arm)
    digit_sum <- sapply(strsplit(gsub("[^0-9]", "", as.character(analytic$study_id)), ""),
                        function(d) sum(as.integer(d)))
    analytic <- analytic %>% mutate(treatment_arm = ifelse(digit_sum %% 2 == 0, dummy_labels[1], dummy_labels[2]))
  }

  # Arm-label validation, replicated from closed_survival_analysis_bayes_poisson:
  # a mislabeled control_arm otherwise classifies every participant as treated.
  arm_levels <- unique(stats::na.omit(analytic$treatment_arm[analytic$enrolled %in% TRUE]))
  if (!control_arm %in% arm_levels) {
    stop(sprintf("control_arm \"%s\" does not appear in treatment_arm (levels found: %s)",
                 control_arm, paste(arm_levels, collapse = ", ")))
  }
  if (length(arm_levels) != 2) {
    stop(sprintf("expected exactly two treatment arms, found %d (%s)",
                 length(arm_levels), paste(arm_levels, collapse = ", ")))
  }

  base <- analytic %>%
    filter(enrolled) %>%
    mutate(smd_arm = as.integer(treatment_arm != control_arm),
           chronic_pain_balance = sap_chronic_pain(.),
           across(any_of(c("comorbidities_psychiatric", "comorbidities_diabetes",
                           "comorbidities_musculoskeletal", "fracture_location")),
                  collapse_other_multi),
           across(any_of("injury_mechanism"), collapse_other))

  as_treated <- base %>%
    filter(adherent %in% TRUE | crossover %in% TRUE) %>%
    mutate(smd_arm = ifelse(crossover %in% TRUE, 1L - smd_arm, smd_arm))

  population_list <- list(
    "ITT" = base,
    "Per-Protocol" = base %>% filter(adherent %in% TRUE),
    "As-Treated" = as_treated,
    "BPI Intensity" = base %>% filter(is.finite(suppressWarnings(as.numeric(bpi_severity_score_3mo)))),
    "BPI Interference" = base %>% filter(is.finite(suppressWarnings(as.numeric(bpi_interference_score_3mo))))
  )

  covariates <- list(
    list(construct = "age", label = "Age", type = "continuous"),
    list(construct = "sex", label = "Sex", type = "categorical"),
    list(construct = "ethnicity_race", label = "Race and Ethnicity", type = "categorical"),
    list(construct = "education_level", label = "Education", type = "categorical"),
    list(construct = "military_status", label = "Military Status", type = "categorical"),
    list(construct = "insurance", label = "Insurance", type = "categorical"),
    list(construct = "bmi", label = "Body Mass Index", type = "continuous"),
    list(construct = "charlson_index", label = "Charlson Comorbidity Index", type = "continuous"),
    list(construct = "chronic_pain_balance", label = "Chronic Pain (SAP definition)", type = "categorical"),
    list(construct = "comorbidities_chronic_opioid_use", label = "Chronic Opioid Use", type = "categorical"),
    list(construct = "substance_abuse_alcohol", label = "Alcohol Use Disorder", type = "categorical"),
    list(construct = "substance_abuse_drug", label = "Drug Use Disorder", type = "categorical"),
    list(construct = "preinjury_previnj", label = "Previous Injury to Affected Leg", type = "categorical"),
    list(construct = "comorbidities_psychiatric", label = "Psychiatric Disorders", type = "multi"),
    list(construct = "comorbidities_diabetes", label = "Diabetes", type = "multi"),
    list(construct = "comorbidities_musculoskeletal", label = "Musculoskeletal Conditions", type = "multi"),
    list(construct = "tobacco_use", label = "Tobacco Use", type = "categorical"),
    list(construct = "preinjury_health", label = "Pre-Injury Health Status (VR-1)", type = "categorical"),
    list(construct = "injury_mechanism", label = "Injury Mechanism", type = "categorical"),
    list(construct = "injury_side", label = "Side of Injury", type = "categorical"),
    list(construct = "fracture_location", label = "Fracture Type (AO/OTA)", type = "multi"),
    list(construct = "injury_gustilo", label = "Gustilo Classification", type = "categorical"),
    list(construct = "injury_classification_tscherne", label = "Tscherne Classification", type = "categorical"),
    list(construct = "injury_iss", label = "Injury Severity Score", type = "continuous"),
    list(construct = "injury_plat_artic", label = "Plateau Articular Involvement", type = "categorical"),
    list(construct = "injury_pil_artic", label = "Pilon Articular Involvement", type = "categorical")
  )

  closed_covariate_balance_smd(population_list, covariates)
}


#' Day-90 BPI treatment-effect model (Bayesian Gaussian regression)
#'
#' @description
#' The signed SAP section 11.4 secondary outcome: a day-90 BPI score (pain
#' intensity or pain interference) analyzed as a continuous 0-10 scale. The
#' model specification is the study statistician's (8/30 four-analyses script;
#' the SAP defines the outcome, not the model): Bayesian Gaussian regression
#' with randomized treatment as the sole predictor, a Normal(0,
#' treatment_prior_sd) prior on the treatment effect, a Normal(5, 2.5) prior
#' on the intercept, and a half-Student-t(3, 0, 2.5) prior on sigma. This is
#' an independent implementation of that specification for engine
#' cross-validation; arm means and their difference are derived directly from
#' the intercept and treatment-effect draws, which for this model equals the
#' statistician's posterior_epred construction exactly. No decision rule: the
#' SAP plans no categorized analysis and no hypothesis test. Fail-closed
#' diagnostic gate as in the primary workhorse; sampler warnings are never
#' suppressed.
#'
#' @param analytic analytic data set that must include enrolled, treatment_arm,
#' and the score construct
#' @param score_construct day-90 BPI score column name
#' (e.g. bpi_severity_score_3mo or bpi_interference_score_3mo)
#' @param outcome_label outcome label inside the table
#' @param control_arm treatment_arm value coded 0
#' @param treatment_prior_sd prior standard deviation on the treatment effect
#' @param intercept_prior_mean,intercept_prior_sd intercept prior
#' @param sigma_prior_df,sigma_prior_scale half-Student-t sigma prior
#' @param baseline_construct optional baseline score column for the ANCOVA
#' variant: the baseline is validated to 0-10, mean-imputed when missing (so
#' the analysis population is identical to the unadjusted model), centered,
#' and added as a covariate; NULL fits the statistician's unadjusted model
#' @param baseline_prior_sd prior standard deviation on the baseline slope
#' @param chains,iter,warmup,cores,seed,adapt_delta sampler settings
#' @param backend brms backend
#' @param blinded when TRUE, refits on the study_id digit-sum dummy arm
#' @param return_fit when TRUE, returns the fit, draws, diagnostics, and
#' settings instead of the table
#'
#' @return An HTML table, or the analysis list when return_fit = TRUE.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_bpi_day90_gaussian(analytic, "bpi_severity_score_3mo", "BPI Pain Intensity, Day 90")
#' }
closed_bpi_day90_gaussian <- function(analytic, score_construct, outcome_label,
                                      control_arm = "Group A",
                                      treatment_prior_sd = 1,
                                      intercept_prior_mean = 5, intercept_prior_sd = 2.5,
                                      sigma_prior_df = 3, sigma_prior_scale = 2.5,
                                      baseline_construct = NULL, baseline_prior_sd = 1,
                                      chains = 4, iter = 4000, warmup = 2000, cores = 4,
                                      seed = 20260713, adapt_delta = 0.95,
                                      backend = "rstan",
                                      blinded = FALSE, return_fit = FALSE) {

  # Mirrors the blinding in closed_survival_analysis_bayes_poisson.
  if (blinded) {
    dummy_labels <- blinded_arm_labels(analytic$treatment_arm, control_arm)
    digit_sum <- sapply(strsplit(gsub("[^0-9]", "", as.character(analytic$study_id)), ""),
                        function(d) sum(as.integer(d)))
    analytic <- analytic %>% mutate(treatment_arm = ifelse(digit_sum %% 2 == 0, dummy_labels[1], dummy_labels[2]))
  }

  # Arm-label validation, replicated from closed_survival_analysis_bayes_poisson:
  # a mislabeled control_arm otherwise classifies every participant as treated.
  arm_levels <- unique(stats::na.omit(analytic$treatment_arm[analytic$enrolled %in% TRUE]))
  if (!control_arm %in% arm_levels) {
    stop(sprintf("control_arm \"%s\" does not appear in treatment_arm (levels found: %s)",
                 control_arm, paste(arm_levels, collapse = ", ")))
  }
  if (length(arm_levels) != 2) {
    stop(sprintf("expected exactly two treatment arms, found %d (%s)",
                 length(arm_levels), paste(arm_levels, collapse = ", ")))
  }

  dat <- analytic %>%
    filter(enrolled) %>%
    mutate(score = suppressWarnings(as.numeric(.data[[score_construct]])),
           trt   = as.integer(treatment_arm != control_arm)) %>%
    filter(is.finite(score), !is.na(trt))
  n_baseline_imputed <- NA_integer_
  if (!is.null(baseline_construct)) {
    # ANCOVA: mean-impute a missing baseline (unbiased under randomization) so
    # the analysis population matches the unadjusted model, then center so the
    # intercept keeps its control-arm-mean interpretation.
    baseline_raw <- suppressWarnings(as.numeric(dat[[baseline_construct]]))
    baseline_raw[!is.finite(baseline_raw) | baseline_raw < 0 | baseline_raw > 10] <- NA_real_
    n_baseline_imputed <- sum(is.na(baseline_raw))
    baseline_raw[is.na(baseline_raw)] <- mean(baseline_raw, na.rm = TRUE)
    dat <- dat %>% mutate(baseline_centered = baseline_raw - mean(baseline_raw)) %>%
      select(study_id, trt, score, baseline_centered)
  } else {
    dat <- dat %>% select(study_id, trt, score)
  }

  if (nrow(dat) == 0 || length(unique(dat$trt)) != 2) {
    stop("Day-90 BPI model has no valid observations or only one arm.", call. = FALSE)
  }
  if (any(dat$score < 0 | dat$score > 10)) {
    stop("Day-90 BPI contains a score outside 0-10.", call. = FALSE)
  }

  model_priors <- c(
    brms::prior_string(sprintf("normal(0, %s)", treatment_prior_sd), class = "b", coef = "trt"),
    brms::prior_string(sprintf("normal(%s, %s)", intercept_prior_mean, intercept_prior_sd),
                       class = "Intercept"),
    brms::prior_string(sprintf("student_t(%s, 0, %s)", sigma_prior_df, sigma_prior_scale),
                       class = "sigma"))
  model_formula <- score ~ 1 + trt
  if (!is.null(baseline_construct)) {
    model_formula <- score ~ 1 + trt + baseline_centered
    model_priors <- c(model_priors,
      brms::prior_string(sprintf("normal(0, %s)", baseline_prior_sd),
                         class = "b", coef = "baseline_centered"))
  }

  # Compilation chatter is captured, but sampler WARNINGS are not suppressed.
  invisible(utils::capture.output(suppressMessages(
    bpi_fit <- brms::brm(model_formula, data = dat, family = stats::gaussian(),
                         prior = model_priors,
                         chains = chains, iter = iter, warmup = warmup, cores = cores,
                         seed = seed, backend = backend,
                         control = list(adapt_delta = adapt_delta),
                         silent = 2, refresh = 0)
  ), type = "output"))

  dd <- posterior::as_draws_df(bpi_fit)
  draws <- as.data.frame(dd)
  required_pars <- c("b_Intercept", "b_trt", "sigma",
                     if (!is.null(baseline_construct)) "b_baseline_centered")
  if (!all(required_pars %in% names(draws))) {
    stop("Day-90 BPI model posterior extraction failed.", call. = FALSE)
  }
  control_mean   <- draws$b_Intercept
  treatment_mean <- draws$b_Intercept + draws$b_trt
  mean_difference <- draws$b_trt

  # Fail-closed gate, same philosophy and thresholds as the primary workhorse.
  gate_failures <- character(0)
  add_gate <- function(ok, msg) if (!isTRUE(ok)) gate_failures <<- c(gate_failures, msg)
  np <- tryCatch(brms::nuts_params(bpi_fit), error = function(e) NULL)
  if (is.null(np)) {
    add_gate(FALSE, "sampler diagnostics could not be extracted")
  } else {
    divergences <- sum(np$Value[np$Parameter == "divergent__"])
    treedepth_hits <- sum(np$Value[np$Parameter == "treedepth__"] >= 10)
    add_gate(divergences == 0, sprintf("divergent transitions: %s", divergences))
    add_gate(treedepth_hits == 0, sprintf("maximum-treedepth hits: %s", treedepth_hits))
    energy <- np[np$Parameter == "energy__", ]
    ebfmi <- vapply(split(energy$Value, energy$Chain),
                    function(e) { d <- diff(e); mean(d^2) / stats::var(e) }, numeric(1))
    add_gate(all(is.finite(ebfmi)) && all(ebfmi >= 0.2),
             paste0("E-BFMI by chain: ", paste(round(ebfmi, 3), collapse = ", ")))
  }
  par_summary <- tryCatch(posterior::summarise_draws(
    posterior::subset_draws(posterior::as_draws_array(bpi_fit),
                            variable = required_pars),
    "rhat", "ess_bulk", "ess_tail"), error = function(e) NULL)
  derived_summary <- tryCatch(posterior::summarise_draws(posterior::as_draws_df(data.frame(
    .chain = dd$.chain, .iteration = dd$.iteration, .draw = dd$.draw,
    control_mean = control_mean, treatment_mean = treatment_mean,
    mean_difference = mean_difference)), "rhat", "ess_bulk", "ess_tail"),
    error = function(e) NULL)
  if (is.null(par_summary) || is.null(derived_summary)) {
    add_gate(FALSE, "R-hat or effective-sample-size diagnostics could not be computed")
  } else {
    all_summ <- rbind(par_summary, derived_summary)
    add_gate(all(is.finite(all_summ$rhat)) && max(all_summ$rhat) <= 1.01,
             sprintf("maximum R-hat %.4f", max(all_summ$rhat)))
    add_gate(all(is.finite(all_summ$ess_bulk)) && min(all_summ$ess_bulk) >= 400,
             sprintf("minimum bulk effective sample size %.0f", min(all_summ$ess_bulk)))
    add_gate(all(is.finite(all_summ$ess_tail)) && min(all_summ$ess_tail) >= 400,
             sprintf("minimum tail effective sample size %.0f", min(all_summ$ess_tail)))
  }
  if (length(gate_failures) > 0) {
    stop("Diagnostic gate failed - the fit must not produce a reported result:\n- ",
         paste(gate_failures, collapse = "\n- "), call. = FALSE)
  }

  make_cell <- function(v) sprintf("%.2f (%.2f, %.2f)", median(v),
                                   unname(quantile(v, 0.025)), unname(quantile(v, 0.975)))
  n_one <- sum(dat$trt == 1); n_zero <- sum(dat$trt == 0)
  out_tbl <- tibble(
    " " = outcome_label,
    "Treatment (n)" = n_one,
    "Control (n)"   = n_zero,
    "Treatment Mean (95% CrI)" = make_cell(treatment_mean),
    "Control Mean (95% CrI)"   = make_cell(control_mean),
    "Difference (95% CrI)"     = make_cell(mean_difference))

  result_table <- kable(out_tbl, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left")

  if (!return_fit) return(result_table)

  list(
    result_table = result_table,
    fit = bpi_fit,
    person_data = dat,
    posterior = list(control_mean = control_mean, treatment_mean = treatment_mean,
                     mean_difference = mean_difference),
    diagnostics = list(model_summary = par_summary, derived_summary = derived_summary,
                       gate = "passed"),
    settings = list(score_construct = score_construct, control_arm = control_arm,
                    baseline_construct = baseline_construct,
                    baseline_prior_sd = baseline_prior_sd,
                    n_baseline_imputed = n_baseline_imputed,
                    treatment_prior_sd = treatment_prior_sd,
                    intercept_prior_mean = intercept_prior_mean,
                    intercept_prior_sd = intercept_prior_sd,
                    sigma_prior_df = sigma_prior_df, sigma_prior_scale = sigma_prior_scale,
                    chains = chains, iter = iter, warmup = warmup, cores = cores,
                    seed = seed, backend = backend, adapt_delta = adapt_delta,
                    blinded = blinded,
                    versions = list(
                      brms = tryCatch(as.character(utils::packageVersion("brms")), error = function(e) NA_character_)),
                    person_data_hash = tryCatch(rlang::hash(dat), error = function(e) NA_character_)))
}


#' Death as a competing event: Aalen-Johansen cumulative incidence
#'
#' @description
#' The SAP's supportive cumulative-incidence analysis: death before qualifying
#' surgery treated as a competing event, nonparametric Aalen-Johansen
#' estimates at the outcome horizon with participant-specific delayed entry.
#' The death day is the participant's observed last day, which the derivation
#' already caps at the death boundary; a death after an in-window qualifying
#' surgery is not a competing event because the surgery state is reached
#' first. Written for the NSAID report and not statistician-provided; requires
#' statistician review before any unblinded use.
#'
#' @param analytic analytic data set that must include enrolled, treatment_arm,
#' dead, the outcome constructs, and the entry column
#' @param entry_construct participant-specific entry-day column
#' @param outcome_length upper follow-up horizon in days
#' @param blinded when TRUE, uses the study_id digit-sum dummy arm
#'
#' @return An HTML table, or invisible NULL when no two-arm risk set exists
#' (the calling report prints its own placeholder).
#' @export
#'
#' @examples
#' \dontrun{
#' closed_competing_risk_cif(analytic)
#' }
closed_competing_risk_cif <- function(analytic, entry_construct = "primary_entry_day",
                                      outcome_length = 365, blinded = FALSE) {
  cr <- analytic %>%
    filter(enrolled) %>%
    mutate(days  = suppressWarnings(as.numeric(surgery_or_healed_days)),
           event = as.integer(!surgery_or_healed_type %in% c("check", "favorable_event") & !is.na(days) & days <= outcome_length),
           time  = ifelse(event == 1, days, pmin(days, outcome_length)),
           state = case_when(event == 1 ~ "surgery",
                             dead %in% TRUE & time < outcome_length ~ "death",
                             TRUE ~ "censor"),
           entry_boundary = suppressWarnings(as.numeric(.data[[entry_construct]])) - 1) %>%
    filter(!is.na(time), !is.na(entry_boundary)) %>%
    filter(!(event == 1 & time < entry_boundary + 1)) %>%
    filter(time > entry_boundary) %>%
    mutate(state = factor(state, c("censor", "surgery", "death")))

  if (blinded) {
    digit_sum <- sapply(strsplit(gsub("[^0-9]", "", as.character(cr$study_id)), ""),
                        function(d) sum(as.integer(d)))
    cr <- cr %>% mutate(dummy_arm = ifelse(digit_sum %% 2 == 0, "Group A", "Group B"))
  } else {
    cr <- cr %>% mutate(dummy_arm = treatment_arm)
  }

  if (nrow(cr) == 0 || length(unique(cr$dummy_arm)) < 2) {
    return(invisible(NULL))
  }

  cif_fit <- survival::survfit(survival::Surv(entry_boundary, time, state) ~ dummy_arm,
                               data = cr, id = study_id)
  cif_sum <- summary(cif_fit, times = outcome_length, extend = TRUE)
  i_surg  <- which(cif_sum$states == "surgery")
  i_death <- which(cif_sum$states == "death")

  cif_tbl <- tibble(
    " " = gsub("dummy_arm=", "", cif_sum$strata),
    "N (in primary risk set)" = as.integer(cif_sum$n),
    "Cumulative Incidence, Qualifying Surgery (95% CI)" = sprintf("%.1f%% (%.1f%%, %.1f%%)",
        100 * cif_sum$pstate[, i_surg], 100 * cif_sum$lower[, i_surg], 100 * cif_sum$upper[, i_surg]),
    "Cumulative Incidence, Death (95% CI)" = sprintf("%.1f%% (%.1f%%, %.1f%%)",
        100 * cif_sum$pstate[, i_death], 100 * cif_sum$lower[, i_death], 100 * cif_sum$upper[, i_death]))

  kable(cif_tbl, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left")
}


#' Endpoint candidate disposition confirmation
#'
#' @description
#' The revised SAP requires every endpoint candidate to have a final
#' disposition before the OTA or final analysis. This builds that
#' confirmation: enrolled participants with a CRF09-flagged candidate surgery
#' and no adjudicated CRF13 disposition, which must be zero. CRF08b-reported
#' candidates funnel into the CRF09 pathway per the study team's data-query
#' verification.
#'
#' @param analytic analytic data set that must include enrolled, time_zero, events_data
#'
#' @return An HTML paragraph stating the confirmation, as a character string
#' for the calling report to cat().
#' @export
#'
#' @examples
#' \dontrun{
#' closed_endpoint_disposition_confirmation(analytic)
#' }
closed_endpoint_disposition_confirmation <- function(analytic) {
  ev_long <- analytic %>%
    filter(enrolled) %>%
    select(study_id, time_zero, events_data) %>%
    filter(!is.na(events_data)) %>%
    separate_rows(events_data, sep = ";") %>%
    separate(events_data, into = c("period", "name", "form", "type", "date"), sep = ",", fill = "right")

  unresolved_ids <- setdiff(ev_long %>% filter(form == "CRF09") %>% pull(study_id),
                            ev_long %>% filter(form == "CRF13adj") %>% pull(study_id))

  if (length(unresolved_ids) == 0) {
    '<p><b>Endpoint candidate disposition confirmation (revised SAP section 11.1).</b> Zero enrolled participants have a CRF09-flagged candidate surgery without an adjudicated CRF13 disposition. All endpoint candidates have a final disposition at this data cut.</p>'
  } else {
    sprintf('<p><b>Endpoint candidate disposition confirmation (revised SAP section 11.1).</b> %d enrolled participants have a CRF09-flagged candidate surgery without an adjudicated CRF13 disposition. The revised SAP requires every endpoint candidate to have a final disposition before the OTA or final analysis: these must be adjudicated before this data cut can be analyzed.</p>',
            length(unresolved_ids))
  }
}


# Field extractor for the packed preinjury_legpain construct
# ("pain,side,severity,limit,treatment" from CRF02 q.70-74).
legpain_field <- function(x, i) {
  vapply(strsplit(as.character(x), ",", fixed = TRUE),
         function(p) if (length(p) >= i) trimws(p[i]) else NA_character_, character(1))
}

# SAP section 12 chronic pain: pre-injury leg-pain severity <= 4 on the CRF's
# inverted 1-to-10 scale (1 = worst pain, 10 = none), or treatment or
# medications for that pain during the previous year. Uses the chronic_pain
# construct when the dataset carries it; otherwise computes from
# preinjury_legpain. Three-valued: NA when the participant has no severity and
# no treatment field at all - patient-reported missing stays missing, per the
# study PI's 8/29 ruling.
sap_chronic_pain <- function(analytic) {
  if ("chronic_pain" %in% names(analytic)) {
    return(as.logical(analytic$chronic_pain))
  }
  sev <- suppressWarnings(as.numeric(legpain_field(analytic$preinjury_legpain, 3)))
  trt <- legpain_field(analytic$preinjury_legpain, 5)
  trt[!is.na(trt) & trt == ""] <- NA_character_
  known <- !is.na(sev) | !is.na(trt)
  ifelse(!known, NA, (!is.na(sev) & sev <= 4) | (!is.na(trt) & trt == "Treatment"))
}


#' Pre-injury clinical characteristics table (NSAID, table 2.2 layout)
#'
#' @description
#' The NSAID report's pre-injury clinical characteristics table: Charlson
#' banded 0 / 1-2 / 3-4 / 5 or more; the yes/no pre-injury conditions
#' collapsed to one row per condition (Chronic Pain by the SAP section 12
#' definition via the chronic_pain construct or preinjury_legpain, Chronic
#' Opioid Use, Alcohol and Drug Use Disorders, Previous Injury to the
#' Affected Leg); the check-all-that-apply comorbidity lists split one row per
#' selection; tobacco use; VR-1; and BMI as Mean [SD]. Condition columns are
#' read as logical or "Yes"/"No". Footnotes and caption are the caller's.
#'
#' @param analytic analytic data set that must include treatment_arm, enrolled,
#' charlson_index, comorbidities_chronic_opioid_use, substance_abuse_alcohol,
#' substance_abuse_drug, preinjury_previnj, comorbidities_psychiatric,
#' comorbidities_diabetes, comorbidities_musculoskeletal, tobacco_use,
#' preinjury_health, bmi, and chronic_pain or preinjury_legpain
#'
#' @return An HTML table.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_preinjury_clinical_characteristics(analytic)
#' }
closed_preinjury_clinical_characteristics <- function(analytic) {
  cond_labels <- c(chronic_pain_sap = "Chronic Pain",
                   comorbidities_chronic_opioid_use = "Chronic Opioid Use",
                   substance_abuse_alcohol = "Alcohol Use Disorder",
                   substance_abuse_drug = "Drug Use Disorder",
                   preinjury_previnj = "Previous Injury to Affected Leg")
  cc_base <- analytic %>% mutate(chronic_pain_sap = sap_chronic_pain(analytic))
  cond_mat <- sapply(names(cond_labels), function(cn) cc_base[[cn]] %in% c(TRUE, "Yes"))
  ans_mat  <- sapply(names(cond_labels), function(cn) !is.na(cc_base[[cn]]))
  cc_analytic <- cc_base %>%
    mutate(preinjury_conditions = apply(cond_mat, 1, function(r) paste(cond_labels[r], collapse = "; ")),
           preinjury_conditions = ifelse(nzchar(preinjury_conditions), preinjury_conditions,
                                         ifelse(rowSums(ans_mat) > 0, "None", NA_character_)),
           charlson_n = suppressWarnings(as.numeric(charlson_index)),
           charlson_band = ifelse(is.na(charlson_n), NA_character_,
                            ifelse(charlson_n == 0, "0",
                            ifelse(charlson_n <= 2, "1-2",
                            ifelse(charlson_n <= 4, "3-4", "5 or more")))))

  closed_generic_characteristics(cc_analytic,
        constructs = c("charlson_band", "preinjury_conditions",
                       "comorbidities_psychiatric", "comorbidities_diabetes", "comorbidities_musculoskeletal",
                       "tobacco_use", "preinjury_health", "bmi"),
        names_vec = c("Charlson Comorbidity Index<sup>1</sup>", "Pre-Injury Conditions<sup>2</sup>",
                      "Psychiatric Disorders<sup>4</sup>", "Diabetes<sup>4</sup>", "Musculoskeletal Conditions<sup>3,4</sup>",
                      "Tobacco Use", "Pre-Injury Health Status (VR-1)", "Body Mass Index<sup>6</sup>"),
        filter_cols = "enrolled", mean_sd = "bmi",
        bottom_order_levels = c("Other", "None", "Missing"),
        splits = c(NA, "; ", "; ", "; ", "; ", NA, NA, NA),
        collapse_other_entries = c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
}


#' NSAID subgroup frame and specification
#'
#' @description
#' Builds the SAP section 12 subgroup variables and returns them with the
#' subgroup specification the report iterates over: open versus closed
#' fracture (Gustilo value comparison), pre-existing chronic pain (SAP
#' definition via the chronic_pain construct or preinjury_legpain), smoking
#' history and nicotine use (both from tobacco_use). Missing classifications
#' enter no stratum in any subgroup, per the study PI's 8/29 ruling
#' (patient-reported missing stays missing); the statistician's seven-code
#' validation harness implements the same convention.
#'
#' @param analytic analytic data set that must include injury_gustilo,
#' tobacco_use, and chronic_pain or preinjury_legpain
#'
#' @return list(data, spec): data is the analytic tibble with sg_ columns;
#' spec is a list of (col, label, number) entries for tables 8.7-8.10.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_nsaid_subgroups(analytic)
#' }
closed_nsaid_subgroups <- function(analytic) {
  data <- analytic %>%
    mutate(
      # gic_gustilo code 1 is "Closed", so injury_gustilo is populated for closed
      # fractures too - open versus closed is a value comparison, not a missingness
      # test.
      sg_fracture     = case_when(injury_gustilo %in% "Closed" ~ "Closed fracture",
                                  !is.na(injury_gustilo)       ~ "Open fracture",
                                  TRUE                         ~ NA_character_),
      sg_chronic_pain = ifelse(is.na(sap_chronic_pain(analytic)), NA_character_,
                               ifelse(sap_chronic_pain(analytic), "Chronic pain", "No chronic pain")),
      sg_smoking      = ifelse(tobacco_use %in% c("Current", "Former"), "Ever smoker",
                               ifelse(tobacco_use %in% c("Never", "Never smoker"), "Never smoker", NA_character_)),
      sg_nicotine     = ifelse(tobacco_use %in% "Current", "Current nicotine use",
                               ifelse(tobacco_use %in% c("Former", "Never", "Never smoker"), "No current nicotine use", NA_character_)))
  spec <- list(
    list(col = "sg_fracture",     label = "Open versus Closed Fracture",  number = "8.7"),
    list(col = "sg_chronic_pain", label = "Pre-Existing Chronic Pain",    number = "8.8"),
    list(col = "sg_smoking",      label = "Smoking History",              number = "8.9"),
    list(col = "sg_nicotine",     label = "Nicotine Use",                 number = "8.10"))
  list(data = data, spec = spec)
}


#' Early-censored pool for the tipping-point sensitivity
#'
#' @description
#' The participants a censoring tipping-point scenario may reclassify: enrolled,
#' censored ("check") after their participant-specific risk entry and before the
#' outcome horizon. Mirrors the risk-set filters of
#' closed_survival_analysis_bayes_poisson in entry_construct mode, and parses the
#' day columns itself: analytic columns arrive as character. Returned in fixed
#' study_id order so escalating scenarios stay nested, each a superset of the
#' last rather than an unrelated draw.
#'
#' @param analytic analytic data set that must include study_id, enrolled,
#' surgery_or_healed_type, surgery_or_healed_days, and the entry column
#' @param entry_construct participant-specific entry-day column
#' @param outcome_length upper follow-up horizon in days
#'
#' @return character vector of study ids, sorted.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_ni_early_censored_ids(analytic)
#' }
closed_ni_early_censored_ids <- function(analytic, entry_construct = "primary_entry_day", outcome_length = 365) {
  analytic %>%
    mutate(days = suppressWarnings(as.numeric(surgery_or_healed_days)),
           entry_day = suppressWarnings(as.numeric(.data[[entry_construct]]))) %>%
    filter(enrolled,
           surgery_or_healed_type %in% "check",
           !is.na(days), !is.na(entry_day),
           days > entry_day - 1, days < outcome_length) %>%
    arrange(study_id) %>%
    pull(study_id)
}


#' Arm-differential tipping selection
#'
#' @description
#' Selects the early-censored participants a tipping scenario reclassifies as
#' events, per the statistician's 8/29 arm-differential design: within each
#' arm's early-censored pool (from closed_ni_early_censored_ids), candidates
#' are ordered by a reproducible uniform rank and the first ceiling(p * n) are
#' taken. Selection runs on the arm the models fit: the real treatment_arm
#' column when blinded = FALSE, the study_id digit-sum dummy when blinded =
#' TRUE, mirroring closed_survival_analysis_bayes_poisson. The pool is sorted
#' by study_id before ranking so selection is reproducible across engines
#' given the same seed.
#'
#' @param analytic analytic data set that must include enrolled, treatment_arm,
#' surgery_or_healed_type, surgery_or_healed_days, and the entry column
#' @param p_control fraction of the control-coded arm's pool to reclassify
#' @param p_treatment fraction of the treatment-coded arm's pool to reclassify
#' @param seed selection seed
#' @param blinded when TRUE, selects on the study_id digit-sum dummy arm
#' @param control_arm treatment_arm value coded control
#' @param entry_construct participant-specific entry-day column
#' @param outcome_length upper follow-up horizon in days
#'
#' @return character vector of study ids to reclassify.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_ni_tipping_ids(analytic, p_control = 0, p_treatment = 0.25, seed = 20260830)
#' }
closed_ni_tipping_ids <- function(analytic, p_control, p_treatment, seed,
                                  blinded = FALSE, control_arm = "Group A",
                                  entry_construct = "primary_entry_day", outcome_length = 365) {
  pool_ids <- closed_ni_early_censored_ids(analytic, entry_construct, outcome_length)
  pool <- analytic %>%
    filter(study_id %in% pool_ids) %>%
    arrange(study_id)

  if (blinded) {
    dummy_labels <- blinded_arm_labels(analytic$treatment_arm, control_arm)
    digit_sum <- sapply(strsplit(gsub("[^0-9]", "", as.character(pool$study_id)), ""),
                        function(d) sum(as.integer(d)))
    pool <- pool %>% mutate(selection_arm = ifelse(digit_sum %% 2 == 0, dummy_labels[1], dummy_labels[2]))
  } else {
    pool <- pool %>% mutate(selection_arm = treatment_arm)
  }

  # Arm-label validation: a control_arm absent from the selection labels would
  # silently classify the whole pool as the treatment arm.
  selection_levels <- if (blinded) dummy_labels else
    unique(stats::na.omit(analytic$treatment_arm))
  if (!control_arm %in% selection_levels) {
    stop(sprintf("control_arm \"%s\" does not appear among the selection arm labels (%s)",
                 control_arm, paste(selection_levels, collapse = ", ")))
  }

  # The seed is used locally and the caller's RNG state is restored on exit:
  # a library function must not reposition the global RNG as a side effect.
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = .GlobalEnv) else
    suppressWarnings(rm(".Random.seed", envir = .GlobalEnv)), add = TRUE)
  set.seed(seed)
  pool <- pool %>% mutate(random_rank = stats::runif(dplyr::n()))

  pick <- function(is_control, p) {
    sub <- pool %>%
      filter((selection_arm == control_arm) == is_control) %>%
      arrange(random_rank)
    n_take <- if (p <= 0) 0L else as.integer(ceiling(p * nrow(sub)))
    if (n_take == 0L) character(0) else as.character(sub$study_id[seq_len(n_take)])
  }

  c(pick(TRUE, p_control), pick(FALSE, p_treatment))
}


#' Healed carry-forward sensitivity scenario
#'
#' @description
#' The alternative healed-status carry-forward assumption of the SAP Missing
#' Data section: a healed participant is censored at the actual
#' healing-assessment day (the extended-outcome date on the Time Zero scale)
#' instead of being carried forward to the outcome horizon. Parses the date and
#' day columns itself: analytic columns arrive as character. A healed assessment
#' on or before the risk entry then removes the participant from the
#' delayed-entry risk set entirely, which is the informative-censoring cost the
#' carry-forward decision avoids.
#'
#' @param analytic analytic data set that must include enrolled,
#' surgery_or_healed_type, surgery_or_healed_days,
#' surgery_or_healed_outcome_extended_date, and time_zero
#' @param outcome_length upper follow-up horizon in days
#'
#' @return list(data, affected_n): data is the analytic tibble with
#' surgery_or_healed_days rewritten under the scenario (and cf_affected
#' marking the rewritten rows); affected_n is how many rows were rewritten.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_healed_carry_forward_scenario(analytic)
#' }
closed_healed_carry_forward_scenario <- function(analytic, outcome_length = 365) {
  data <- analytic %>%
    mutate(healed_assess_day = suppressWarnings(as.numeric(
             as.Date(surgery_or_healed_outcome_extended_date) - as.Date(time_zero))),
           cf_affected = enrolled & surgery_or_healed_type %in% "favorable_event" &
             !is.na(healed_assess_day) & healed_assess_day < outcome_length,
           surgery_or_healed_days = ifelse(cf_affected, healed_assess_day,
                                           suppressWarnings(as.numeric(surgery_or_healed_days))))
  list(data = data, affected_n = sum(data$cf_affected, na.rm = TRUE))
}


#' Mean percentage of adherent days by arm
#'
#' @description
#' The SAP section 5 adherence summary: among enrolled participants, the mean
#' percentage of the first total_days days on which the participant met the
#' assigned arm's criteria, from the adherent_days construct, by treatment arm.
#' Parses the day column itself: analytic columns arrive as character.
#'
#' @param analytic analytic data set that must include enrolled, treatment_arm,
#' and adherent_days
#' @param total_days the adherence window length in days
#'
#' @return named character vector of formatted percentages, one per arm.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_adherent_days_percent(analytic)
#' }
closed_adherent_days_percent <- function(analytic, total_days = 21) {
  arms <- sort(unique(stats::na.omit(analytic %>% filter(enrolled) %>% pull(treatment_arm))))
  vapply(arms, function(arm) {
    p <- analytic %>% filter(enrolled, treatment_arm == arm) %>%
      mutate(p = suppressWarnings(as.numeric(adherent_days)) / total_days) %>% pull(p)
    paste0(format(round(100 * mean(p, na.rm = TRUE), 1), nsmall = 1), "%")
  }, character(1))
}


# ---- Treatment assignment for blinded development ----------------------------------------------
#
# Closed displays and treatment-dependent analyses read treatment_arm. During blinded
# development a report builds one reproducible dummy map from the sorted enrolled IDs and
# applies it everywhere, so nothing re-randomizes between tables and nothing is inferred
# from real labels. With blinded = FALSE the actual assignment must be supplied and the
# control arm named; dummy assignments are never generated silently.

#' The two arm labels of a closed table
#'
#' Data labelled Group A / Group B (or with no arm yet) gives exactly those two labels, in that order. Any other
#' pair of treatment names, such as SEXTANT and SOC, is taken from treatment_arm in alphabetical order.
#'
#' @param arm_values treatment_arm values, usually analytic$treatment_arm
#' @noRd
closed_arm_labels <- function(arm_values) {
  default_arms <- c("Group A", "Group B")
  found <- unique(stats::na.omit(as.character(arm_values)))
  if (length(found) == 0 || any(default_arms %in% found)) {
    default_arms
  } else {
    closed_arms_with_fake(arm_values)$arms
  }
}

#' Labels for the dummy arms of a blinded table
#'
#' Group A / Group B unless control_arm is another name, in which case the names in treatment_arm.
#'
#' @param arm_values treatment_arm values, usually analytic$treatment_arm
#' @param control_arm treatment_arm value of the control arm
#' @noRd
blinded_arm_labels <- function(arm_values, control_arm) {
  if (control_arm %in% c("Group A", "Group B")) c("Group A", "Group B") else closed_arm_labels(arm_values)
}

#' Save and restore the caller's random-number state
#' @noRd
save_rng_state <- function() {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
}

#' @noRd
restore_rng_state <- function(old_seed) {
  if (is.null(old_seed)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  } else {
    assign(".Random.seed", old_seed, envir = globalenv())
  }
  invisible(NULL)
}

#' Reproducible dummy treatment assignment map
#' @noRd
dummy_assignment_map <- function(analytic, seed = 20260922, labels = c("Group A", "Group B"), allocation = c(1, 1)) {
  if (length(labels) != 2 || length(allocation) != 2) stop("labels and allocation must each have length two")
  ids <- enrolled_study_ids(analytic)
  n <- length(ids)
  old_seed <- save_rng_state()
  on.exit(restore_rng_state(old_seed), add = TRUE)
  set.seed(seed)
  n_first <- round(n * allocation[1] / sum(allocation))
  arms <- c(rep(labels[1], n_first), rep(labels[2], n - n_first))[sample.int(n)]
  map <- tibble(study_id = ids, treatment_arm = arms)
  attr(map, "assignment_mode") <- "dummy"
  attr(map, "seed") <- seed
  attr(map, "labels") <- labels
  attr(map, "allocation") <- allocation
  attr(map, "n") <- n
  attr(map, "id_hash") <- rlang::hash(ids)
  map
}

#' Check that a map covers the required IDs exactly once with two arms
#' @noRd
validate_assignment_map <- function(map, ids) {
  if (!is.data.frame(map) || !all(c("study_id", "treatment_arm") %in% names(map))) {
    stop("assignment_map must be a data frame with study_id and treatment_arm")
  }
  map <- map %>% mutate(study_id = as.character(study_id)) %>% filter(study_id %in% ids)
  if (any(duplicated(map$study_id))) {
    stop("assignment_map has duplicated study_id values: ", paste(unique(map$study_id[duplicated(map$study_id)]), collapse = ", "))
  }
  missing_ids <- setdiff(ids, map$study_id)
  if (length(missing_ids) > 0) stop("assignment_map does not cover every required study_id: ", paste(missing_ids, collapse = ", "))
  if (any(is.na(map$treatment_arm))) stop("assignment_map has missing treatment_arm values")
  arms <- sort(unique(map$treatment_arm))
  if (length(arms) != 2) stop("assignment_map must contain exactly two arm labels, found: ", paste(arms, collapse = ", "))
  map
}

#' Resolve the treatment assignment used by an analysis
#' @noRd
resolve_treatment_assignment <- function(analytic, blinded = FALSE, assignment_map = NULL, seed = 20260922,
                                         control_arm = "Group A",
                                         labels = blinded_arm_labels(analytic[["treatment_arm"]], control_arm),
                                         allocation = c(1, 1)) {
  if (inherits(assignment_map, "treatment_assignment")) return(assignment_map)
  ids <- enrolled_study_ids(analytic)
  if (isTRUE(blinded)) {
    if (is.null(assignment_map)) {
      map <- dummy_assignment_map(analytic, seed = seed, labels = labels, allocation = allocation)
    } else {
      supplied <- assignment_map
      map <- validate_assignment_map(assignment_map, ids)
      for (a in setdiff(names(attributes(supplied)), names(attributes(map)))) attr(map, a) <- attr(supplied, a)
      if (is.null(attr(map, "assignment_mode"))) attr(map, "assignment_mode") <- "dummy (supplied)"
    }
    mode <- attr(map, "assignment_mode")
    caption <- "Dummy treatment assignment (development output)"
  } else {
    if (is.null(assignment_map)) {
      require_constructs(analytic, "treatment_arm", "blinded = FALSE")
      map <- analytic %>%
        filter(enrolled %in% TRUE) %>%
        transmute(study_id = as.character(study_id), treatment_arm = as.character(treatment_arm))
      if (any(is.na(map$treatment_arm))) {
        stop("blinded = FALSE requires actual treatment_arm for every enrolled participant; ",
             sum(is.na(map$treatment_arm)), " missing")
      }
    } else {
      map <- assignment_map
    }
    map <- validate_assignment_map(map, ids)
    mode <- "actual"
    caption <- "Actual treatment assignment"
  }
  arms <- sort(unique(map$treatment_arm))
  if (is.null(control_arm) || !control_arm %in% arms) {
    stop(sprintf("control_arm \"%s\" does not appear in treatment_arm (levels found: %s)",
                 if (is.null(control_arm)) "NULL" else control_arm, paste(arms, collapse = ", ")))
  }
  treatment_arm <- setdiff(arms, control_arm)
  structure(list(map = map, assignment_mode = mode, arms = arms, control_arm = control_arm,
                 treatment_arm = treatment_arm, contrast = paste0(treatment_arm, " minus ", control_arm),
                 caption = caption, seed = attr(map, "seed"), n = length(ids), id_hash = rlang::hash(ids)),
            class = "treatment_assignment")
}

#' Apply a treatment assignment to the analytic data for closed displays
#' @noRd
apply_treatment_assignment <- function(analytic, assignment) {
  map <- if (inherits(assignment, "treatment_assignment")) assignment$map else assignment
  map <- map %>% transmute(study_id = as.character(study_id), .arm = as.character(treatment_arm))
  analytic %>%
    mutate(study_id = as.character(study_id)) %>%
    select(-any_of("treatment_arm")) %>%
    left_join(map, by = "study_id") %>%
    rename(treatment_arm = .arm)
}

#' Caption text for a treatment assignment
#' @noRd
assignment_caption <- function(assignment, prefix = NULL) {
  txt <- paste0(assignment$caption, "; contrast ", assignment$contrast)
  if (!is.null(prefix)) txt <- paste0(prefix, " (", txt, ")")
  txt
}

#' Treatment-course mappings for pre-post analyses of everyone treated
#' @noRd
synthetic_treatment_course <- function(analytic, seed = 20260922, sets = c("set_1", "set_2")) {
  ids <- enrolled_study_ids(analytic)
  if (length(sets) == 0) stop("no measurement sets are available to draw a synthetic course from")
  old_seed <- save_rng_state()
  on.exit(restore_rng_state(old_seed), add = TRUE)
  set.seed(seed)
  tibble(study_id = ids, treatment_set = sample(sets, length(ids), replace = TRUE),
         course_source = "synthetic")
}

#' Treatment course derived from set-2 presence (reveals allocation)
#' @noRd
treatment_course_from_sets <- function(analytic, set_2_constructs = c("durometer_readings_set_2", "oct_readings_set_2")) {
  ids <- enrolled_study_ids(analytic)
  present <- intersect(set_2_constructs, names(analytic))
  if (length(present) == 0) stop("no set-2 constructs present; cannot derive the treatment course from the export")
  df <- analytic %>% filter(enrolled %in% TRUE) %>% mutate(study_id = as.character(study_id))
  has_set_2 <- Reduce(`|`, lapply(present, function(construct) !is.na(packed_na(df[[construct]]))))
  tibble(study_id = df$study_id, treatment_set = ifelse(has_set_2, "set_2", "set_1"),
         course_source = "derived from set-2 presence (reveals allocation)") %>%
    filter(study_id %in% ids) %>%
    arrange(study_id)
}

#' The two arm labels among enrolled participants
#' @noRd
closed_arm_levels <- function(analytic) {
  require_constructs(analytic, "treatment_arm", "closed display")
  enrolled_arms <- as.character(analytic$treatment_arm[analytic$enrolled %in% TRUE])
  if (any(is.na(enrolled_arms))) {
    stop(sum(is.na(enrolled_arms)), " enrolled participant(s) have no treatment_arm; a closed display needs every enrolled ",
         "participant assigned (or blinded = TRUE for the dummy assignment)")
  }
  arms <- sort(unique(enrolled_arms))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels among enrolled participants, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }
  arms
}

#' The two arm labels, with a fake arm when only one has participants
#'
#' Stops when there are no arm labels, or more than two. With only one, a fake arm is
#' added: "Group B", or "Group A" when the real arm is already "Group B". This assumes the
#' arms are named Group A and Group B, not uniquely named treatment groups. Callers fill
#' the fake arm's column with "." at the end.
#'
#' Exported so the arm handling of closed tables can be checked directly when debugging.
#'
#' @param arm_values treatment_arm values, usually analytic$treatment_arm
#' @param context optional text added to error messages, such as the calling table's name
#'
#' @return A list with arms (the two sorted arm labels), fake_arm_added (logical), and
#'   fake_arm (the added label, or NULL)
#' @export
#'
#' @examples
#' closed_arms_with_fake(c("Group A", "Group A", NA))
closed_arms_with_fake <- function(arm_values, context = "") {
  arms <- sort(unique(stats::na.omit(as.character(arm_values))))
  if (length(arms) == 0) {
    stop("no treatment_arm values found", context)
  }
  fake_arm <- NULL
  if (length(arms) == 1) {
    fake_arm <- if (arms == "Group B") "Group A" else "Group B"
    arms <- sort(c(arms, fake_arm))
  }
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels%s, found %d (%s)",
                 context, length(arms), paste(arms, collapse = ", ")))
  }
  list(arms = arms, fake_arm_added = !is.null(fake_arm), fake_arm = fake_arm)
}

#' Arm, Arm, Overall column names with n
#' @noRd
closed_column_names <- function(first, df, arms) {
  c(first, paste0(arms[1], " (n = ", sum(df$treatment_arm %in% arms[1]), ")"),
    paste0(arms[2], " (n = ", sum(df$treatment_arm %in% arms[2]), ")"), paste0("Overall (n = ", nrow(df), ")"))
}

# ---- Closed characteristics tables ------------------------------------------------------------

#' Patient Characteristics Summary Table by Treatment Arm
#'
#' @description
#' Closed version of patient_characteristics_table: the same rows and definitions for each
#' treatment_arm with an overall column. See patient_characteristics_table for details.
#'
#' @inheritParams patient_characteristics_table
#' @param analytic analytic data set that must include enrolled, treatment_arm and the
#' constructs named by the other arguments
#'
#' @param blinded when TRUE, ignores any real treatment_arm and uses the reproducible dummy assignment
#' built from the sorted enrolled IDs and seed (the same map every closed function builds)
#' @param seed seed for the dummy assignment
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_patient_characteristics_table("Replace with Analytic Tibble", blinded = TRUE)
closed_patient_characteristics_table <- function(analytic, age = "age", sex = "sex", race = "ethnicity_race",
                                                 education = "education", insurance = "insurance", bmi = "bmi",
                                                 comorbidities = "comorbidities_list", tobacco = "tobacco_use",
                                                 health = "preinjury_health",
                                                 health_label = "Self-reported general health (single item)",
                                                  blinded = FALSE, seed = 20260922) {
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("enrolled", "treatment_arm", age, sex, race, education, insurance, bmi, comorbidities, tobacco, health),
    example_types = c("Boolean", "TreatmentArm", "Number", "NamedCategory['Male' 'Female']", "Category", "Category", "Category",
                      "Number", "Category-NS", "NamedCategory['Never' 'Former' 'Current']",
                      "NamedCategory['Excellent' 'Very Good' 'Good' 'Fair' 'Poor']"))
  confirm_stability_of_related_visual('patient_characteristics_table', '1e895a91fe4ab4880fc97ec09d88cf23')
  if (blinded) analytic <- apply_treatment_assignment(analytic, dummy_assignment_map(analytic, seed = seed))
  constructs <- list(age = age, sex = sex, race = race, education = education, insurance = insurance, bmi = bmi,
                     comorbidities = comorbidities, tobacco = tobacco, health = health)
  require_constructs(analytic, c("enrolled", unlist(constructs)), "closed_patient_characteristics_table")
  arms <- closed_arm_levels(analytic)
  df <- analytic %>% filter(enrolled %in% TRUE)
  levels <- characteristics_levels(df, constructs)
  all_rows <- characteristics_rows(df, levels, constructs, health_label)
  a <- characteristics_rows(df %>% filter(treatment_arm %in% arms[1]), levels, constructs, health_label)
  b <- characteristics_rows(df %>% filter(treatment_arm %in% arms[2]), levels, constructs, health_label)
  out <- tibble(Construct = all_rows$Construct, A = a$Value, B = b$Value, Total = all_rows$Value, Is_Header = all_rows$Is_Header)
  kable_indented_rows(out, closed_column_names("Characteristic", df, arms))
}

#' Amputation, Residual Limb and Prostheses Characteristics by Treatment Arm
#'
#' @description
#' Closed version of amputation_characteristics_table: the same rows and definitions for
#' each treatment_arm with an overall column.
#'
#' @inheritParams amputation_characteristics_table
#' @param analytic analytic data set that must include enrolled, treatment_arm and the
#' constructs named by the other arguments
#'
#' @param blinded when TRUE, ignores any real treatment_arm and uses the reproducible dummy assignment
#' built from the sorted enrolled IDs and seed (the same map every closed function builds)
#' @param seed seed for the dummy assignment
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_amputation_characteristics_table("Replace with Analytic Tibble", blinded = TRUE)
closed_amputation_characteristics_table <- function(analytic, anchor = c("first_injection", "consent"), display_years = TRUE,
                                                    regular_levels = regular_use_levels,
                                                    days_since_first_injection = "amputation_days_since",
                                                    days_since_consent = "amputation_days", cause = "amputation_cause",
                                                    side = "amputation_side", days_per_week = "prosthesis_days_per_week",
                                                    hours_per_day = "prosthesis_hours_per_day", devices = "ambulatory_device_list",
                                                    ulcer_stage = "ulcer_stage", prosthesis_type = "prosthesis_type",
                                                    comfort_sit = "socket_comfort_score_sit", comfort_stand = "socket_comfort_score_stand",
                                                    comfort_walk = "socket_comfort_score_walk", medications = "medication_frequency_list",
                                                    skin_treatments = "meds_skin_list", medication_slots = 6, skin_treatment_slots = 5,
                                                     blinded = FALSE, seed = 20260922) {
  anchor <- match.arg(anchor)
  example <- identical(analytic, "Replace with Analytic Tibble")
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("enrolled", "treatment_arm", days_since_first_injection, days_since_consent, cause, side, days_per_week,
                           hours_per_day, devices, ulcer_stage, prosthesis_type, comfort_sit, comfort_stand, comfort_walk, medications,
                           skin_treatments),
    example_types = c("Boolean", "TreatmentArm", "Number", "Number", "Category", "NamedCategory['Left' 'Right']", "Number", "Number",
                      "Category-NS", "Category", "Category", "Number", "Number", "Number",
                      "Character", "Character"))
  if (example) {
    analytic[[medications]] <- sample(example_frequency_lists(medication_slots), nrow(analytic), replace = TRUE)
    analytic[[skin_treatments]] <- sample(example_frequency_lists(skin_treatment_slots), nrow(analytic), replace = TRUE)
  }
  confirm_stability_of_related_visual('amputation_characteristics_table', '737aa9254f7f0f652930aedafd9b8c19')
  if (blinded) analytic <- apply_treatment_assignment(analytic, dummy_assignment_map(analytic, seed = seed))
  constructs <- list(days_since_first_injection = days_since_first_injection, days_since_consent = days_since_consent,
                     cause = cause, side = side, days_per_week = days_per_week, hours_per_day = hours_per_day,
                     devices = devices, ulcer_stage = ulcer_stage, prosthesis_type = prosthesis_type,
                     comfort_sit = comfort_sit, comfort_stand = comfort_stand, comfort_walk = comfort_walk,
                     medications = medications, skin_treatments = skin_treatments,
                     medication_slots = medication_slots, skin_treatment_slots = skin_treatment_slots)
  require_constructs(analytic, c("enrolled", unlist(constructs[c("cause", "side", "days_per_week", "hours_per_day", "devices", "ulcer_stage",
                                                                "prosthesis_type", "comfort_sit", "comfort_stand", "comfort_walk",
                                                                "medications", "skin_treatments")])), "closed_amputation_characteristics_table")
  arms <- closed_arm_levels(analytic)
  df <- analytic %>% filter(enrolled %in% TRUE)
  levels <- amputation_levels(df, constructs)
  all_rows <- amputation_rows(df, levels, constructs, anchor, display_years, regular_levels)
  a <- amputation_rows(df %>% filter(treatment_arm %in% arms[1]), levels, constructs, anchor, display_years, regular_levels)
  b <- amputation_rows(df %>% filter(treatment_arm %in% arms[2]), levels, constructs, anchor, display_years, regular_levels)
  out <- tibble(Construct = all_rows$Construct, A = a$Value, B = b$Value, Total = all_rows$Value, Is_Header = all_rows$Is_Header)
  kable_indented_rows(out, closed_column_names("Characteristic", df, arms))
}

# ---- Closed safety displays and analyses ------------------------------------------------------

#' Participants with complications by Treatment Arm
#'
#' @description
#' Closed version of participants_w_complications: participants with one or more events in
#' each category as n/N (\%) by treatment_arm and overall, with the unknown-ascertainment
#' count. The risk-difference columns come from closed_participant_risk_analysis.
#'
#' @inheritParams participants_w_complications
#' @param analytic analytic data set that must include study_id, enrolled, treatment_arm,
#' complication_data, sae_data, followup_data and the count and exposure constructs
#'
#' @param cell_style "detailed" shows n/N (\%) per arm; "paper" shows the percentage only with the arm N in the header
#' @param blinded when TRUE, ignores any real treatment_arm and uses the reproducible dummy assignment
#' built from the sorted enrolled IDs and seed (the same map every closed function builds)
#' @param seed seed for the dummy assignment
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_participants_w_complications("Replace with Analytic Tibble", blinded = TRUE)
closed_participants_w_complications <- function(analytic, categories = complication_categories(),
                                                count_construct = "complication_count",
                                                exposure_construct = "last_followup_days",
                                                phase = c("all", "set_1", "set_2"), rows = NULL,
                                                cell_style = c("detailed", "paper"), blinded = FALSE, seed = 20260922) {
  phase <- match.arg(phase)
  cell_style <- match.arg(cell_style)
  example <- identical(analytic, "Replace with Analytic Tibble")
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("enrolled", "treatment_arm", "complication_data", "sae_data", "followup_data", count_construct, exposure_construct),
    example_types = c("Boolean", "TreatmentArm", complication_data_example_type, sae_data_example_type,
                      followup_data_example_type, if (!is.null(count_construct)) "Number", "Number"))
  if (example && !is.null(count_construct)) analytic <- example_verified_count(analytic, count_construct)
  confirm_stability_of_related_visual('participants_w_complications', '45373edb3cb01737e8f4694c79b19af1')
  if (blinded) analytic <- apply_treatment_assignment(analytic, dummy_assignment_map(analytic, seed = seed))
  arms <- closed_arm_levels(analytic)
  participants <- participant_event_summary(analytic, categories, count_construct, exposure_construct, phase)
  participants <- participants %>%
    left_join(analytic %>% transmute(study_id = as.character(study_id), treatment_arm), by = "study_id")
  fmt <- function(df) {
    p <- pooled_event_risks(df, categories, rows)
    pct <- trimws(format(round(100 * p$participants_with_event / p$denominator, 1), nsmall = 1))
    if (cell_style == "paper") return(ifelse(p$denominator > 0, paste0(pct, "%"), "-"))
    ifelse(p$denominator > 0, paste0(p$participants_with_event, "/", p$denominator, " (", pct, "%)"),
           paste0(p$participants_with_event, "/", p$denominator))
  }
  denominators <- function(df) max(pooled_event_risks(df, categories, rows)$denominator)
  pooled <- pooled_event_risks(participants, categories, rows)
  out <- tibble(Category = pooled$category,
                A = fmt(participants %>% filter(treatment_arm %in% arms[1])),
                B = fmt(participants %>% filter(treatment_arm %in% arms[2])),
                Total = fmt(participants), `Unknown ascertainment` = pooled$unknown_ascertainment)
  col_names <- if (cell_style == "paper") {
    c("Category", paste0(arms[1], " (N = ", denominators(participants %>% filter(treatment_arm %in% arms[1])), ")"),
      paste0(arms[2], " (N = ", denominators(participants %>% filter(treatment_arm %in% arms[2])), ")"),
      paste0("Total (N = ", denominators(participants), ")"), "Unknown ascertainment")
  } else {
    c("Category", paste0(arms[1], " n/N (%)"), paste0(arms[2], " n/N (%)"), "Total n/N (%)", "Unknown ascertainment")
  }
  footnotes <- c(safety_footnotes(participants, event_category_rows(categories, rows)),
                 if (any(pooled$unknown_ascertainment > 0)) "Ascertainment is unknown when a participant has neither a complication record nor a completed follow-up form." else NULL)
  vis <- kable(out, format = "html", align = "l", col.names = col_names) %>%
    kable_styling("striped", full_width = FALSE, position = "left")
  if (length(footnotes) > 0) vis <- vis %>% add_footnote(footnotes, notation = "number")
  vis
}
#' n/N (\%) cell
#' @noRd
fmt_n_of_total <- function(x, n) {
  ifelse(n > 0, paste0(x, "/", n, " (", trimws(format(round(100 * x / n, 1), nsmall = 1)), "%)"), paste0(x, "/", n))
}

#' Participants with safety events by arm with risk differences
#'
#' @description
#' For each category from complication_categories(), the participants with one or more
#' events by arm (denominator: enrolled participants with known ascertainment) and the risk
#' difference in percentage points, treatment arm minus control arm, with the interval from
#' risk_difference_interval. All-SAE coverage is shown separately from the narrower related
#' SAE category. Blinded results demonstrate pipeline behaviour only.
#'
#' @inheritParams participants_w_complications
#' @param analytic analytic data set that must include study_id, enrolled, complication_data,
#' sae_data, followup_data, the count and exposure constructs, and treatment_arm unless
#' blinded
#' @param blinded when TRUE, ignores any real treatment_arm and uses a reproducible dummy
#' assignment (see resolve_treatment_assignment)
#' @param assignment_map optional data frame with study_id and treatment_arm that overrides the analytic's
#' treatment_arm; it must cover every enrolled participant exactly once with two arm labels
#' @param seed seed for the dummy map
#' @param control_arm value of treatment_arm treated as the control group
#' @param ci_method "newcombe" or "wald"
#' @param cell_style "detailed" shows n/N (\%) per arm; "paper" shows the percentage only and puts
#' the arm denominator in the column header
#' @param return_fit when TRUE, returns a list with the result table (as result_table), the
#' per-category results, the pooled counts, the participant-level inputs, the reconciliation
#' with the verified count, the assignment and the settings
#'
#' @return An HTML table, or a list when return_fit = TRUE.
#' @export
#'
#' @examples
#' closed_participant_risk_analysis("Replace with Analytic Tibble", blinded = TRUE)
#' closed_participant_risk_analysis("Replace with Analytic Tibble", blinded = TRUE, phase = "set_1",
#'                                  count_construct = NULL, rows = "any", cell_style = "paper")
closed_participant_risk_analysis <- function(analytic, categories = complication_categories(),
                                             count_construct = "complication_count",
                                             exposure_construct = "last_followup_days",
                                             phase = c("all", "set_1", "set_2"), rows = NULL,
                                             blinded = FALSE, assignment_map = NULL, seed = 20260922,
                                             control_arm = "Group A", ci_method = c("newcombe", "wald"),
                                             cell_style = c("detailed", "paper"), return_fit = FALSE) {
  phase <- match.arg(phase)
  cell_style <- match.arg(cell_style)
  example <- identical(analytic, "Replace with Analytic Tibble")
  analytic <- if_needed_generate_example_data(
      analytic,
      example_constructs = c("enrolled", "complication_data", "sae_data", "followup_data", count_construct, exposure_construct),
      example_types = c("Boolean", complication_data_example_type, sae_data_example_type, followup_data_example_type,
                        if (!is.null(count_construct)) "Number", "Number"))
  if (example && !is.null(count_construct)) analytic <- example_verified_count(analytic, count_construct)
  ci_method <- match.arg(ci_method)
  assignment <- resolve_treatment_assignment(analytic, blinded, assignment_map, seed, control_arm)
  participants <- participant_event_summary(analytic, categories, count_construct, exposure_construct, phase)
  footnotes <- safety_footnotes(participants, event_category_rows(categories, rows))
  participants <- participants %>% left_join(assignment$map, by = "study_id")
  category_rows <- event_category_rows(categories, rows, attr(participants, "count_source"))
  trt <- assignment$treatment_arm
  ctl <- assignment$control_arm
  results <- bind_rows(lapply(seq_len(nrow(category_rows)), function(i) {
    flag <- participants[[category_rows$flag[i]]]
    arm <- participants$treatment_arm
    x1 <- sum(flag %in% TRUE & arm == trt)
    n1 <- sum(!is.na(flag) & arm == trt)
    x2 <- sum(flag %in% TRUE & arm == ctl)
    n2 <- sum(!is.na(flag) & arm == ctl)
    rd <- risk_difference_interval(x1, n1, x2, n2, method = ci_method)
    tibble(key = category_rows$key[i], category = category_rows$category[i], treatment_events = x1, treatment_n = n1,
           control_events = x2, control_n = n2, total_events = x1 + x2, total_n = n1 + n2,
           unknown_ascertainment = sum(is.na(flag)), risk_difference = rd$estimate, lower = rd$lower,
           upper = rd$upper, method = rd$method, status = rd$status)
  }))
  pct <- function(x, n) ifelse(n > 0, paste0(trimws(format(round(100 * x / n, 1), nsmall = 1)), "%"), "")
  if (cell_style == "paper") {
    out <- results %>% transmute(Category = category, T = pct(treatment_events, treatment_n),
                                 C = pct(control_events, control_n), Total = pct(total_events, total_n),
                                 RD = fmt_estimate(risk_difference, lower, upper, 1), Status = ifelse(status == "ok", "", status))
    col_names <- c("Category", paste0(trt, " (N = ", max(results$treatment_n), ")"), paste0(ctl, " (N = ", max(results$control_n), ")"),
                   paste0("Total (N = ", max(results$total_n), ")"), paste0("Risk difference, ", assignment$contrast, " (95% CI)"), "Status")
  } else {
    out <- results %>% transmute(Category = category, T = fmt_n_of_total(treatment_events, treatment_n),
                                 C = fmt_n_of_total(control_events, control_n), Total = fmt_n_of_total(total_events, total_n),
                                 RD = fmt_estimate(risk_difference, lower, upper, 1), Status = ifelse(status == "ok", "", status))
    col_names <- c("Category", paste0(trt, " n/N (%)"), paste0(ctl, " n/N (%)"), "Total n/N (%)",
                   paste0("Risk difference, ", assignment$contrast, " (95% CI)"), "Status")
  }
  if (all(out$Status == "")) { out$Status <- NULL; col_names <- col_names[-length(col_names)] }
  result_table <- kable(out, format = "html", align = "l", col.names = col_names) %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_footnote(c(assignment_caption(assignment),
                   paste0("Risk difference in percentage points with ",
                          if (ci_method == "newcombe") "Newcombe hybrid score" else "Wald", " 95% CI."),
                   footnotes,
                   if (any(results$unknown_ascertainment > 0)) "Ascertainment is unknown when a participant has neither a complication record nor a completed follow-up form." else NULL),
                 notation = "number")
  if (!return_fit) return(result_table)
  list(result_table = result_table, endpoint = "Participants with safety events", results = results,
       pooled = pooled_event_risks(participants, categories, rows), participants = participants,
       reconciliation = attr(participants, "reconciliation"), assignment = assignment,
       population = paste0("enrolled participants with known safety ascertainment, ", safety_phase_label[[phase]]),
       outcome_definition = "participant with one or more events in the category",
       settings = list(ci_method = ci_method, count_construct = count_construct, exposure_construct = exposure_construct,
                       phase = phase, rows = rows, cell_style = cell_style))
}
#' Total safety events and exact incidence rate ratios by arm
#'
#' @description
#' For each category, the participants, events, person-days and rate per rate_unit
#' person-days by arm, and the incidence rate ratio (treatment arm over control arm) with
#' the exact conditional interval from exact_rate_ratio. The any complication row uses the
#' verified count and exposure constructs; category rows use the long records with the same
#' verified exposure and say so. Participants with missing or nonpositive exposure or
#' unknown ascertainment are excluded from the rate analysis and counted in the footnote.
#' Zero-event arms yield boundary estimates, shown as returned.
#'
#' @inheritParams closed_participant_risk_analysis
#' @param rate_unit person-days per rate unit (100 gives events per 100 person-days)
#' @param cell_style "detailed" shows n / events / person-days / rate per arm; "paper" shows the
#' rate only and puts the arm n and person-days in the column header
#'
#' @return An HTML table, or a list when return_fit = TRUE (result_table, results, pooled,
#' participants, excluded, reconciliation, assignment and settings).
#' @export
#'
#' @examples
#' closed_event_rate_analysis("Replace with Analytic Tibble", blinded = TRUE)
#' closed_event_rate_analysis("Replace with Analytic Tibble", blinded = TRUE, phase = "set_1",
#'                            count_construct = NULL, rows = "any", cell_style = "paper")
closed_event_rate_analysis <- function(analytic, categories = complication_categories(),
                                       count_construct = "complication_count", exposure_construct = "last_followup_days",
                                       phase = c("all", "set_1", "set_2"), rows = NULL,
                                       blinded = FALSE, assignment_map = NULL, seed = 20260922, control_arm = "Group A",
                                       rate_unit = 100, cell_style = c("detailed", "paper"), return_fit = FALSE) {
  phase <- match.arg(phase)
  cell_style <- match.arg(cell_style)
  example <- identical(analytic, "Replace with Analytic Tibble")
  analytic <- if_needed_generate_example_data(
      analytic,
      example_constructs = c("enrolled", "complication_data", "sae_data", "followup_data", count_construct, exposure_construct),
      example_types = c("Boolean", complication_data_example_type, sae_data_example_type, followup_data_example_type,
                        if (!is.null(count_construct)) "Number", "Number"))
  if (example && !is.null(count_construct)) analytic <- example_verified_count(analytic, count_construct)
  assignment <- resolve_treatment_assignment(analytic, blinded, assignment_map, seed, control_arm)
  participants <- participant_event_summary(analytic, categories, count_construct, exposure_construct, phase)
  footnotes <- safety_footnotes(participants, event_category_rows(categories, rows))
  participants <- participants %>% left_join(assignment$map, by = "study_id")
  category_rows <- event_category_rows(categories, rows, attr(participants, "count_source"))
  usable <- participants %>% filter(exposure_valid, ascertained)
  excluded <- participants %>% filter(!exposure_valid | !ascertained) %>%
    transmute(study_id, treatment_arm, exposure_valid, ascertained)
  trt <- assignment$treatment_arm
  ctl <- assignment$control_arm
  arm_totals <- function(df, count_col) {
    tibble(participants = nrow(df), events = sum(df[[count_col]], na.rm = TRUE), person_days = sum(df$exposure_days))
  }
  results <- bind_rows(lapply(seq_len(nrow(category_rows)), function(i) {
    t_arm <- arm_totals(usable %>% filter(treatment_arm == trt), category_rows$count[i])
    c_arm <- arm_totals(usable %>% filter(treatment_arm == ctl), category_rows$count[i])
    rr <- exact_rate_ratio(t_arm$events, t_arm$person_days, c_arm$events, c_arm$person_days)
    tibble(key = category_rows$key[i], category = category_rows$category[i], count_source = category_rows$count_source[i],
           treatment_participants = t_arm$participants, treatment_events = t_arm$events,
           treatment_person_days = t_arm$person_days, treatment_rate = rate_unit * t_arm$events / t_arm$person_days,
           control_participants = c_arm$participants, control_events = c_arm$events,
           control_person_days = c_arm$person_days, control_rate = rate_unit * c_arm$events / c_arm$person_days,
           irr = rr$estimate, lower = rr$lower, upper = rr$upper, p_value = rr$p_value, method = rr$method,
           status = rr$status)
  }))
  rate_lab <- paste0("rate per ", rate_unit, " person-days")
  if (cell_style == "paper") {
    out <- results %>% transmute(Category = category, T = fmt_number(treatment_rate), C = fmt_number(control_rate),
                                 IRR = fmt_estimate(irr, lower, upper, 2), Status = ifelse(status == "ok", "", status))
    col_names <- c("Category",
                   paste0(trt, " (n = ", max(results$treatment_participants), "; ", max(results$treatment_person_days), " person-days): ", rate_lab),
                   paste0(ctl, " (n = ", max(results$control_participants), "; ", max(results$control_person_days), " person-days): ", rate_lab),
                   paste0("IRR ", trt, " over ", ctl, " (exact 95% CI)"), "Status")
  } else {
    out <- results %>% transmute(
      Category = category,
      T = paste0(treatment_participants, " / ", treatment_events, " / ", treatment_person_days, " / ", fmt_number(treatment_rate)),
      C = paste0(control_participants, " / ", control_events, " / ", control_person_days, " / ", fmt_number(control_rate)),
      IRR = fmt_estimate(irr, lower, upper, 2), Status = ifelse(status == "ok", "", status))
    col_names <- c("Category", paste0(trt, ": n / events / person-days / ", rate_lab),
                   paste0(ctl, ": n / events / person-days / ", rate_lab),
                   paste0("IRR ", trt, " over ", ctl, " (exact 95% CI)"), "Status")
  }
  if (all(out$Status == "")) { out$Status <- NULL; col_names <- col_names[-length(col_names)] }
  result_table <- kable(out, format = "html", align = "l", col.names = col_names) %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_footnote(c(assignment_caption(assignment),
                   paste0("Incidence rate ratio, ", trt, " over ", ctl, ", with exact conditional Poisson 95% CI."),
                   footnotes,
                   if (nrow(excluded) > 0) paste0(nrow(excluded), " participant(s) excluded for missing follow-up time or unknown ascertainment.") else NULL),
                 notation = "number")
  if (!return_fit) return(result_table)
  list(result_table = result_table, endpoint = "Total safety events and incidence rates", results = results,
       participants = participants, excluded = excluded, reconciliation = attr(participants, "reconciliation"),
       assignment = assignment,
       population = paste0("enrolled participants with known ascertainment and positive exposure, ", safety_phase_label[[phase]]),
       outcome_definition = paste0("event counts per participant with ", exposure_construct, " as exposure"),
       settings = list(rate_unit = rate_unit, count_construct = count_construct, exposure_construct = exposure_construct,
                       phase = phase, rows = rows, cell_style = cell_style))
}
# ---- Closed repeated-measurement displays and analyses ----------------------------------------

#' Location Measurement Summary Table by Treatment Arm
#'
#' @description
#' Closed version of location_measurement_table: the descriptive panel (pre-injection n and
#' mean (SD), follow-up n and mean (SD), paired n and change mean (SD)) for each
#' treatment_arm. closed_durometer_readings_table and closed_oct_readings_table wrap the
#' default endpoints.
#'
#' @inheritParams location_measurement_table
#' @param analytic analytic data set that must include enrolled, study_id, treatment_arm
#' and the readings construct
#' @param cell_style "detailed" keeps n in every cell; "paper" shows mean (SD) only with the arm N in the column header
#' @param blinded when TRUE, ignores any real treatment_arm and uses the reproducible dummy assignment
#' built from the sorted enrolled IDs and seed (the same map every closed function builds)
#' @param seed seed for the dummy assignment
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_location_measurement_table("Replace with Analytic Tibble", blinded = TRUE)
closed_location_measurement_table <- function(analytic, readings_construct = "durometer_readings_set_1",
                                              fields = c("set", "event", "position", "injection", "reading"),
                                              value_field = "reading", baseline_event = "injection_1",
                                              followup_event = "3_month", followup_label = "3 Month", set = "set_1",
                                              unit = "", keep = NULL, min_valid = 1, cell_style = c("detailed", "paper"),
                                              blinded = FALSE, seed = 20260922) {
  cell_style <- match.arg(cell_style)
  analytic <- if_needed_generate_example_data(
    analytic, example_constructs = c("enrolled", "treatment_arm", readings_construct),
    example_types = c("Boolean", "TreatmentArm", measurement_example_type(fields, value_field)))
  confirm_stability_of_related_visual('location_measurement_table', 'f5e0d4280b45a1c6893b74a8b48b8350')
  if (blinded) analytic <- apply_treatment_assignment(analytic, dummy_assignment_map(analytic, seed = seed))
  arms <- closed_arm_levels(analytic)
  d <- location_change_data(analytic, readings_construct, fields, value_field, baseline_event, followup_event, set, keep, min_valid)
  change <- d$change %>%
    inner_join(analytic %>% transmute(study_id = as.character(study_id), treatment_arm), by = "study_id") %>%
    filter(treatment_arm %in% arms)
  positions <- measurement_positions(change$position)
  desc <- measurement_descriptives(change, positions, "treatment_arm")$descriptive
  block <- function(arm) {
    desc %>% filter(treatment_arm == arm) %>%
      transmute(position = as.character(position),
                !!paste0(arm, "_pre") := fmt_cell_mean_sd(n_baseline, mean_baseline, sd_baseline, cell_style),
                !!paste0(arm, "_fu") := fmt_cell_mean_sd(n_followup, mean_followup, sd_followup, cell_style),
                !!paste0(arm, "_ch") := fmt_cell_mean_sd(n_paired, mean_change, sd_change, cell_style))
  }
  out <- tibble(position = c(positions, "All locations (participant mean)")) %>%
    left_join(block(arms[1]), by = "position") %>%
    left_join(block(arms[2]), by = "position")
  header <- c(" " = 1, 3, 3)
  df <- analytic %>% filter(enrolled %in% TRUE)
  names(header)[2:3] <- if (cell_style == "paper") paste0(arms, " (N = ", c(sum(df$treatment_arm %in% arms[1]), sum(df$treatment_arm %in% arms[2])), ")") else arms
  unit_label <- if (nzchar(unit)) paste0(" ", unit) else ""
  cell_lab <- if (cell_style == "paper") "mean (SD)" else "n; mean (SD)"
  change_lab <- if (cell_style == "paper") "change mean (SD)" else "paired n; change mean (SD)"
  vis <- kable(out, format = "html", align = "l",
               col.names = c("Position", rep(c(paste0("Pre-injection", unit_label, " ", cell_lab),
                                               paste0(followup_label, unit_label, " ", cell_lab), change_lab), 2))) %>%
    add_header_above(header) %>%
    kable_styling("striped", full_width = FALSE, position = "left")

  note <- parse_failure_note(d$parse_failures, value_field)
  if (!is.null(note)) vis <- vis %>% add_footnote(note, notation = "symbol")
  vis
}

#' @rdname closed_location_measurement_table
#' @param mode "1mo", "2mo" or "3mo": the follow-up visit compared with injection_1
#' @export
closed_durometer_readings_table <- function(analytic, mode = "3mo", min_valid = 1, cell_style = c("detailed", "paper"),
                                            blinded = FALSE, seed = 20260922) {
  ev <- mode_followup(mode)
  ep <- default_measurement_endpoints()$durometer
  closed_location_measurement_table(analytic, ep$readings_constructs[1], ep$fields, ep$value_field, "injection_1",
                                    ev[["event"]], ev[["label"]], "set_1", ep$unit, NULL, min_valid, match.arg(cell_style), blinded, seed)
}

#' @rdname closed_location_measurement_table
#' @param orientations optional OCT orientations to include; NULL uses all images
#' @export
closed_oct_readings_table <- function(analytic, mode = "3mo", orientations = NULL, min_valid = 1,
                                      cell_style = c("detailed", "paper"), blinded = FALSE, seed = 20260922) {
  ev <- mode_followup(mode)
  ep <- default_measurement_endpoints()$oct
  keep <- if (is.null(orientations)) NULL else list(orientation = orientations)
  closed_location_measurement_table(analytic, ep$readings_constructs[1], ep$fields, ep$value_field, "injection_1",
                                    ev[["event"]], ev[["label"]], "set_1", "", keep, min_valid, match.arg(cell_style), blinded, seed)
}

#' Two-sample difference in means with a t interval
#' @noRd
two_sample_difference <- function(x_trt, x_ctl, var_equal = TRUE, conf_level = 0.95) {
  x_trt <- x_trt[!is.na(x_trt)]
  x_ctl <- x_ctl[!is.na(x_ctl)]
  if (length(x_trt) < 2 || length(x_ctl) < 2) {
    return(tibble(estimate = if (length(x_trt) > 0 && length(x_ctl) > 0) mean(x_trt) - mean(x_ctl) else NA_real_,
                  lower = NA_real_, upper = NA_real_, p_value = NA_real_,
                  status = "interval not estimable: fewer than two participants in an arm"))
  }
  tt <- tryCatch(stats::t.test(x_trt, x_ctl, var.equal = var_equal, conf.level = conf_level), error = function(e) e)
  if (inherits(tt, "error")) {
    return(tibble(estimate = mean(x_trt) - mean(x_ctl), lower = NA_real_, upper = NA_real_, p_value = NA_real_,
                  status = paste("t-test failed:", conditionMessage(tt))))
  }
  tibble(estimate = unname(tt$estimate[1] - tt$estimate[2]), lower = tt$conf.int[1], upper = tt$conf.int[2],
         p_value = tt$p.value, status = "ok")
}

#' Fit a linear mixed model with nlme and extract one fixed-effect contrast
#' @noRd
lme_contrast_fit <- function(formula, random, data, term, conf_level = 0.95, interval = c("t", "z")) {
  interval <- match.arg(interval)
  messages <- character()
  fit <- withCallingHandlers(
    tryCatch(nlme::lme(fixed = formula, random = random, data = data, method = "REML", na.action = stats::na.omit),
             error = function(e) e),
    warning = function(w) { messages <<- c(messages, conditionMessage(w)); invokeRestart("muffleWarning") })
  not_estimable <- function(status) {
    list(estimate = NA_real_, se = NA_real_, df = NA_real_, lower = NA_real_, upper = NA_real_, p_value = NA_real_,
         interval = interval, status = status, messages = messages, fit = NULL, variance = NULL)
  }
  if (inherits(fit, "error")) return(not_estimable(paste("fit failed:", conditionMessage(fit))))
  tt <- summary(fit)$tTable
  if (!term %in% rownames(tt)) {
    return(not_estimable(paste0("term '", term, "' not estimable (available: ", paste(rownames(tt), collapse = ", "), ")")))
  }
  est <- tt[term, "Value"]
  se <- tt[term, "Std.Error"]
  df <- tt[term, "DF"]
  crit <- if (interval == "z") stats::qnorm(1 - (1 - conf_level) / 2) else stats::qt(1 - (1 - conf_level) / 2, df)
  p_value <- if (interval == "z") 2 * stats::pnorm(-abs(est / se)) else tt[term, "p-value"]
  vc <- tryCatch(nlme::VarCorr(fit), error = function(e) NULL)
  variance <- if (!is.null(vc)) {
    tibble(component = rownames(vc), variance = suppressWarnings(as.numeric(vc[, "Variance"])),
           std_dev = suppressWarnings(as.numeric(vc[, "StdDev"])))
  } else NULL
  near_zero <- !is.null(variance) && any(variance$std_dev[!is.na(variance$std_dev)] < 1e-6)
  list(estimate = est, se = se, df = df, lower = est - crit * se, upper = est + crit * se, p_value = p_value,
       interval = interval, status = if (near_zero) "converged; a random-effect variance is near zero (boundary fit)" else "converged",
       messages = messages, fit = fit, variance = variance)
}

#' Wording for the mixed-model interval in footnotes
#' @noRd
mixed_interval_label <- function(interval, conf_level = 0.95) {
  pct <- paste0(round(100 * conf_level), "% CI")
  if (interval == "z") paste0("Wald normal (z) ", pct, ", as in Stata's mixed command")
  else paste0("t-based ", pct, " on the model degrees of freedom")
}

#' Core between-arm change analysis on location visit means
#' @noRd
location_change_fit <- function(visit_means, assignment, endpoint, unit, baseline_event, followup_event, set, model,
                                location_test, include_p_values, conf_level, settings = list(), model_interval = "t") {
  vm <- visit_means %>% filter(set == !!set, event %in% c(baseline_event, followup_event))
  change <- measurement_visit_change(vm, baseline_event, followup_event) %>% inner_join(assignment$map, by = "study_id")
  positions <- measurement_positions(change$position)
  trt <- assignment$treatment_arm
  ctl <- assignment$control_arm
  desc <- measurement_descriptives(change, positions, "treatment_arm")
  test_label <- paste0(ifelse(location_test == "student", "Student", "Welch"), " two-sample t")
  contrasts <- bind_rows(lapply(positions, function(pos) {
    d <- change %>% filter(position == pos, paired)
    r <- two_sample_difference(d$change[d$treatment_arm == trt], d$change[d$treatment_arm == ctl],
                               var_equal = location_test == "student", conf_level = conf_level)
    tibble(position = pos, comparison = "between-arm difference in participant change (follow-up minus baseline)",
           n_treatment = sum(d$treatment_arm == trt), n_control = sum(d$treatment_arm == ctl), method = test_label, r)
  }))
  overall_d <- desc$participant %>% filter(paired)
  overall_r <- two_sample_difference(overall_d$change[overall_d$treatment_arm == trt],
                                     overall_d$change[overall_d$treatment_arm == ctl],
                                     var_equal = location_test == "student", conf_level = conf_level)
  contrasts <- bind_rows(contrasts,
                         tibble(position = "All locations (participant mean)",
                                comparison = "between-arm difference in participant mean change across locations",
                                n_treatment = sum(overall_d$treatment_arm == trt), n_control = sum(overall_d$treatment_arm == ctl),
                                method = test_label, overall_r))
  if (!include_p_values) contrasts$p_value <- NA_real_

  if (model == "repeated") {
    d <- vm %>%
      inner_join(assignment$map, by = "study_id") %>%
      filter(!is.na(mean)) %>%
      mutate(arm_num = factor(ifelse(treatment_arm == trt, "treatment", "control"), levels = c("control", "treatment")),
             visit = factor(ifelse(event == followup_event, "followup", "baseline"), levels = c("baseline", "followup")),
             value = mean, study_id = factor(study_id), position = factor(position))
    fit <- lme_contrast_fit(value ~ arm_num * visit, ~ 1 | study_id/position, d, "arm_numtreatment:visitfollowup", conf_level,
                            interval = model_interval)
    description <- "linear mixed model of the location visit means with arm, visit and their interaction, random intercepts for participant and for location within participant (REML); the estimate is the arm-by-visit interaction, the between-arm difference in change"
    n_loc <- nrow(distinct(d, study_id, position))
  } else {
    d <- change %>%
      filter(paired) %>%
      mutate(arm_num = factor(ifelse(treatment_arm == trt, "treatment", "control"), levels = c("control", "treatment")),
             study_id = factor(study_id))
    fit <- lme_contrast_fit(change ~ arm_num, ~ 1 | study_id, d, "arm_numtreatment", conf_level, interval = model_interval)
    description <- "linear mixed model of the location changes (follow-up minus baseline) on arm with a random intercept for participant (REML); complete pairs only"
    n_loc <- nrow(d)
  }
  description <- paste0(description, "; ", mixed_interval_label(model_interval, conf_level))
  model_tbl <- tibble(formulation = model, description = description, estimate = fit$estimate, lower = fit$lower,
                      upper = fit$upper, se = fit$se, df = fit$df, p_value = if (include_p_values) fit$p_value else NA_real_,
                      n_participants = n_distinct(d$study_id), n_locations = n_loc, n_observations = nrow(d),
                      status = fit$status, messages = paste(fit$messages, collapse = "; "))
  list(endpoint = endpoint, unit = unit, population = paste0("enrolled participants with usable ", set, " measurements"),
       outcome_definition = "Location values are the mean of the readings at that location at each visit; change is follow-up minus pre-injection, calculated where both visits are available",
       assignment = assignment, contrast = assignment$contrast, method = description,
       descriptive = desc$descriptive, participant = desc$participant, contrasts = contrasts, model = model_tbl,
       model_fit = fit$fit, variance_components = fit$variance, visit_means = vm, change = change,
       settings = c(list(model = model, model_interval = model_interval, location_test = location_test,
                         baseline_event = baseline_event, followup_event = followup_event, set = set,
                         include_p_values = include_p_values, conf_level = conf_level), settings),
       status = fit$status)
}

#' Results table for a location change analysis
#' @noRd
location_change_result_table <- function(result, followup_label, reference_difference, cell_style = "detailed") {
  a <- result$assignment
  desc <- result$descriptive
  positions <- setdiff(levels(desc$position), "All locations (participant mean)")
  arm_n <- result$assignment$map %>% count(treatment_arm)
  n_of <- function(arm) arm_n$n[arm_n$treatment_arm == arm]
  block <- function(arm) {
    desc %>% filter(treatment_arm == arm) %>%
      transmute(position = as.character(position),
                pre = fmt_cell_mean_sd(n_baseline, mean_baseline, sd_baseline, cell_style),
                fu = fmt_cell_mean_sd(n_followup, mean_followup, sd_followup, cell_style),
                ch = fmt_cell_mean_sd(n_paired, mean_change, sd_change, cell_style)) %>%
      rename_with(~ paste0(arm, "_", .x), -position)
  }
  # Location rows carry the two-sample t-test on participant changes; the All locations row
  # carries the mixed-effects model estimate, which is the SAP's primary comparison.
  model <- result$model
  contrasts <- result$contrasts %>%
    filter(position != "All locations (participant mean)") %>%
    transmute(position, diff = ifelse(status == "ok", fmt_estimate(estimate, lower, upper, 2),
                                      paste0(fmt_estimate(estimate, lower, upper, 2), " [", status, "]")))
  overall <- tibble(position = "All locations (participant mean)",
                    diff = ifelse(grepl("^converged", model$status), fmt_estimate(model$estimate, model$lower, model$upper, 2),
                                  paste0(fmt_estimate(model$estimate, model$lower, model$upper, 2), " [", model$status, "]")))
  out <- tibble(position = c(positions, "All locations (participant mean)")) %>%
    left_join(block(a$treatment_arm), by = "position") %>%
    left_join(block(a$control_arm), by = "position") %>%
    left_join(bind_rows(contrasts, overall), by = "position")
  header <- c(" " = 1, 3, 3, " " = 1)
  names(header)[2:3] <- c(arm_header(a$treatment_arm, n_of(a$treatment_arm), cell_style, ""),
                          arm_header(a$control_arm, n_of(a$control_arm), cell_style, ""))
  if (cell_style != "paper") names(header)[2:3] <- c(a$treatment_arm, a$control_arm)
  cell_lab <- if (cell_style == "paper") "mean (SD)" else "n; mean (SD)"
  change_lab <- if (cell_style == "paper") "change mean (SD)" else "paired n; change mean (SD)"
  footnotes <- c(assignment_caption(a),
                 paste0(if (nzchar(result$unit)) paste0("Values in ", result$unit, ". ") else "", result$outcome_definition, "."),
                 paste0("Location rows: ", unique(result$contrasts$method), "-test on participant location changes."),
                 paste0("All locations row: mixed-effects model, not a t-test. ", model$description, "; participants ", model$n_participants,
                        ", locations ", model$n_locations, ", observations ", model$n_observations, "; status: ", model$status,
                        ifelse(nzchar(model$messages), paste0(" (", model$messages, ")"), ""), "."))
  if (!is.null(reference_difference)) {
    footnotes <- c(footnotes, paste0("The ", reference_difference, " ", result$unit,
                                     " value is the group-level efficacy reference for the overall between-arm difference in change, not a participant responder rule."))
  }
  footnotes <- c(footnotes, parse_failure_note(result$settings$parse_failures, result$settings$value_field))
  kable(out, format = "html", align = "l",
        col.names = c("Location", rep(c(paste0("Pre ", cell_lab), paste0(followup_label, " ", cell_lab), change_lab), 2),
                      paste0("Difference in change, ", a$contrast, " (95% CI)"))) %>%
    add_header_above(header) %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_footnote(footnotes, notation = "number")
}
#' Between-arm change in a repeated location measurement
#'
#' @description
#' Builds location-level visit means from a packed measurement construct, describes
#' baseline, follow-up and paired change by arm and location (with a participant-mean
#' overall row), compares participant changes between arms at each location with a
#' two-sample t-test, and fits a multilevel model for the overall between-arm difference in
#' change. The result table has one difference column: the location rows carry the t-test and
#' the All locations row carries the mixed-model estimate, and the footnote says so. Two model formulations are offered because an arm-and-time repeated-measures
#' specification and a change-score specification are not identical: model = "repeated" fits
#' the visit means with an arm-by-visit interaction and random intercepts for participant
#' and location within participant; model = "change" fits the location changes with a
#' participant random intercept. The formulation is recorded in the result. Works for any
#' endpoint defined as in default_measurement_endpoints (durometer, OCT width, or another
#' packed measurement family). Blinded results demonstrate pipeline behaviour only.
#'
#' @inheritParams location_measurement_table
#' @inheritParams closed_participant_risk_analysis
#' @param analytic analytic data set that must include study_id, enrolled, the readings
#' construct, and treatment_arm unless blinded
#' @param endpoint_label label used in the result
#' @param model "repeated" (location visit means with arm, visit and their interaction, random
#' intercepts for participant and for location within participant) or "change" (location change
#' scores on arm with a random intercept for participant, locations nested within participant)
#' @param model_interval interval for the mixed-model contrast: "t" uses the model degrees of
#' freedom; "z" uses the Wald normal interval, as Stata's mixed command reports
#' @param location_test "student" (pooled variance) or "welch" for the location t-tests
#' @param include_p_values add p-values to the contrasts (off unless agreed)
#' @param conf_level confidence level
#' @param reference_difference optional group-level efficacy reference (for example 6.4 DU)
#' stated in the footnote
#' @param cell_style "detailed" keeps n in every cell; "paper" shows mean (SD) only with the arm N in the column header
#' @param return_fit when TRUE, returns a list with the result table (as result_table), the
#' descriptive panel, the participant-level changes, the location contrasts, the model row,
#' the variance components, the fitted model, the visit means, the assignment, the settings and
#' pooled_change_sd (the arm-blind SD of participant change, a nuisance input for labelled blinded planning)
#'
#' @return An HTML table, or a list when return_fit = TRUE.
#' @export
#'
#' @examples
#' closed_location_change_analysis("Replace with Analytic Tibble", blinded = TRUE, unit = "DU", reference_difference = 6.4)
closed_location_change_analysis <- function(analytic, readings_construct = "durometer_readings_set_1",
                                            fields = c("set", "event", "position", "injection", "reading"),
                                            value_field = "reading", endpoint_label = "Location measurement",
                                            unit = "", baseline_event = "injection_1", followup_event = "3_month",
                                            followup_label = "3 Month", set = "set_1", keep = NULL,
                                            blinded = FALSE, assignment_map = NULL, seed = 20260922,
                                            control_arm = "Group A", model = c("repeated", "change"),
                                            model_interval = c("t", "z"),
                                            location_test = c("student", "welch"), include_p_values = FALSE,
                                            min_valid = 1, conf_level = 0.95, reference_difference = NULL,
                                            cell_style = c("detailed", "paper"), return_fit = FALSE) {
  analytic <- if_needed_generate_example_data(analytic, example_constructs = c("enrolled", readings_construct),
      example_types = c("Boolean", measurement_example_type(fields, value_field)))
  model <- match.arg(model)
  model_interval <- match.arg(model_interval)
  location_test <- match.arg(location_test)
  cell_style <- match.arg(cell_style)
  assignment <- resolve_treatment_assignment(analytic, blinded, assignment_map, seed, control_arm)
  long <- unpack_measurement_readings(analytic, readings_construct, fields, value_field) %>% keep_measurement_rows(keep)
  if (!set %in% long$set) stop("set '", set, "' has no readings in ", readings_construct)
  vm <- measurement_visit_means(long, min_valid)
  result <- location_change_fit(vm, assignment, endpoint_label, unit, baseline_event, followup_event, set, model,
                                location_test, include_p_values, conf_level,
                                settings = list(readings_construct = readings_construct, value_field = value_field,
                                                keep = keep, min_valid = min_valid, reference_difference = reference_difference,
                                                parse_failures = sum(long$parse_failed)),
                                model_interval = model_interval)
  result$settings$cell_style <- cell_style
  result$result_table <- location_change_result_table(result, followup_label, reference_difference, cell_style)
  result$pooled_change_sd <- pooled_change_sd(result)
  if (!return_fit) return(result$result_table)
  result
}

#' Pre-post change in everyone who received the active treatment
#'
#' @description
#' Supportive pre-versus-follow-up analysis in everyone who received the active treatment,
#' using each participant's own treatment course: the set named in the course mapping
#' (study_id, treatment_set), for example set 1 for initially treated participants and set 2
#' for initially controlled participants who later received treatment. One person's control
#' period is never an additional recipient. The course must be supplied: actual receipt is
#' not random dummy assignment and cannot be fabricated. course_source = "synthetic" supplies a
#' labelled synthetic course for development; "from_sets" or the study's own mapping belongs in
#' the restricted report. Incomplete courses contribute their observed visits to the nested
#' pre-post model; paired descriptive n is reported separately.
#'
#' @inheritParams location_measurement_table
#' @param analytic analytic data set that must include study_id, enrolled and the readings
#' constructs
#' @param course data frame with study_id and treatment_set (and optionally course_source); ignored unless
#' course_source = "supplied"
#' @param course_source "supplied" uses course; "synthetic" draws a reproducible synthetic course from seed for
#' development, restricted to the sets present in the export, and labels the output as synthetic; "from_sets"
#' derives the course from the presence of the second-course readings construct (a participant with a second
#' course was initially controlled), which reveals allocation and belongs only in the restricted report. A
#' supplied or derived course stops with an error when it names a set whose readings are not exported
#' @param seed seed for the synthetic course
#' @param model_interval interval for the mixed-model estimate: "t" uses the model degrees of
#' freedom; "z" uses the Wald normal interval, as Stata's mixed command reports
#' @param cell_style "detailed" keeps n in every cell; "paper" shows mean (SD) only
#' @param readings_constructs packed constructs for every course; all must be exported unless
#' course_source = "synthetic", which uses the ones present
#' @param endpoint_label label used in the result
#' @param conf_level confidence level
#' @param return_fit when TRUE, returns a list with the result table (as result_table), the
#' descriptive panel, the model row, the course counts and the settings
#'
#' @return An HTML table, or a list when return_fit = TRUE.
#' @export
#'
#' @examples
#' closed_pre_post_course_analysis("Replace with Analytic Tibble", course_source = "synthetic")
closed_pre_post_course_analysis <- function(analytic, course = NULL, course_source = c("supplied", "synthetic", "from_sets"),
                                            readings_constructs = c("durometer_readings_set_1", "durometer_readings_set_2"),
                                            fields = c("set", "event", "position", "injection", "reading"),
                                            value_field = "reading", endpoint_label = "Location measurement, all treated",
                                            unit = "", baseline_event = "injection_1", followup_event = "3_month",
                                            followup_label = "3 Month", keep = NULL, min_valid = 1, conf_level = 0.95,
                                            model_interval = c("t", "z"), seed = 20260922,
                                            cell_style = c("detailed", "paper"), return_fit = FALSE) {
  analytic <- if_needed_generate_example_data(analytic, example_constructs = c("enrolled", readings_constructs[1]),
      example_types = c("Boolean", measurement_example_type(fields, value_field)))
  model_interval <- match.arg(model_interval)
  course_source <- match.arg(course_source)
  cell_style <- match.arg(cell_style)
  if (course_source == "synthetic") {
    # Development only: the synthetic course runs on whatever course constructs are exported, so
    # a report can be built before the second course exists. An actual course needs them all.
    readings_constructs <- intersect(readings_constructs, names(analytic))
    if (length(readings_constructs) == 0) stop("none of the readings constructs are in the export")
  } else {
    require_constructs(analytic, readings_constructs, "closed_pre_post_course_analysis with an actual course")
  }
  long <- unpack_measurement_readings(analytic, readings_constructs, fields, value_field) %>% keep_measurement_rows(keep)
  available_sets <- sort(unique(long$set))
  if (course_source == "synthetic") {
    course <- synthetic_treatment_course(analytic, seed, sets = available_sets)
  } else if (course_source == "from_sets") {
    course <- treatment_course_from_sets(analytic, readings_constructs[-1])
  }
  if (!is.data.frame(course) || !all(c("study_id", "treatment_set") %in% names(course))) {
    stop("course must be a data frame with study_id and treatment_set (the measurement set that carried the active ",
         "treatment for each participant), or course_source must be \"synthetic\" or \"from_sets\"")
  }
  # An actual course (supplied or derived) must be measurable: every set it names has to be in
  # the export. Only the synthetic development course is allowed to run on a partial export.
  missing_sets <- setdiff(unique(as.character(course$treatment_set)), available_sets)
  if (course_source != "synthetic" && length(missing_sets) > 0) {
    stop("the treatment course names measurement sets with no readings in the export (",
         paste(missing_sets, collapse = ", "), "); export the second-course constructs (",
         paste(readings_constructs[-1], collapse = ", "), ") before running the actual all-treated analysis, ",
         "or use course_source = \"synthetic\" for development")
  }
  course <- course %>%
    transmute(study_id = as.character(study_id), treatment_set = as.character(treatment_set),
              course_source = if ("course_source" %in% names(course)) course_source else "supplied")
  if (any(duplicated(course$study_id))) stop("course has duplicated study_id values")
  not_enrolled <- setdiff(course$study_id, enrolled_study_ids(analytic))
  if (length(not_enrolled) > 0) stop("course names study_id values that are not enrolled: ", paste(not_enrolled, collapse = ", "))
  synthetic <- any(grepl("synthetic", course$course_source))
  vm <- measurement_visit_means(long, min_valid)
  selected <- vm %>%
    inner_join(course, by = "study_id") %>%
    filter(set == treatment_set, event %in% c(baseline_event, followup_event))
  change <- measurement_visit_change(selected, baseline_event, followup_event) %>% mutate(group = "All treated")
  positions <- measurement_positions(change$position)
  desc <- measurement_descriptives(change, positions, "group")
  d <- selected %>%
    filter(!is.na(mean)) %>%
    mutate(visit = factor(ifelse(event == followup_event, "followup", "baseline"), levels = c("baseline", "followup")),
           value = mean, study_id = factor(study_id), position = factor(position))
  fit <- lme_contrast_fit(value ~ visit, ~ 1 | study_id/position, d, "visitfollowup", conf_level, interval = model_interval)
  model <- tibble(formulation = "pre-post nested",
                  description = paste0("linear mixed model of the location visit means on visit with random intercepts for participant and for location within participant (REML); the estimate is the change from pretreatment to follow-up; ",
                                       mixed_interval_label(model_interval, conf_level)),
                  estimate = fit$estimate, lower = fit$lower, upper = fit$upper, se = fit$se, df = fit$df, p_value = fit$p_value,
                  n_participants = n_distinct(d$study_id), n_locations = nrow(distinct(d, study_id, position)),
                  n_observations = nrow(d), status = fit$status, messages = paste(fit$messages, collapse = "; "))
  course_counts <- course %>% count(treatment_set, name = "participants_selected")
  caption <- if (synthetic) "Synthetic treatment-course selection (development output)" else "Actual treatment-course selection (restricted)"
  cell_lab <- if (cell_style == "paper") "mean (SD)" else "n; mean (SD)"
  change_lab <- if (cell_style == "paper") "Change mean (SD)" else "Paired n; change mean (SD)"
  out <- desc$descriptive %>% transmute(
    Location = as.character(position),
    !!paste0("Pretreatment ", cell_lab) := fmt_cell_mean_sd(n_baseline, mean_baseline, sd_baseline, cell_style),
    !!paste0(followup_label, " ", cell_lab) := fmt_cell_mean_sd(n_followup, mean_followup, sd_followup, cell_style),
    !!change_lab := fmt_cell_mean_sd(n_paired, mean_change, sd_change, cell_style),
    `Model change, follow-up minus pretreatment (95% CI)` = ifelse(position == "All locations (participant mean)",
                                                                    fmt_estimate(model$estimate, model$lower, model$upper, 2), ""))
  n_treated <- n_distinct(selected$study_id)
  result_table <- kable(out, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_footnote(c(caption,

                   paste0("Participants by treatment course: ",
                          paste(paste0(course_counts$treatment_set, ": ", course_counts$participants_selected), collapse = "; "),
                          if (length(available_sets) < 2) "; the second course will be included once its readings are exported" else "", "."),
                   paste0(if (nzchar(unit)) paste0("Values in ", unit, ". ") else "",
                          "Pretreatment and follow-up visits are those of each participant's own treatment course, not the control period."),
                   paste0(model$description, "; participants ", model$n_participants, ", locations ", model$n_locations,
                          ", observations ", model$n_observations, "; status: ", model$status, ".")),
                 notation = "number")
  if (!return_fit) return(result_table)
  list(result_table = result_table, endpoint = endpoint_label, unit = unit, caption = caption, synthetic_course = synthetic,
       course_source = paste(unique(course$course_source), collapse = "; "),
       population = "all participants who received the active treatment, measured in their own treatment course",
       contrast = "follow-up minus pretreatment (within participant)", method = model$description,
       descriptive = desc$descriptive, participant = desc$participant, model = model, model_fit = fit$fit,
       variance_components = fit$variance, change = change, course_counts = course_counts,
       participants_without_course_data = setdiff(course$study_id, unique(selected$study_id)),
       settings = list(readings_constructs = readings_constructs, value_field = value_field, baseline_event = baseline_event,
                       followup_event = followup_event, keep = keep, min_valid = min_valid, conf_level = conf_level),
       status = fit$status)
}

# ---- Closed patient-reported outcomes ---------------------------------------------------------

#' Patient Reported Outcomes Summary Table by Treatment Arm
#'
#' @description
#' Closed version of patient_reported_outcomes_table: observed n, mean (SD) and missing n
#' per instrument and visit for each treatment_arm and overall. The model contrasts come
#' from closed_gee_visit_contrast_analysis.
#'
#' @inheritParams patient_reported_outcomes_table
#' @param analytic analytic data set that must include enrolled, study_id, treatment_arm
#' and the score constructs
#'
#' @param cell_style "detailed" shows n; mean (SD); missing per cell; "paper" shows mean (SD) only
#' @param blinded when TRUE, ignores any real treatment_arm and uses the reproducible dummy assignment
#' built from the sorted enrolled IDs and seed (the same map every closed function builds)
#' @param seed seed for the dummy assignment
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_patient_reported_outcomes_table("Replace with Analytic Tibble", blinded = TRUE)
closed_patient_reported_outcomes_table <- function(analytic, score_families = default_score_families(),
                                                   promis_construct = "promis_data", cell_style = c("detailed", "paper"),
                                                   blinded = FALSE, seed = 20260922) {
  cell_style <- match.arg(cell_style)
  constructs <- unlist(score_families, use.names = FALSE)
  analytic <- if_needed_generate_example_data(
    analytic, example_constructs = c("enrolled", "treatment_arm", constructs, promis_construct),
    example_types = c("Boolean", "TreatmentArm", rep("Number", length(constructs)),
                      if (!is.null(promis_construct)) promis_data_example_type))
  confirm_stability_of_related_visual('patient_reported_outcomes_table', '4683d232578e4a6c2b1c7d39f5c4ce88')
  if (blinded) analytic <- apply_treatment_assignment(analytic, dummy_assignment_map(analytic, seed = seed))
  arms <- closed_arm_levels(analytic)
  long <- unpack_score_families(analytic, score_families, promis_construct = promis_construct) %>%
    left_join(analytic %>% transmute(study_id = as.character(study_id), treatment_arm), by = "study_id")
  df <- analytic %>% filter(enrolled %in% TRUE)
  fmt <- function(l, n_tot) score_family_rows(l, n_tot) %>%
    transmute(instrument, visit, val = if (cell_style == "paper") ifelse(n > 0, msd, "-") else paste0(n, "; ", msd, "; ", missing))
  joined <- fmt(long, nrow(df)) %>% rename(Total = val) %>%
    left_join(fmt(long %>% filter(treatment_arm %in% arms[1]), sum(df$treatment_arm %in% arms[1])) %>% rename(A = val),
              by = c("instrument", "visit")) %>%
    left_join(fmt(long %>% filter(treatment_arm %in% arms[2]), sum(df$treatment_arm %in% arms[2])) %>% rename(B = val),
              by = c("instrument", "visit"))
  table_raw <- bind_rows(lapply(levels(joined$instrument), function(inst) {
    r <- joined %>% filter(instrument == inst)
    bind_rows(tibble(Construct = inst, A = "", B = "", Total = "", Is_Header = TRUE),
              r %>% transmute(Construct = paste0(as.character(visit), ", mean (SD)"), A, B, Total, Is_Header = FALSE))
  }))
  vis <- kable_indented_rows(table_raw, paste0(closed_column_names("Instrument / visit", df, arms),
                                               c("", rep(if (cell_style == "paper") ": mean (SD)" else ": n; mean (SD); missing", 3))))

  vis
}

#' GEE fit with visit-specific arm contrasts
#' @noRd
gee_visit_fit <- function(d, corstr, family, contrast_type, conf_level, visits) {
  n_part <- n_distinct(d$study_id)
  empty <- function(status) tibble(visit = visits, estimate = NA_real_, lower = NA_real_, upper = NA_real_, se = NA_real_,
                                   p_value = NA_real_, n_participants = n_part, n_observations = nrow(d), status = status)
  if (!requireNamespace("geepack", quietly = TRUE)) return(empty("geepack not installed; GEE not fitted"))
  d <- d %>% arrange(study_id, visit) %>% mutate(id = as.integer(factor(study_id)))
  messages <- character()
  fit <- withCallingHandlers(
    tryCatch(geepack::geeglm(score ~ arm_num * visit, id = id, data = d, family = family, corstr = corstr), error = function(e) e),
    warning = function(w) { messages <<- c(messages, conditionMessage(w)); invokeRestart("muffleWarning") })
  if (inherits(fit, "error")) return(empty(paste("GEE fit failed:", conditionMessage(fit))))
  beta <- stats::coef(fit)
  V <- fit$geese$vbeta
  rownames(V) <- colnames(V) <- names(beta)
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  bind_rows(lapply(visits, function(v) {
    inter <- paste0("arm_numtreatment:visit", v)
    L <- setNames(rep(0, length(beta)), names(beta))
    if (contrast_type == "visit_difference") L["arm_numtreatment"] <- 1
    if (!inter %in% names(L)) return(empty(paste0("interaction term for ", v, " not estimable")) %>% filter(visit == v))
    L[inter] <- 1
    if (any(is.na(beta[L != 0]))) return(empty("coefficient not estimable (aliased)") %>% filter(visit == v))
    est <- sum(L * beta)
    se <- suppressWarnings(sqrt(as.numeric(t(L) %*% V %*% L)))
    if (is.na(se) || !is.finite(se)) {
      return(tibble(visit = v, estimate = est, lower = NA_real_, upper = NA_real_, se = NA_real_, p_value = NA_real_,
                    n_participants = n_part, n_observations = nrow(d),
                    status = "sandwich variance not estimable (too few clusters); interval not reported"))
    }
    tibble(visit = v, estimate = est, lower = est - z * se, upper = est + z * se, se = se,
           p_value = 2 * stats::pnorm(-abs(est / se)), n_participants = n_part, n_observations = nrow(d),
           status = if (length(messages) > 0) paste("converged with warnings:", paste(messages, collapse = "; ")) else "converged")
  }))
}

#' Patient-reported outcomes by arm with GEE visit contrasts
#'
#' @description
#' Describes each score family by visit and arm (observed n, mean (SD), missing n) and fits
#' a generalized estimating equation with categorical visit, arm and their interaction,
#' participant as the cluster, via geepack with a robust sandwich variance and Wald normal
#' intervals. The reported arm contrast at each follow-up visit is either the between-arm
#' difference at that visit (contrast = "visit_difference": arm main effect plus interaction)
#' or the between-arm difference in change from baseline (contrast = "change_from_baseline":
#' interaction alone). Family, link, working correlation and the absence of a small-sample
#' correction are explicit arguments and are recorded. With few participants the fit can
#' fail or the sandwich variance can be unreliable; the status column says so and the
#' descriptive panel stands on its own.
#'
#' @inheritParams patient_reported_outcomes_table
#' @inheritParams closed_participant_risk_analysis
#' @param analytic analytic data set that must include study_id, enrolled, the score
#' constructs (and the packed PROMIS-29 construct when present), and treatment_arm unless blinded
#' @param contrast "visit_difference" or "change_from_baseline"
#' @param corstr working correlation for geepack
#' @param family GLM family object; gaussian identity by default
#' @param conf_level confidence level
#' @param cell_style "detailed" shows n; mean (SD); missing per cell; "paper" shows mean (SD) only with the arm N in the header
#' @param return_fit when TRUE, returns a list with the result table (as result_table), the
#' descriptive panel, the pooled panel, the contrasts, the long data, the assignment and the
#' settings
#'
#' @return An HTML table, or a list when return_fit = TRUE.
#' @export
#'
#' @examples
#' closed_gee_visit_contrast_analysis("Replace with Analytic Tibble", blinded = TRUE)
closed_gee_visit_contrast_analysis <- function(analytic, score_families = default_score_families(),
                                               promis_construct = "promis_data", blinded = FALSE,
                                               assignment_map = NULL, seed = 20260922, control_arm = "Group A",
                                               contrast = c("visit_difference", "change_from_baseline"),
                                               corstr = "exchangeable", family = stats::gaussian(), conf_level = 0.95,
                                               cell_style = c("detailed", "paper"), return_fit = FALSE) {
  cell_style <- match.arg(cell_style)
  analytic <- if_needed_generate_example_data(
    analytic, example_constructs = c("enrolled", unlist(score_families, use.names = FALSE), promis_construct),
    example_types = c("Boolean", rep("Number", length(unlist(score_families))),
                      if (!is.null(promis_construct)) promis_data_example_type))
  contrast <- match.arg(contrast)
  assignment <- resolve_treatment_assignment(analytic, blinded, assignment_map, seed, control_arm)
  long <- unpack_score_families(analytic, score_families, promis_construct = promis_construct)
  visits <- setdiff(levels(long$visit), levels(long$visit)[1])
  n_enrolled <- length(enrolled_study_ids(analytic))
  d_all <- long %>%
    inner_join(assignment$map, by = "study_id") %>%
    mutate(arm_num = factor(ifelse(treatment_arm == assignment$treatment_arm, "treatment", "control"),
                            levels = c("control", "treatment")))
  arm_n <- assignment$map %>% count(treatment_arm, name = "arm_total")
  descriptive <- d_all %>%
    group_by(instrument, visit, treatment_arm) %>%
    summarise(n = sum(!is.na(score)), mean = if (any(!is.na(score))) mean(score, na.rm = TRUE) else NA_real_,
              sd = stats::sd(score, na.rm = TRUE), .groups = "drop") %>%
    left_join(arm_n, by = "treatment_arm") %>%
    mutate(missing = arm_total - n) %>%
    select(-arm_total)
  pooled <- d_all %>%
    group_by(instrument, visit) %>%
    summarise(n = sum(!is.na(score)), mean = if (any(!is.na(score))) mean(score, na.rm = TRUE) else NA_real_,
              sd = stats::sd(score, na.rm = TRUE), .groups = "drop") %>%
    mutate(missing = n_enrolled - n)
  contrasts <- bind_rows(lapply(levels(long$instrument), function(inst) {
    d <- d_all %>% filter(instrument == inst, !is.na(score)) %>% droplevels()
    if (nrow(d) == 0) {
      return(tibble(instrument = inst, visit = visits, estimate = NA_real_, lower = NA_real_, upper = NA_real_,
                    se = NA_real_, p_value = NA_real_, n_participants = 0L, n_observations = 0L, status = "no observed scores"))
    }
    d$visit <- factor(as.character(d$visit), levels = levels(long$visit))
    gee_visit_fit(d, corstr, family, contrast, conf_level, visits) %>% mutate(instrument = inst, .before = 1)
  }))
  a <- assignment
  desc_cells <- descriptive %>%
    mutate(cell = if (cell_style == "paper") ifelse(n > 0, paste0(fmt_number(mean, 1), " (", fmt_number(sd, 1), ")"), "-") else
      ifelse(n > 0, paste0(n, "; ", fmt_number(mean, 1), " (", fmt_number(sd, 1), "); ", missing), paste0("0; -; ", missing))) %>%
    select(instrument, visit, treatment_arm, cell) %>%
    pivot_wider(names_from = treatment_arm, values_from = cell, names_prefix = "arm: ")
  con <- contrasts %>%
    mutate(visit = factor(visit, levels = levels(desc_cells$visit)),
           instrument = factor(instrument, levels = levels(desc_cells$instrument)),
           est = ifelse(grepl("^converged", status), fmt_estimate(estimate, lower, upper, 1), paste0("Not estimated [", status, "]"))) %>%
    select(instrument, visit, est)
  desc_cells <- desc_cells %>% left_join(con, by = c("instrument", "visit")) %>% mutate(est = replace_na(est, ""))
  table_raw <- bind_rows(lapply(levels(desc_cells$instrument), function(inst) {
    r <- desc_cells %>% filter(instrument == inst) %>% arrange(visit)
    bind_rows(tibble(Construct = inst, T = "", C = "", E = "", Is_Header = TRUE),
              r %>% transmute(Construct = paste0(as.character(visit), ", mean (SD)"), T = .data[[paste0("arm: ", a$treatment_arm)]],
                              C = .data[[paste0("arm: ", a$control_arm)]], E = est, Is_Header = FALSE))
  }))
  method <- paste0("GEE with ", family$family, " family, ", family$link, " link, ", corstr,
                   " working correlation, robust sandwich SE and Wald normal 95% CI (no small-sample correction).")
  outcome_definition <- ifelse(contrast == "visit_difference", "Contrast: between-arm difference at each follow-up visit.",
                               "Contrast: between-arm difference in change from baseline at each follow-up visit.")
  result_table <- kable_indented_rows(table_raw, c("Instrument / visit",
                                                  arm_header(a$treatment_arm, sum(arm_n$arm_total[arm_n$treatment_arm == a$treatment_arm]), cell_style, "n; mean (SD); missing"),
                                                  arm_header(a$control_arm, sum(arm_n$arm_total[arm_n$treatment_arm == a$control_arm]), cell_style, "n; mean (SD); missing"),
                                                  paste0("GEE contrast, ", a$contrast, " (95% CI)"))) %>%
    add_footnote(c(assignment_caption(a), method, outcome_definition), notation = "number")
  if (!return_fit) return(result_table)
  list(result_table = result_table, endpoint = "Patient-reported outcomes", population = "enrolled participants with an observed score",
       outcome_definition = outcome_definition, assignment = assignment, contrast = assignment$contrast, method = method,
       descriptive = descriptive, pooled = pooled, contrasts = contrasts, long = d_all,
       settings = list(contrast = contrast, corstr = corstr, family = family$family, link = family$link, conf_level = conf_level),
       status = if (all(grepl("^converged", contrasts$status))) "ok" else "one or more instruments did not fit")
}

# ---- Closed missing-data sensitivity ----------------------------------------------------------

#' Missing-data sensitivity for repeated location measurements
#'
#' @description
#' Re-runs the between-arm change analysis of each measurement endpoint under alternative
#' handling of missing follow-up location means and reports every estimate beside the
#' primary estimate. Rows per endpoint: the primary analysis (all observed visit means, mixed
#' model under a missing-at-random working assumption), the complete-pairs analysis
#' (locations with both visits), and, when delta_values is supplied, delta-adjusted single
#' imputation in which each missing follow-up location mean is set to the participant's
#' baseline mean plus the pooled observed mean change plus delta (a stated departure from
#' missing at random). Delta values are explicit configuration and no missing-at-random test
#' is reported.
#'
#' @inheritParams closed_location_change_analysis
#' @param endpoints named list of endpoint definitions from default_measurement_endpoints
#' @param delta_values delta departures in outcome units: a numeric vector applied to every
#' endpoint, or a named list with an element per endpoint; NULL runs only the primary and
#' complete-pairs rows
#' @param return_fit when TRUE, returns a list with the result table (as result_table), the
#' results tibble, the assignment and the settings
#'
#' @return An HTML table, or a list when return_fit = TRUE.
#' @export
#'
#' @examples
#' closed_missing_data_sensitivity("Replace with Analytic Tibble", blinded = TRUE, delta_values = list(durometer = c(-6.4, 0, 6.4)))
closed_missing_data_sensitivity <- function(analytic, endpoints = default_measurement_endpoints(), delta_values = NULL,
                                            blinded = FALSE, assignment_map = NULL, seed = 20260922, control_arm = "Group A",
                                            model = c("repeated", "change"), model_interval = c("t", "z"),
                                            baseline_event = "injection_1", followup_event = "3_month", set = "set_1",
                                            min_valid = 1, conf_level = 0.95, return_fit = FALSE) {
  analytic <- if_needed_generate_example_data(
      analytic, example_constructs = c("enrolled", vapply(endpoints, function(ep) ep$readings_constructs[1], character(1))),
      example_types = c("Boolean", vapply(endpoints, function(ep) measurement_example_type(ep$fields, ep$value_field), character(1))))
  model <- match.arg(model)
  model_interval <- match.arg(model_interval)
  assignment <- resolve_treatment_assignment(analytic, blinded, assignment_map, seed, control_arm)
  results <- bind_rows(lapply(names(endpoints), function(name) {
    ep <- endpoints[[name]]
    vm <- measurement_visit_means(unpack_measurement_readings(analytic, ep$readings_constructs[1], ep$fields, ep$value_field), min_valid)
    run <- function(vm_in, analysis, assumption, imputed_n = 0L) {
      r <- location_change_fit(vm_in, assignment, ep$label, ep$unit, baseline_event, followup_event, set, model,
                               "student", FALSE, conf_level, model_interval = model_interval)
      tibble(endpoint = ep$label, analysis = analysis, assumption = assumption, included_n = r$model$n_participants,
             included_locations = r$model$n_locations, imputed_n = imputed_n, estimate = r$model$estimate,
             lower = r$model$lower, upper = r$model$upper, status = r$model$status)
    }
    primary <- run(vm, "Primary", paste0("all observed visit means; ", model, " mixed model (missing at random working assumption)"))
    ch <- measurement_visit_change(vm %>% filter(set == !!set), baseline_event, followup_event)
    vm_cc <- vm %>% semi_join(ch %>% filter(paired), by = c("study_id", "set", "position"))
    out <- bind_rows(primary, run(vm_cc, "Complete pairs", "locations with both baseline and follow-up means only"))
    deltas <- if (is.list(delta_values)) delta_values[[name]] else delta_values
    if (!is.null(deltas)) {
      pooled_change <- mean(ch$change, na.rm = TRUE)
      to_impute <- ch %>% filter(!is.na(baseline), is.na(followup))
      for (delta in deltas) {
        imputed <- to_impute %>%
          transmute(study_id, set, event = followup_event, position, n_total = 0L, n_valid = 0L, n_failed = 0L,
                    mean = baseline + pooled_change + delta, available = TRUE)
        out <- bind_rows(out, run(bind_rows(vm, imputed), paste0("Delta-adjusted imputation (delta = ", delta, ")"),
                                  paste0("missing follow-up = baseline + pooled observed change + ", delta,
                                         " (departure from missing at random)"), imputed_n = nrow(imputed)))
      }
    }
    out %>% mutate(difference_from_primary = estimate - primary$estimate)
  }))
  out <- results %>% transmute(
    Endpoint = endpoint, Analysis = analysis, Assumption = assumption,
    `Included participants / locations` = paste0(included_n, " / ", included_locations), `Imputed locations` = imputed_n,
    `Estimate (95% CI)` = fmt_estimate(estimate, lower, upper, 2),
    `Difference from primary` = fmt_number(difference_from_primary), Status = status)
  result_table <- kable(out, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    collapse_rows(columns = 1, valign = "top") %>%
    add_footnote(c(assignment_caption(assignment),
                   paste0("Mixed model re-fitted under each assumption (", mixed_interval_label(model_interval, conf_level),
                          "); delta-adjusted single imputation when delta values are supplied."),
                   "Missing at random is a working assumption of the primary mixed model; it is not established by a statistical test."),
                 notation = "number")
  if (!return_fit) return(result_table)
  list(result_table = result_table, results = results, assignment = assignment,
       settings = list(delta_values = delta_values, model = model, model_interval = model_interval, baseline_event = baseline_event,
                       followup_event = followup_event, set = set, min_valid = min_valid, conf_level = conf_level))
}

# ---- Closed availability and qualitative review ------------------------------------------------

#' Follow-up and Endpoint Availability Table by Treatment Arm
#'
#' @description
#' Closed version of endpoint_availability_table: per visit and endpoint, the counts
#' expected / visit completed / outcome available / expected but missing / not expected /
#' paired with baseline for each treatment_arm and overall.
#'
#' @inheritParams endpoint_availability_table
#' @param analytic analytic data set that must include study_id, enrolled, treatment_arm,
#' followup_data and the measurement and score constructs
#'
#' @param blinded when TRUE, ignores any real treatment_arm and uses the reproducible dummy assignment
#' built from the sorted enrolled IDs and seed (the same map every closed function builds)
#' @param seed seed for the dummy assignment
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_endpoint_availability_table("Replace with Analytic Tibble", blinded = TRUE)
closed_endpoint_availability_table <- function(analytic, measurements = default_measurement_endpoints(),
                                               score_families = default_score_families(),
                                               periods = c("1 Month" = "1_month", "2 Month" = "2_month", "3 Month" = "3_month"),
                                               followup_form = "Overall", promis_construct = "promis_data",
                                               blinded = FALSE, seed = 20260922) {
  analytic <- if_needed_generate_example_data(analytic, example_constructs = c("treatment_arm", availability_example_constructs(measurements, score_families, promis_construct)),
      example_types = c("TreatmentArm", availability_example_types(measurements, score_families, promis_construct)))
  confirm_stability_of_related_visual('endpoint_availability_table', 'd7da2ce7c6c0cc8b4208dd1c212b4c2d')
  if (blinded) analytic <- apply_treatment_assignment(analytic, dummy_assignment_map(analytic, seed = seed))
  arms <- closed_arm_levels(analytic)
  ids <- enrolled_study_ids(analytic)
  arm_of <- analytic %>% transmute(study_id = as.character(study_id), treatment_arm)
  fmt <- function(r) paste0(r$expected, " / ", r$visit_completed, " / ", r$outcome_available, " / ", r$outcome_missing, " / ",
                            r$not_expected, " / ", r$paired_with_baseline)
  rows_for <- function(arm) endpoint_availability_rows(analytic, ids[ids %in% arm_of$study_id[arm_of$treatment_arm %in% arm]],
                                                       measurements, score_families, periods, followup_form, promis_construct)
  a <- rows_for(arms[1])
  b <- rows_for(arms[2])
  tot <- endpoint_availability_rows(analytic, ids, measurements, score_families, periods, followup_form, promis_construct)
  out <- tibble(Visit = tot$period, Endpoint = tot$endpoint, A = fmt(a), B = fmt(b), Total = fmt(tot))
  kable(out, format = "html", align = "l",
        col.names = c("Visit", "Endpoint", paste0(arms[1], " (n = ", a$enrolled[1], ")"), paste0(arms[2], " (n = ", b$enrolled[1], ")"),
                      paste0("Overall (n = ", tot$enrolled[1], ")"))) %>%
    add_header_above(c(" " = 2, "expected / visit completed / outcome available / expected but missing / not expected / paired with baseline" = 3)) %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    collapse_rows(columns = 1, valign = "top")
}

#' Qualitative Review Summary Table by Treatment Arm
#'
#' @description
#' Closed version of qualitative_review_summary: reviewer findings per visit for each
#' treatment_arm.
#'
#' @inheritParams qualitative_review_summary
#' @param analytic analytic data set that must include study_id, enrolled, treatment_arm
#' and the review construct
#'
#' @param blinded when TRUE, ignores any real treatment_arm and uses the reproducible dummy assignment
#' built from the sorted enrolled IDs and seed (the same map every closed function builds)
#' @param seed seed for the dummy assignment
#' @return An HTML table.
#' @export
#'
#' @examples
#' closed_qualitative_review_summary("Replace with Analytic Tibble", blinded = TRUE)
closed_qualitative_review_summary <- function(analytic, review_construct = "appearance_data",
                                              fields = c("period", "visit", "assessment_date", "location", "image_reference",
                                                         "quality", "redness", "scaling", "other_findings", "reviewer"),
                                              features = c("redness", "scaling", "other_findings"),
                                              quality_field = "quality", visit_field = "visit",
                                               blinded = FALSE, seed = 20260922) {
  analytic <- if_needed_generate_example_data(analytic, example_constructs = c("enrolled", "treatment_arm", review_construct),
      example_types = c("Boolean", "TreatmentArm", review_example_type(fields, features, quality_field, visit_field)))
  confirm_stability_of_related_visual('qualitative_review_summary', '7b88c87cd6bca67376957dcbfcefcd4c')
  if (blinded) analytic <- apply_treatment_assignment(analytic, dummy_assignment_map(analytic, seed = seed))
  require_constructs(analytic, c("enrolled", review_construct), "closed_qualitative_review_summary")
  arms <- closed_arm_levels(analytic)
  with_arm <- analytic %>% mutate(study_id = as.character(study_id)) %>% filter(treatment_arm %in% arms)
  review <- qualitative_review_data(with_arm, review_construct, fields, features, quality_field, visit_field)
  long <- review$long %>% left_join(with_arm %>% transmute(study_id, treatment_arm), by = "study_id")
  grouped <- list(
    long = long,
    table = bind_rows(lapply(features, function(feature) {
      long %>% mutate(level = replace_na(.data[[feature]], "Not recorded")) %>%
        group_by(treatment_arm, across(all_of(visit_field)), level) %>%
        summarise(images = n(), participants = n_distinct(study_id), .groups = "drop") %>%
        mutate(feature = feature, .before = 1)
    })),
    totals = long %>% group_by(treatment_arm, across(all_of(visit_field))) %>%
      summarise(images_reviewed = n(), participants_reviewed = n_distinct(study_id),
                images_adequate = sum(.data[[quality_field]] %in% "Adequate"), .groups = "drop"))
  qualitative_review_table(grouped, visit_field, group_col = "treatment_arm",
                           footnotes = c("Reviewer findings per image, counted by visit and treatment arm; participants may contribute several locations."))
}


#' Wound bioburden at definitive closure by treatment group
#'
#' @description
#' Closed version of bioburden_culture_results(): the same rows for each
#' treatment arm, with a chi-square test (Fisher's exact test when any expected
#' count is under 5) comparing the proportion of positive cultures among tested
#' participants, and a second test comparing the number of organisms (1, 2, 3 or
#' more) among positive cultures. Built for the SEXTANT SAP (section 10.4).
#'
#' @param analytic analytic dataset with study_id, enrolled, treatment_arm,
#' dwc_culture_result, dwc_culture_num_organisms
#' @param pathogen_categories defaults to FALSE. TRUE adds rows for the pathogen
#' category of each positive culture (gram-positive only, gram-negative only, both,
#' not classified) and for any gram-positive and any gram-negative organism, with
#' tests by arm. Needs dwc_culture_any_gram_positive and dwc_culture_any_gram_negative
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' closed_bioburden_culture_results(analytic)
#' }
closed_bioburden_culture_results <- function(analytic, pathogen_categories = FALSE) {
  confirm_stability_of_related_visual('bioburden_culture_results', '66a6a2fcf57409a1697660941794fbf8')

  format_p <- function(p) {
    ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
  }
  bioburden_rows <- function(df) {
    n_org <- suppressWarnings(as.numeric(df$dwc_culture_num_organisms))
    pos <- df$dwc_culture_result == "Positive"
    tibble(
      label = c("Positive", "1 organism", "2 organisms", "3 or more organisms",
                "Negative", "Not tested", "Missing"),
      n = c(sum(pos, na.rm = TRUE),
            sum(pos & n_org == 1, na.rm = TRUE),
            sum(pos & n_org == 2, na.rm = TRUE),
            sum(pos & n_org >= 3, na.rm = TRUE),
            sum(df$dwc_culture_result == "Negative", na.rm = TRUE),
            sum(df$dwc_culture_result == "Not tested", na.rm = TRUE),
            sum(is.na(df$dwc_culture_result)))
    )
  }
  category_labels <- c("Gram-positive only", "Gram-negative only", "Gram-positive and gram-negative",
                       "Not classified")
  any_labels <- c("Any gram-positive organism", "Any gram-negative organism")
  pathogen_rows <- function(df) {
    tibble(
      label = c("Pathogen category of positive cultures", category_labels, any_labels),
      n = c(NA, vapply(category_labels, function(l) sum(df$pathogen_category %in% l), numeric(1)),
            sum(df$gram_positive %in% TRUE), sum(df$gram_negative %in% TRUE))
    )
  }
  arm_test <- function(tab) {
    if (any(dim(tab) < 2) || sum(tab) == 0) {
      list(p = NA_real_, mark = "")
    } else if (any(suppressWarnings(stats::chisq.test(tab, correct = FALSE)$expected) < 5)) {
      list(p = stats::fisher.test(tab)$p.value, mark = "*")
    } else {
      list(p = stats::chisq.test(tab, correct = FALSE)$p.value, mark = "")
    }
  }

  df <- analytic %>% filter(enrolled, !is.na(treatment_arm))
  arms <- sort(unique(as.character(df$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels among enrolled participants, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }

  if (pathogen_categories) {
    df <- df %>%
      mutate(gram_positive = as.logical(dwc_culture_any_gram_positive),
             gram_negative = as.logical(dwc_culture_any_gram_negative),
             pathogen_category = case_when(
               !(dwc_culture_result %in% "Positive") ~ NA_character_,
               gram_positive & gram_negative ~ "Gram-positive and gram-negative",
               gram_positive & !gram_negative ~ "Gram-positive only",
               !gram_positive & gram_negative ~ "Gram-negative only",
               TRUE ~ "Not classified"))
  }

  by_arm <- lapply(arms, function(a) {
    sub <- df %>% filter(treatment_arm == a)
    rows <- bioburden_rows(sub)
    if (pathogen_categories) rows <- bind_rows(rows, pathogen_rows(sub))
    rows %>% transmute(label, !!a := ifelse(is.na(n), "", format_count_percent(n, nrow(sub))))
  })
  merged <- Reduce(function(x, y) left_join(x, y, by = "label"), by_arm)

  tested <- df %>% filter(dwc_culture_result %in% c("Positive", "Negative"))
  pos_test <- arm_test(table(tested$treatment_arm, tested$dwc_culture_result))

  positive <- df %>%
    filter(dwc_culture_result == "Positive", !is.na(dwc_culture_num_organisms)) %>%
    mutate(n_org = ifelse(as.numeric(dwc_culture_num_organisms) >= 3, "3+", as.character(dwc_culture_num_organisms)))
  org_test <- arm_test(table(positive$treatment_arm, positive$n_org))

  category_test <- gp_test <- gn_test <- list(p = NA_real_, mark = "")
  pathogen_notes <- NULL
  if (pathogen_categories) {
    classified <- tested %>%
      mutate(pathogen_category = ifelse(dwc_culture_result == "Negative", "No growth", pathogen_category)) %>%
      filter(pathogen_category != "Not classified")
    category_test <- arm_test(table(classified$treatment_arm, classified$pathogen_category))
    gp_test <- arm_test(table(tested$treatment_arm, tested$gram_positive))
    gn_test <- arm_test(table(tested$treatment_arm, tested$gram_negative))
    pathogen_notes <- c("P-value for pathogen category: gram-positive only, gram-negative only, both, or no growth, among tested participants with a classified result.",
                        "P-values for any gram-positive and any gram-negative: that organism vs none, among tested participants with a known answer. A participant can count in both rows.")
  }

  out <- merged %>%
    mutate(`P-value` = case_when(
      label == "Positive" ~ paste0(format_p(pos_test$p), pos_test$mark),
      label == "1 organism" ~ paste0(format_p(org_test$p), org_test$mark),
      label == "Pathogen category of positive cultures" ~ paste0(format_p(category_test$p), category_test$mark),
      label == any_labels[1] ~ paste0(format_p(gp_test$p), gp_test$mark),
      label == any_labels[2] ~ paste0(format_p(gn_test$p), gn_test$mark),
      TRUE ~ ""
    )) %>%
    select(label, all_of(arms), `P-value`)
  colnames(out) <- c("Culture at Definitive Closure", rep("N (% Enrolled)", length(arms)), "P-value")

  header <- c(" " = 1, setNames(rep(1, length(arms)), arms), " " = 1)

  table <- kable(out, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_header_above(header) %>%
    add_indent(if (pathogen_categories) c(2:4, 9:12) else 2:4) %>%
    add_footnote(c("P-value for Positive: positive vs negative culture among tested participants.",
                   "P-value for organisms: number of organisms (1, 2, 3+) among positive cultures.",
                   pathogen_notes,
                   "Chi-square test; * marks Fisher's exact test, used when an expected count is under 5."),
                 notation = "number")
  return(table)
}


#' Adjusted odds of a positive culture at definitive closure
#'
#' @description
#' Logistic regression of a positive culture at definitive closure (among tested
#' enrolled participants: Positive vs Negative) on treatment arm plus the
#' baseline covariates that show imbalance by arm. The first arm label in sort
#' order is compared with the second (the reference). Covariates whose values
#' are all numbers enter as numbers, the rest as factors. Reports odds ratio,
#' 95% Wald confidence interval and p-value for each model term. Built for the
#' SEXTANT SAP (section 10.4).
#'
#' @param analytic analytic dataset with study_id, enrolled, treatment_arm,
#' dwc_culture_result and every covariate in adjust_for
#' @param adjust_for character vector of covariate constructs (default none)
#' @param outcome_construct defaults to NULL, a positive culture. Name of a Boolean
#' construct to model instead, among tested participants who have a value for it
#' @param outcome_label what outcome_construct measures, for the footnote
#' @param covariate_labels named character vector, construct = label, to name the
#' covariate terms (default none, which shows the model's own term names)
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' closed_bioburden_logit_table(analytic, adjust_for = c("tobacco_use", "iss"))
#' }
closed_bioburden_logit_table <- function(analytic, adjust_for = c(), outcome_construct = NULL,
                                         outcome_label = "a positive culture", covariate_labels = c()) {
  format_p <- function(p) {
    ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
  }

  missing_cols <- setdiff(adjust_for, names(analytic))
  if (length(missing_cols) > 0) {
    stop("covariates not in the analytic dataset: ", paste(missing_cols, collapse = ", "))
  }

  enrolled_df <- analytic %>% filter(enrolled, !is.na(treatment_arm))
  arms <- sort(unique(as.character(enrolled_df$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels among enrolled participants, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }

  df <- enrolled_df %>%
    filter(dwc_culture_result %in% c("Positive", "Negative")) %>%
    mutate(positive = as.integer(dwc_culture_result == "Positive"),
           arm = factor(treatment_arm, levels = rev(arms)))
  if (!is.null(outcome_construct)) {
    df <- df %>%
      mutate(positive = as.integer(as.logical(.data[[outcome_construct]]))) %>%
      filter(!is.na(positive))
  }

  for (cv in adjust_for) {
    num <- suppressWarnings(as.numeric(df[[cv]]))
    # A "Missing" level goes last so that it is never the reference
    value_levels <- sort(unique(as.character(df[[cv]])))
    value_levels <- c(setdiff(value_levels, "Missing"), intersect("Missing", value_levels))
    df[[cv]] <- if (all(is.na(num) == is.na(df[[cv]]))) num else factor(df[[cv]], levels = value_levels)
  }

  fml <- stats::as.formula(paste("positive ~ arm", paste(c("", adjust_for), collapse = " + ")))
  fit <- stats::glm(fml, data = df, family = stats::binomial())
  co <- summary(fit)$coefficients
  co <- co[rownames(co) != "(Intercept)", , drop = FALSE]

  est <- co[, "Estimate"]
  se <- co[, "Std. Error"]
  term <- rownames(co)
  term <- ifelse(term == paste0("arm", arms[1]), paste0(arms[1], " vs ", arms[2]), term)
  for (cv in intersect(adjust_for, names(covariate_labels))) {
    is_cv <- startsWith(term, cv)
    level <- substring(term[is_cv], nchar(cv) + 1)
    reference <- if (is.factor(df[[cv]])) paste0(" vs ", levels(df[[cv]])[1]) else ""
    term[is_cv] <- paste0(covariate_labels[[cv]], ifelse(level == "", "", paste0(": ", level, reference)))
  }
  fitted_rows <- stats::model.frame(fit)
  n_model <- nrow(fitted_rows)

  out <- tibble(
    Term = term,
    `Odds Ratio` = sprintf("%.2f", exp(est)),
    `95% CI` = sprintf("%.2f to %.2f", exp(est - 1.96 * se), exp(est + 1.96 * se)),
    `P-value` = format_p(co[, "Pr(>|z|)"])
  )

  table <- kable(out, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_footnote(c(if (is.null(outcome_construct))
                     sprintf("Logistic regression of a positive culture among %d tested enrolled participants (%d positive).",
                             n_model, sum(fitted_rows$positive)) else
                     sprintf("Logistic regression of %s among %d tested enrolled participants (%d with it).",
                             outcome_label, n_model, sum(fitted_rows$positive)),
                   if (length(adjust_for) == 0) "Not adjusted for any covariate." else
                     paste("Adjusted for:", paste(ifelse(adjust_for %in% names(covariate_labels),
                                                         covariate_labels[adjust_for], adjust_for), collapse = ", "))),
                 notation = "number")
  return(table)
}


#' Baseline covariates imbalanced by arm, for covariate adjustment
#'
#' @description
#' Picks the covariates a model should adjust for when a SAP says to adjust for
#' those that are imbalanced by treatment arm. The balance measure is the largest
#' absolute standardized mean difference (SMD) over a covariate's levels, with the
#' same formulas as closed_covariate_balance_smd. Covariates at or above
#' adjust_threshold are taken largest first until the model would have more than one
#' term, counting the arm, for every events_per_term participants in the smaller
#' outcome group; one that does not fit is skipped. Before that, a categorical
#' covariate missing for more than 5 percent of participants gets a "Missing" level,
#' and a continuous one is filled with its median. Never uses p-values.
#'
#' @param analytic analytic dataset with treatment_arm and every covariate, already
#' filtered to the participants the model will use
#' @param covariates list of list(construct, label, type), type "continuous" or
#' "categorical"
#' @param outcome logical vector, one per row of analytic, used only for the limit on
#' the number of terms
#' @param control_arm treatment_arm value of the control arm
#' @param adjust_threshold SMD at or above which a covariate is imbalanced (default 0.20)
#' @param events_per_term participants in the smaller outcome group needed per model
#' term (default 10)
#'
#' @return list: table (html, one row per covariate), selected (constructs to adjust
#' for), left_out (imbalanced constructs that did not fit), data (analytic with the
#' covariates prepared as described)
#' @export
#'
#' @examples
#' \dontrun{
#' closed_imbalanced_covariates(analytic, list(list(construct = "iss", label = "ISS", type = "continuous")),
#'                              outcome = analytic$dwc_culture_result == "Positive", control_arm = "SOC")
#' }
closed_imbalanced_covariates <- function(analytic, covariates, outcome, control_arm = "Group B",
                                         adjust_threshold = 0.20, events_per_term = 10) {
  constructs <- vapply(covariates, function(cov) cov$construct, character(1))
  missing_cols <- setdiff(constructs, names(analytic))
  if (length(missing_cols) > 0) {
    stop("covariates not in the analytic dataset: ", paste(missing_cols, collapse = ", "))
  }
  if (!control_arm %in% analytic$treatment_arm) {
    stop("control_arm \"", control_arm, "\" does not appear in treatment_arm")
  }
  treated <- analytic$treatment_arm != control_arm
  smd <- function(x) {
    m <- c(mean(x[treated %in% TRUE], na.rm = TRUE), mean(x[treated %in% FALSE], na.rm = TRUE))
    v <- if (all(x %in% c(0, 1, NA))) m * (1 - m) else
      c(stats::var(x[treated %in% TRUE], na.rm = TRUE), stats::var(x[treated %in% FALSE], na.rm = TRUE))
    pooled <- sqrt(sum(v) / 2)
    if (is.na(pooled) || pooled == 0) 0 else abs(m[1] - m[2]) / pooled
  }

  rows <- list()
  for (cov in covariates) {
    x <- as.character(analytic[[cov$construct]])
    n_missing <- sum(is.na(x))
    often_missing <- n_missing > 0.05 * length(x)
    if (cov$type == "continuous") {
      x <- suppressWarnings(as.numeric(x))
      size <- smd(x)
      terms <- 1
      if (often_missing) x[is.na(x)] <- stats::median(x, na.rm = TRUE)
    } else {
      if (often_missing) x[is.na(x)] <- "Missing"
      levels_found <- sort(unique(stats::na.omit(x)))
      size <- if (length(levels_found) < 2) 0 else
        max(vapply(levels_found, function(l) smd(as.numeric(x == l)), numeric(1)))
      terms <- max(length(levels_found) - 1, 0)
    }
    analytic[[cov$construct]] <- x
    rows[[length(rows) + 1]] <- tibble(construct = cov$construct, label = cov$label, smd = size, terms = terms,
                                       n_missing = n_missing)
  }

  ranked <- bind_rows(rows) %>% arrange(desc(smd))
  room <- floor(min(sum(outcome %in% TRUE), sum(outcome %in% FALSE)) / events_per_term) - 1
  selected <- c()
  for (i in which(ranked$smd >= adjust_threshold & ranked$terms > 0)) {
    if (ranked$terms[i] <= room) {
      selected <- c(selected, ranked$construct[i])
      room <- room - ranked$terms[i]
    }
  }
  left_out <- setdiff(ranked$construct[ranked$smd >= adjust_threshold], selected)

  table <- ranked %>%
    transmute(Covariate = label, `Largest SMD` = sprintf("%.2f", smd), Missing = n_missing,
              `Used to Adjust` = case_when(construct %in% selected ~ "Yes",
                                           construct %in% left_out ~ "No: too few outcomes",
                                           TRUE ~ "No: balanced")) %>%
    kable(format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left")

  list(table = table, selected = selected, left_out = left_out, data = analytic)
}


#' Treatment effect within subgroups with interaction tests
#'
#' @description
#' For each subgroup level: events and participants by arm, the Kaplan-Meier
#' probability of the event by outcome_length in each arm, their difference with a 95
#' percent CI, and the Bayesian Cox hazard ratio with its 95 percent credible interval
#' and Pr(HR < 1), using the methods of closed_survival_analysis_kaplan_meier and
#' closed_bayes_cox_supportive. For each two-level subgroup: the ratio of the two hazard
#' ratios (first level over second) from the two posteriors, and the p-value of a
#' likelihood ratio test for arm by subgroup interaction in a Cox model stratified by
#' subgroup. Events on day 0 are left out. Participants whose value is in no level are
#' left out of that subgroup and counted in a footnote.
#'
#' @param analytic analytic dataset with study_id, enrolled, treatment_arm, the outcome
#' constructs and every subgroup construct
#' @param subgroups named list, label = list(construct = "name", levels = list("Level
#' label" = c("value", "value"), ...))
#' @param type_construct outcome type column name ("event" or "check")
#' @param days_construct outcome day column name
#' @param outcome_length follow-up horizon in days
#' @param control_arm treatment_arm value of the control arm
#' @param arm_labels c("0" = control label, "1" = treatment label)
#' @param treatment_prior_sd prior standard deviation of the log hazard ratio in each level
#' @param min_events fewest events in a level for its estimates to be shown (default 5)
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' closed_subgroup_interaction_table(analytic,
#'   subgroups = list("Smoking" = list(construct = "tobacco_use",
#'     levels = list("Current" = "Current", "Not current" = c("Former", "Never")))),
#'   type_construct = "deep_ssi_primary_type", days_construct = "deep_ssi_primary_days",
#'   outcome_length = 182, control_arm = "SOC", arm_labels = c("0" = "SOC", "1" = "SEXTANT"))
#' }
closed_subgroup_interaction_table <- function(analytic, subgroups, type_construct, days_construct, outcome_length,
                                              control_arm = "Group B", arm_labels = c(`0` = "Control", `1` = "Treatment"),
                                              treatment_prior_sd = 1, min_events = 5) {
  format_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
  not_shown <- "Not estimable"

  base <- analytic %>%
    filter(enrolled, !is.na(treatment_arm)) %>%
    mutate(trt = as.integer(treatment_arm != control_arm),
           days = suppressWarnings(as.numeric(.data[[days_construct]])),
           event = case_when(.data[[type_construct]] == "event" ~ 1, .data[[type_construct]] == "check" ~ 0),
           entry_day_one = "1") %>%
    filter(!is.na(days), !is.na(event), !(event == 1 & days == 0))
  if (length(unique(base$trt)) != 2) stop("expected exactly two treatment arms, one of them control_arm")

  level_row <- function(df, level) {
    counts <- vapply(1:0, function(a) sprintf("%d / %d", sum(df$event[df$trt == a]), sum(df$trt == a)), character(1))
    row <- tibble(level = level, n1 = counts[1], n0 = counts[2], km1 = not_shown, km0 = not_shown, diff = not_shown,
                  hr = not_shown, pr = "")
    fit <- NULL
    if (sum(df$event) >= min_events && length(unique(df$trt)) == 2) {
      km <- summary(survfit(Surv(days, event) ~ trt, data = df, conf.type = "log-log"), times = outcome_length, extend = TRUE)
      risk <- 1 - km$surv
      gap <- risk[2] - risk[1]
      half <- stats::qnorm(0.975) * sqrt(sum(km$std.err^2))
      row$km1 <- sprintf("%.1f", 100 * risk[2])
      row$km0 <- sprintf("%.1f", 100 * risk[1])
      row$diff <- if (is.finite(half)) sprintf("%.1f (%.1f, %.1f)", 100 * gap, 100 * (gap - half), 100 * (gap + half)) else sprintf("%.1f", 100 * gap)
      # Only the model's own sparse-data stops count as not estimable; any other error stops the report
      fit <- tryCatch(
        closed_bayes_cox_supportive(df %>% select(-days, -event, -trt), type_construct = type_construct, days_construct = days_construct,
                                    outcome_length = outcome_length, entry_construct = "entry_day_one",
                                    control_arm = control_arm, treatment_prior_sd = treatment_prior_sd,
                                    grid_step = 0.005, return_fit = TRUE, arm_labels = arm_labels),
        error = function(e) {
          if (!grepl("grid gate failed|no events|one-arm risk set", conditionMessage(e))) stop(e)
          NULL
        })
      if (!is.null(fit)) {
        est <- fit$posterior$hazard_ratio
        below <- sum(fit$posterior$weights[fit$posterior$grid < -1e-9]) +
          sum(fit$posterior$weights[abs(fit$posterior$grid) <= 1e-9]) / 2
        row$hr <- sprintf("%.2f (%.2f, %.2f)", est["median"], est["lower"], est["upper"])
        row$pr <- if (below > 0.999) ">0.999" else if (below < 0.001) "<0.001" else sprintf("%.3f", below)
      }
    }
    list(row = row, fit = fit)
  }

  rows <- list(); index <- c(); left_out <- c()
  for (name in names(subgroups)) {
    spec <- subgroups[[name]]
    value <- as.character(base[[spec$construct]])
    level_of <- rep(NA_character_, nrow(base))
    for (l in names(spec$levels)) level_of[value %in% spec$levels[[l]]] <- l
    df <- base %>% mutate(sg = level_of) %>% filter(!is.na(sg))
    left_out <- c(left_out, sprintf("%s: %d", name, nrow(base) - nrow(df)))

    results <- lapply(names(spec$levels), function(l) level_row(df %>% filter(sg == l), l))
    p <- NA_real_
    estimable <- all(vapply(results, function(r) !is.null(r$fit), logical(1)))
    if (estimable) {
      df$sg <- factor(df$sg, levels = names(spec$levels))
      common <- coxph(Surv(days, event) ~ trt + strata(sg), data = df)
      separate <- suppressWarnings(coxph(Surv(days, event) ~ trt:sg + strata(sg), data = df))
      p <- stats::pchisq(2 * (separate$loglik[2] - common$loglik[2]), df = length(spec$levels) - 1, lower.tail = FALSE)
    }
    interaction <- tibble(level = "Interaction", n1 = "", n0 = "", km1 = "", km0 = "", diff = "", hr = "", pr = "",
                          p = if (is.na(p)) not_shown else format_p(p))
    if (estimable && length(results) == 2) {
      # The log ratio of hazard ratios is a difference of two independent grid posteriors
      a <- results[[1]]$fit$posterior; b <- results[[2]]$fit$posterior
      weights <- pmax(stats::convolve(a$weights, b$weights, type = "open"), 0)
      grid <- seq(a$grid[1] - b$grid[length(b$grid)], by = a$grid[2] - a$grid[1], length.out = length(weights))
      cdf <- cumsum(weights) / sum(weights)
      q <- exp(vapply(c(0.5, 0.025, 0.975), function(pr) grid[which(cdf >= pr)[1]], numeric(1)))
      interaction$level <- sprintf("Interaction (ratio of hazard ratios, %s / %s)", results[[1]]$row$level, results[[2]]$row$level)
      interaction$hr <- sprintf("%.2f (%.2f, %.2f)", q[1], q[2], q[3])
    }
    block <- bind_rows(lapply(results, function(r) r$row %>% mutate(p = "")), interaction)
    rows[[length(rows) + 1]] <- block
    index <- c(index, stats::setNames(nrow(block), name))
  }

  out <- bind_rows(rows)
  colnames(out) <- c(" ", paste(arm_labels[["1"]], "(events / n)"), paste(arm_labels[["0"]], "(events / n)"),
                     paste(arm_labels[["1"]], "(%)"), paste(arm_labels[["0"]], "(%)"), "Difference (95% CI)",
                     "Hazard Ratio (95% CrI)", "Pr(HR < 1)", "Interaction P-value")
  kable(out, format = "html", align = "l") %>%
    pack_rows(index = index, label_row_css = "text-align:left") %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_footnote(c(sprintf("Percentages are Kaplan-Meier probabilities of the event by day %d.", outcome_length),
                   sprintf("Not estimable: fewer than %d events in the level, or too few to fit the model.", min_events),
                   paste0("Participants in no level, left out: ", paste(left_out, collapse = "; "), ".")),
                 notation = "number")
}


#' Non-inferiority of a binary safety outcome
#'
#' @description
#' Proportion of enrolled participants with the safety event in each arm, the
#' difference (first arm in sort order minus second), its two-sided 95% Wald
#' confidence interval, and a one-tailed p-value for the null hypothesis of
#' inferiority (difference >= margin). The first arm is non-inferior when the
#' upper confidence limit is at or below the margin. Participants with a missing
#' outcome are left out and counted in a footnote. Pass a filtered dataset for a
#' per-protocol sensitivity analysis. Built for the SEXTANT SAP (sections 10.5
#' and 10.7).
#'
#' @param analytic analytic dataset with study_id, enrolled, treatment_arm and
#' outcome_construct
#' @param outcome_construct Boolean construct, TRUE when the safety event occurred
#' @param margin non-inferiority margin on the risk-difference scale (default 0.10)
#' @param population_label text for the footnote naming the population
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' closed_safety_noninferiority_table(analytic, "abx_related_sae", margin = 0.10)
#' }
closed_safety_noninferiority_table <- function(analytic, outcome_construct, margin = 0.10,
                                               population_label = "Intent-to-treat") {
  format_p <- function(p) {
    ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
  }

  if (!(outcome_construct %in% names(analytic))) {
    stop("outcome construct not in the analytic dataset: ", outcome_construct)
  }

  df <- analytic %>%
    filter(enrolled, !is.na(treatment_arm)) %>%
    mutate(event = as.logical(.data[[outcome_construct]]))
  arms <- sort(unique(as.character(df$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels among enrolled participants, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }
  n_missing <- sum(is.na(df$event))
  df <- df %>% filter(!is.na(event))

  a <- df %>% filter(treatment_arm == arms[1])
  b <- df %>% filter(treatment_arm == arms[2])
  p1 <- mean(a$event)
  p2 <- mean(b$event)
  diff <- p1 - p2
  se <- sqrt(p1 * (1 - p1) / nrow(a) + p2 * (1 - p2) / nrow(b))
  lo <- diff - 1.96 * se
  hi <- diff + 1.96 * se
  p_inferior <- if (se > 0) stats::pnorm((diff - margin) / se) else NA_real_

  out <- tibble(
    Measure = c(paste0(arms[1], ": events / N (%)"), paste0(arms[2], ": events / N (%)"),
                paste0("Difference (", arms[1], " - ", arms[2], ")"), "Two-sided 95% CI",
                "Non-inferiority margin", "Upper CI limit <= margin",
                "One-tailed p-value (H0: inferior)"),
    Value = c(paste0(sum(a$event), " / ", nrow(a), " (", sprintf("%.1f%%", 100 * p1), ")"),
              paste0(sum(b$event), " / ", nrow(b), " (", sprintf("%.1f%%", 100 * p2), ")"),
              sprintf("%.1f%%", 100 * diff),
              sprintf("%.1f%% to %.1f%%", 100 * lo, 100 * hi),
              sprintf("%.1f%%", 100 * margin),
              ifelse(hi <= margin, "Yes", "No"),
              format_p(p_inferior))
  )

  table <- kable(out, format = "html", align = "l") %>%
    kable_styling("striped", full_width = FALSE, position = "left") %>%
    add_footnote(c(paste0(population_label, " population, enrolled participants. Outcome: ", outcome_construct, "."),
                   paste0(n_missing, " participant(s) with a missing outcome are not included."),
                   "Wald interval for the difference in proportions; one-tailed z-test of difference >= margin."),
                 notation = "number")
  return(table)
}

#' Closed Patient Outcomes Score Table
#'
#' @description
#' Closed (by treatment arm) version of patient_outcomes_score_table. For DASH, BPI Pain Interference,
#' BPI Pain Severity and PSQ-18 Overall it shows the mean (SD) per arm at 4 Week, 3 Month, 6 Month and
#' 12 Month, plus the difference in means (first arm minus second arm) with a 95% confidence interval.
#'
#' The confidence interval is a Welch two-sample t interval (unequal variances), the same interval
#' t.test(first_arm, second_arm)$conf.int gives, computed with base R. It is left blank when either
#' arm has fewer than 2 scores at that event.
#'
#' The PEG arm is shown first. With only one arm in the data, the missing arm's column and the
#' difference column are filled with ".".
#'
#' Column headers show the number of enrolled patients in each arm. Each measure's header shows, per arm,
#' the number of enrolled patients with at least one score for that measure.
#'
#' @param analytic This is the analytic data set
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' closed_patient_outcomes_score_table(analytic)
#' }
closed_patient_outcomes_score_table <- function(analytic){
  confirm_stability_of_related_visual('patient_outcomes_score_table', '3ac4e582c3ed6a5dcd7fa0710c72407d')
  
  # The two arm labels come from treatment_arm. With only one arm, a fake arm is added
  # and its column is filled with "." at the end. The PEG arm is moved to the first column.
  arm_info <- closed_arms_with_fake(analytic$treatment_arm)
  arms <- arm_info$arms
  fake_arm_added <- arm_info$fake_arm_added
  fake_arm <- arm_info$fake_arm
  arms <- c(arms[str_detect(arms, "PEG")], arms[!str_detect(arms, "PEG")])
  
  event_levels <- c("4 Week", "3 Month", "6 Month", "12 Month")
  measure_levels <- c("DASH", "BPI - Pain Interference", "BPI - Pain Severity", "PSQ-18")
  
  enrolled <- analytic %>%
    filter(enrolled %in% TRUE)
  
  arm_ids <- enrolled %>%
    select(study_id, treatment_arm)
  
  #mode "none" returns the unzipped long file so we can tie it to an arm and run the analysis
  dash_raw <- generic_long_file_unzip(analytic, construct = "dash_scores", column_names = c("event", "value"),
                                      group_col = "event", target_col = "value", mode = "none") %>%
    mutate(measure = "DASH")
  
  #every bpi answer carries a copy of its score, so one answer per type is kept to count each score once
  interference_raw <- generic_long_file_unzip(analytic, construct = "bpi_scores", column_names = c("event", "type", "name", "response", "value"),
                                              group_col = "event", target_col = "value", mode = "none",
                                              filter_cols = c(type = "Interference", name = "General activity")) %>%
    mutate(measure = "BPI - Pain Interference")
  
  severity_raw <- generic_long_file_unzip(analytic, construct = "bpi_scores", column_names = c("event", "type", "name", "response", "value"),
                                          group_col = "event", target_col = "value", mode = "none",
                                          filter_cols = c(type = "Severity", name = "Worst pain")) %>%
    mutate(measure = "BPI - Pain Severity")
  
  psq_raw <- generic_long_file_unzip(analytic, construct = "psq_scores", column_names = c("event", "score", "value"),
                                     group_col = "event", target_col = "value", mode = "none",
                                     filter_cols = c(score = "Overall")) %>%
    mutate(measure = "PSQ-18")
  
  #one row per enrolled patient, measure and event with a numeric score and the patient's arm
  scores <- bind_rows(dash_raw, interference_raw, severity_raw, psq_raw) %>%
    select(study_id, measure, event, value) %>%
    inner_join(arm_ids, by = "study_id") %>%
    filter(event %in% event_levels & treatment_arm %in% arms) %>%
    mutate(value = suppressWarnings(as.numeric(value))) %>%
    filter(!is.na(value))
  
  #mean (SD) per measure, event and arm, one column per arm
  mean_df <- scores %>%
    group_by(measure, event, treatment_arm) %>%
    summarize(value = format_mean_sd(value), .groups = "drop") %>%
    pivot_wider(names_from = treatment_arm, values_from = value)
  
  #an arm without any scores (or the fake arm) gets no column from pivot_wider
  if(!arms[1] %in% colnames(mean_df)){
    mean_df <- mean_df %>%
      mutate(!!arms[1] := NA_character_)
  }
  if(!arms[2] %in% colnames(mean_df)){
    mean_df <- mean_df %>%
      mutate(!!arms[2] := NA_character_)
  }
  
  #difference in means (first arm minus second arm) with a Welch 95% CI, the same interval t.test() gives
  arm_stats <- scores %>%
    group_by(measure, event, treatment_arm) %>%
    summarize(n_arm = n(), mean_arm = mean(value), sd_arm = sd(value), .groups = "drop")
  
  a_stats <- arm_stats %>%
    filter(treatment_arm == arms[1]) %>%
    select(measure, event, n_a = n_arm, mean_a = mean_arm, sd_a = sd_arm)
  
  b_stats <- arm_stats %>%
    filter(treatment_arm == arms[2]) %>%
    select(measure, event, n_b = n_arm, mean_b = mean_arm, sd_b = sd_arm)
  
  diff_df <- inner_join(a_stats, b_stats, by = c("measure", "event")) %>%
    filter(n_a >= 2 & n_b >= 2) %>%
    mutate(se = sqrt(sd_a^2 / n_a + sd_b^2 / n_b)) %>%
    filter(se > 0) %>%
    mutate(welch_df = se^4 / ((sd_a^2 / n_a)^2 / (n_a - 1) + (sd_b^2 / n_b)^2 / (n_b - 1))) %>%
    mutate(diff = mean_a - mean_b) %>%
    mutate(lower = diff - qt(0.975, welch_df) * se) %>%
    mutate(upper = diff + qt(0.975, welch_df) * se) %>%
    mutate(difference = paste0(trimws(format(round(diff, 1), nsmall = 1)), ' (',
                               trimws(format(round(lower, 1), nsmall = 1)), ', ',
                               trimws(format(round(upper, 1), nsmall = 1)), ')')) %>%
    select(measure, event, difference)
  
  #every measure gets all four events, blank where no one has a score
  table_df <- mean_df %>%
    left_join(diff_df, by = c("measure", "event")) %>%
    select(measure, event, all_of(arms), difference) %>%
    complete(measure = measure_levels, event = event_levels) %>%
    mutate(across(c(all_of(arms), difference), ~ replace_na(.x, ""))) %>%
    arrange(factor(measure, levels = measure_levels), factor(event, levels = event_levels))
  
  if (fake_arm_added) {
    table_df[[fake_arm]] <- "."
    table_df$difference <- "."
  }
  
  #column n is enrolled patients per arm, measure n is enrolled patients in the arm with at least one of its scores
  a_enrolled <- enrolled %>%
    filter(treatment_arm == arms[1])
  
  b_enrolled <- enrolled %>%
    filter(treatment_arm == arms[2])
  
  measure_n_a <- c(
    sum(!is.na(a_enrolled$dash_scores)),
    sum(str_detect(a_enrolled$bpi_scores, "Interference"), na.rm = TRUE),
    sum(str_detect(a_enrolled$bpi_scores, "Severity"), na.rm = TRUE),
    sum(str_detect(a_enrolled$psq_scores, "Overall"), na.rm = TRUE)
  )
  
  measure_n_b <- c(
    sum(!is.na(b_enrolled$dash_scores)),
    sum(str_detect(b_enrolled$bpi_scores, "Interference"), na.rm = TRUE),
    sum(str_detect(b_enrolled$bpi_scores, "Severity"), na.rm = TRUE),
    sum(str_detect(b_enrolled$psq_scores, "Overall"), na.rm = TRUE)
  )
  
  #each measure is always four rows, one per event
  index_vec <- c(4, 4, 4, 4)
  names(index_vec) <- paste0(measure_levels, ' (', arms[1], '=', measure_n_a, ', ', arms[2], '=', measure_n_b, '), mean (SD)')
  
  header_names <- c('',
                    paste0(arms[1], '<br>(n=', nrow(a_enrolled), ')'),
                    paste0(arms[2], '<br>(n=', nrow(b_enrolled), ')'),
                    'Difference<br>(95% CI)')
  
  vis <- table_df %>%
    select(event, all_of(arms), difference) %>%
    kable(format="html", escape = FALSE, align=c('l', 'r', 'r', 'r'), col.names = header_names,
          table.attr = "style='width:100% !important;'") %>%
    add_indent(c(seq(nrow(table_df)))) %>%
    row_spec(c(1, 5, 9, 13), extra_css = "border-top: 1px solid") %>%
    pack_rows(index = index_vec, label_row_css = "text-align:left", escape = FALSE) %>%
    kable_styling("striped", full_width = T, position="left")
  
  return(vis)
}


#' Closed Generic Long File Unzip
#'
#' @description
#' Closed (by treatment arm) version of generic_long_file_unzip. It renders the same table as the open function,
#' with one set of columns per treatment arm. The numbers come from the open generic_long_file_unzip, run once per
#' arm on only that arm's patients with return_df = TRUE, so every count, percent, mean, Missing row and denominator
#' is calculated within the arm by the exact same code the open function uses.
#'
#' Rows are in the order the open function gives both arms together. A value only one arm reported shows "0 (0%)"
#' for the other arm, and a mean row an arm has no scores for is blank.
#'
#' Section headers show the n for each arm, counted the same way as the open function. Column headers show the
#' number of enrolled patients in each arm. With two target columns, each arm gets both columns under its name.
#'
#' With only one arm in the data, the missing arm's columns are filled with ".". Patients with no treatment_arm are
#' left out. Only the n_percent, n_percent_of, mean_sd and mean_range modes can be rendered.
#'
#' @param analytic This is the analytic data set
#' @param construct Name of the zipped long file column in analytic
#' @param column_names Names of the columns inside the long file, in order
#' @param group_col One or two columns to group by (sections, then items within them)
#' @param target_col One or two columns to calculate on
#' @param column_sep Separator between columns in the long file
#' @param row_sep Separator between rows in the long file
#' @param mode "n_percent", "n_percent_of : 'value', 'value'", "mean_sd" or "mean_range"
#' @param filter_cols Named list of columns and the values to keep
#' @param group_levels Values of the first group column to keep, in display order
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' closed_generic_long_file_unzip(analytic, construct = "dash_scores", column_names = c("event", "value"),
#'                                group_col = "event", target_col = "value", mode = "mean_sd",
#'                                group_levels = c("4 Week", "3 Month", "6 Month", "12 Month"))
#' }
closed_generic_long_file_unzip <- function(analytic, construct, column_names, group_col, target_col, 
                                           column_sep = "┘", row_sep = "¶", mode = "n_percent", filter_cols = NULL, group_levels = NULL){
  confirm_stability_of_related_visual('generic_long_file_unzip', '0b9876dcc85ca541d14da444d465323b')
  
  #only the summary modes have a table to render, n_percent_of has its values after it so starts_with catches it
  if(!(str_starts(mode, "n_percent") | mode %in% c("mean_range", "mean_sd"))){
    stop("closed_generic_long_file_unzip only renders the n_percent, n_percent_of, mean_sd and mean_range modes")
  }
  
  arm_info <- closed_arms_with_fake(analytic$treatment_arm)
  arms <- arm_info$arms
  fake_arm_added <- arm_info$fake_arm_added
  fake_arm <- arm_info$fake_arm
  
  #the fake arm has no patients, so the open function only runs on the real arms
  if(fake_arm_added){
    real_arms <- arms[arms != fake_arm]
  } else {
    real_arms <- arms
  }
  
  #the mean row's column name in the open function's df, n_percent modes have no mean row
  if(mode == "mean_sd"){
    mean_label <- "Mean (SD)"
  } else if(mode == "mean_range"){
    mean_label <- "Mean (range)"
  } else {
    mean_label <- ""
  }
  
  #raw rows of enrolled patients in the real arms, unzipped and filtered by the open function
  enrolled_ids <- analytic %>%
    filter(enrolled %in% TRUE) %>%
    distinct(study_id)
  
  arm_ids <- analytic %>%
    filter(treatment_arm %in% real_arms) %>%
    select(study_id, treatment_arm)
  
  unzipped <- generic_long_file_unzip(analytic, construct = construct, column_names = column_names,
                                      group_col = group_col, target_col = target_col,
                                      column_sep = column_sep, row_sep = row_sep, mode = "none",
                                      filter_cols = filter_cols, group_levels = group_levels) %>%
    semi_join(enrolled_ids, by = "study_id") %>%
    inner_join(arm_ids, by = "study_id")
  
  #the open function errors on an arm with no rows left after its filters, so those arms are skipped and shown blank
  if(length(group_col) == 2){
    arm_rows <- unzipped %>%
      filter(!is.na(.data[[group_col[1]]]) & !is.na(.data[[group_col[2]]]))
  } else {
    arm_rows <- unzipped %>%
      filter(!is.na(.data[[group_col[1]]]))
  }
  
  if(!is.null(group_levels)){
    arm_rows <- arm_rows %>%
      filter(.data[[group_col[1]]] %in% group_levels)
  }
  
  data_arms <- real_arms[real_arms %in% arm_rows$treatment_arm]
  empty_arms <- real_arms[!real_arms %in% data_arms]
  
  if(length(data_arms) == 0){
    stop(paste0("No enrolled patients in either arm have rows for ", construct, " after filtering"))
  }
  
  #the open function runs on the arms with data together for the row order, then on each arm alone for that arm's numbers
  run_names <- c(".all_arms", data_arms)
  long_results <- list()
  for(run_name in run_names){
    if(run_name == ".all_arms"){
      run_analytic <- analytic %>%
        filter(treatment_arm %in% data_arms)
    } else {
      run_analytic <- analytic %>%
        filter(treatment_arm %in% run_name)
    }
    
    open_df <- generic_long_file_unzip(run_analytic, construct = construct, column_names = column_names,
                                       group_col = group_col, target_col = target_col,
                                       column_sep = column_sep, row_sep = row_sep, mode = mode,
                                       return_df = TRUE, filter_cols = filter_cols, group_levels = group_levels)
    
    #return_df drops item with one group column and compare with one target, so they are put back to handle every case the same way
    if(length(group_col) == 2){
      open_df <- open_df %>%
        rename(item = all_of(group_col[2]))
    } else {
      open_df <- open_df %>%
        mutate(item = paste(target_col, collapse = " / "))
    }
    
    if(length(target_col) == 1){
      open_df <- open_df %>%
        mutate(compare = target_col)
    }
    
    #one row per section, item, compare and value label, like the open function's result before it renders
    long_results[[run_name]] <- open_df %>%
      rename(section = all_of(group_col[1])) %>%
      pivot_longer(-c(section, item, compare), names_to = "temp", values_to = "value") %>%
      mutate(treatment_arm = run_name)
  }
  
  #every row either arm can have, in the open function's order
  rows <- long_results[[".all_arms"]] %>%
    mutate(row_order = row_number()) %>%
    distinct(section, item, temp, .keep_all = TRUE) %>%
    select(section, item, temp, row_order)
  
  #one column per arm and target
  arm_values <- bind_rows(long_results[data_arms]) %>%
    pivot_wider(id_cols = c(section, item, temp), names_from = c(treatment_arm, compare), values_from = value, names_sep = "___")
  
  value_cols <- c()
  for(arm in arms){
    value_cols <- c(value_cols, paste0(arm, "___", target_col))
  }
  
  result <- rows %>%
    left_join(arm_values, by = c("section", "item", "temp"))
  
  #the fake arm and empty arms get no column from pivot_wider
  for(value_col in value_cols){
    if(!value_col %in% colnames(result)){
      result <- result %>%
        mutate(!!value_col := NA_character_)
    }
  }
  
  #a row only the other arm has is a blank mean or a 0 count for this arm, same as the open function's complete
  result <- result %>%
    mutate(mean_row = temp == mean_label) %>%
    mutate(across(all_of(value_cols), ~ case_when(!is.na(.x) ~ .x, mean_row ~ "", TRUE ~ "0 (0%)"))) %>%
    mutate(sub = if(mean_label == "") length(group_col) == 2 else !mean_row) %>%
    mutate(temp = if_else(mean_row, item, temp))
  
  #an arm with no rows at all has nothing to count, so its columns are blank
  for(arm in empty_arms){
    result <- result %>%
      mutate(across(all_of(paste0(arm, "___", target_col)), ~ ""))
  }
  
  if(fake_arm_added){
    result <- result %>%
      mutate(across(all_of(paste0(fake_arm, "___", target_col)), ~ "."))
  }
  
  #n_percent with two group columns gets a label row for each item above its values, like the open function
  if(mean_label == "" & length(group_col) == 2){
    item_rows <- result %>%
      group_by(section, item) %>%
      summarize(row_order = min(row_order) - 0.5, .groups = "drop") %>%
      mutate(temp = item, sub = FALSE)
    
    for(value_col in value_cols){
      item_rows <- item_rows %>%
        mutate(!!value_col := "")
    }
    
    result <- bind_rows(result, item_rows)
  }
  
  result <- result %>%
    arrange(row_order)
  
  #section n per arm, counted the same way as the open function: patients with two group columns, readings with one
  if(length(group_col) == 2){
    totals <- unzipped %>%
      select(study_id, treatment_arm, section = all_of(group_col[1]), item = all_of(group_col[2])) %>%
      filter(!is.na(section) & !is.na(item)) %>%
      group_by(treatment_arm, section) %>%
      summarize(total = n_distinct(study_id), .groups = "drop")
  } else {
    totals <- unzipped %>%
      select(study_id, treatment_arm, section = all_of(group_col[1]), all_of(target_col)) %>%
      pivot_longer(all_of(target_col), names_to = "compare", values_to = "target") %>%
      filter(!is.na(section)) %>%
      count(treatment_arm, section, name = "total")
  }
  
  a_totals <- totals %>%
    filter(treatment_arm == arms[1])
  
  b_totals <- totals %>%
    filter(treatment_arm == arms[2])
  
  section_order <- unique(result$section)
  n_a <- replace_na(a_totals$total[match(section_order, a_totals$section)], 0)
  n_b <- replace_na(b_totals$total[match(section_order, b_totals$section)], 0)
  
  group_counts <- result %>%
    mutate(section = factor(section, levels = section_order)) %>%
    count(section)
  
  index_vec <- group_counts$n
  names(index_vec) <- paste0(section_order, ' (', arms[1], '=', n_a, ', ', arms[2], '=', n_b, ')')
  
  border_rows <- if(length(index_vec) > 1) c(1, cumsum(index_vec[1:(length(index_vec)-1)]) + 1) else c(1)
  sub_rows <- which(result$sub)
  
  #column n is enrolled patients per arm, with two targets each arm's name sits above its two columns
  arm_n <- c(sum(analytic$enrolled %in% TRUE & analytic$treatment_arm %in% arms[1]),
             sum(analytic$enrolled %in% TRUE & analytic$treatment_arm %in% arms[2]))
  
  if(length(target_col) == 2){
    header_names <- c('', target_col, target_col)
    header_above <- c(1, 2, 2)
    names(header_above) <- c(' ', paste0(arms, ' (n=', arm_n, ')'))
  } else {
    header_names <- c('', paste0(arms, '<br>(n=', arm_n, ')'))
  }
  
  vis <- result %>%
    select(temp, all_of(value_cols)) %>%
    kable(format="html", escape = FALSE, align=c('l', rep('r', length(value_cols))), col.names = header_names,
          table.attr = "style='width:100% !important;'") %>%
    { if(length(target_col) == 2) add_header_above(., header_above) else . } %>%
    add_indent(c(seq(nrow(result)))) %>%
    { if(length(sub_rows) > 0) add_indent(., sub_rows) else . } %>%
    row_spec(border_rows, extra_css = "border-top: 1px solid") %>%
    pack_rows(index = index_vec, label_row_css = "text-align:left", escape = FALSE) %>%
    kable_styling("striped", full_width = T, position="left")
  
  return(vis)
}
