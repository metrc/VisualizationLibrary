#' Consort Diagram: publication
#'
#' @description 
#' The closed version of consort_diagram_wb_publication, breaking down study cancellations by treatment_arm.
#' 
#' This consort diagram was made for the Weight Bearing study, and so is unlikely to work for yours.
#' 
#' @param analytic analytic data set that must include 
#' study_id, screened, ineligible, ineligibility_reasons, refused, constraint_other, constraint_other_txt, consented, 
#' discontinued_pre_randomization, injury_type, randomized, 
#' late_ineligible, per_protocol_sample, enrolled, consent_date, death_date, withdraw_date,
#' preinjury_work_status, treatment_arm
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' closed_consort_diagram_wb_publication("Replace with Analytic Tibble")
#' 
closed_consort_diagram_wb_publication <- function(analytic){
  
  confirm_stability_of_related_visual('consort_diagram_wb_publication', '6074dfb751632d6f30b09e682ff34ce5')
  
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("screened", "ineligible", "ineligibility_reasons", "refused", "constraint_unavailable", "constraint_issue",
                           "constraint_other", "constraint_other_txt", "constraint_unavailable", "constraint_surgeon_unwilling",
                           "consented", "discontinued_pre_randomization", "received_treatment",
                           "injury_type", "randomized", "late_ineligible", "per_protocol_sample", "enrolled", "not_consented",
                           "consent_date", "death_date", "withdraw_date", "preinjury_work_status", "followup_expected_12mo",
                           "completed", "outcome_data", "treatment_arm"),
    example_types = c("Boolean", "Boolean", "Category-NS", "Boolean", "Boolean", "Boolean", "Boolean", "Character",
                      "Boolean", "Boolean", "NamedCategory['ankle' 'plateau']", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Boolean", "Date", "Date", "Date", "Boolean", "Boolean", "Boolean",
                      "(';', ',')NamedCategory['returned_to_work' 'admission_for_complication']|Number|Number|Date|NamedCategory['event' 'check']|Number|Number|Date",
                      "TreatmentArm"))
  
  df <- analytic %>% 
    select(study_id, screened, ineligible, ineligibility_reasons, refused, constraint_issue, constraint_other, constraint_other_txt, 
           constraint_unavailable, constraint_surgeon_unwilling, consented, discontinued_pre_randomization, received_treatment,
           injury_type, randomized, late_ineligible, per_protocol_sample, enrolled, consent_date, death_date, not_consented,
           withdraw_date, preinjury_work_status, followup_expected_12mo, completed, outcome_data, treatment_arm) %>%
    filter(screened)
  
  
  ir_count <- df %>%
    select(study_id, ineligibility_reasons) %>%
    filter(!is.na(ineligibility_reasons)) %>%
    separate_rows(ineligibility_reasons, sep = '; ') %>%
    count(ineligibility_reasons) %>%
    arrange(desc(n))
  
  top_reasons <- ir_count %>%
    pull(ineligibility_reasons)
  top_reasons <- top_reasons[1:6]
  
  ir_count_raw <- df %>%
    select(study_id, ineligibility_reasons) %>%
    filter(!is.na(ineligibility_reasons)) %>%
    count(ineligibility_reasons)
  
  top_reasons_count <- ir_count_raw %>%
    filter(ineligibility_reasons %in% top_reasons) %>%
    arrange(desc(n))
  
  total_count <- sum(ir_count_raw$n)
  other_count <- sum(ir_count_raw$n) - sum(top_reasons_count$n)
  
  other_row <- tibble(
    ineligibility_reasons = 'Other reason/Multiple reasons',
    n = other_count
  )
  
  top_reasons_count <- rbind(top_reasons_count, other_row)
  
  screened <- sum(df$screened, na.rm = TRUE)
  ineligible <- sum(df$ineligible, na.rm = TRUE)
  
  refused <- sum(df$refused, na.rm = TRUE)
  constraint <- sum(df$constraint_other,  na.rm = TRUE) +
    sum(df$constraint_issue, na.rm = TRUE)
  constraint_unavailable <- sum(df$constraint_unavailable & (is.na(df$constraint_other)|!df$constraint_other), na.rm = TRUE)
  constraint_surgeon_unwilling <- sum(df$constraint_surgeon_unwilling & (is.na(df$constraint_other)|!df$constraint_other)& (is.na(df$constraint_unavailable)|!df$constraint_unavailable), na.rm = TRUE)
  
  late_discontinuation <- sum(df$discontinued_pre_randomization & 
                                df$consented, na.rm = TRUE)
  
  plateau_injuries <- sum(df$injury_type=='plateau', na.rm = TRUE)
  randomized <- sum((df$injury_type == "ankle" | is.na(df$injury_type)) &
                      df$randomized,
                    na.rm = TRUE)
  
  accounted_ids <- df %>% filter(ineligible|refused|constraint_other|constraint_unavailable|
                                   constraint_surgeon_unwilling|(discontinued_pre_randomization & consented)|
                                   injury_type=='plateau'|(injury_type=='ankle' & randomized)) %>% pull(study_id)
  
  not_consented <- sum(df %>% filter(!study_id %in% accounted_ids) %>% pull(not_consented), na.rm = TRUE)
  
  
  
  arms <- closed_arm_labels(analytic$treatment_arm)
  # Group A and Group B keep the paper's wording; any other arm is shown by its own name
  arm_text <- if (identical(arms, c("Group A", "Group B"))) c("early weight bearing", "delayed weight bearing") else arms
  randomized_a <- sum(df$treatment_arm == arms[1] &
                        (df$injury_type == "ankle" | is.na(df$injury_type)) &
                        df$randomized,
                      na.rm = TRUE)
  
  randomized_b <- sum(df$treatment_arm == arms[2] &
                        (df$injury_type == "ankle" | is.na(df$injury_type)) &
                        df$randomized,
                      na.rm = TRUE)
  
  df_a <- df %>% filter(treatment_arm == arms[1])
  df_b <- df %>% filter(treatment_arm == arms[2])
  
  dnr_treatment_df_a <- df_a %>% filter(injury_type == 'ankle'|is.na(injury_type)) %>% filter(randomized)
  dnr_treatment_a <- sum(!dnr_treatment_df_a$received_treatment, na.rm = TRUE)
  dnr_treatment_df_b <- df_b %>% filter(injury_type == 'ankle'|is.na(injury_type)) %>% filter(randomized)
  dnr_treatment_b <- sum(!dnr_treatment_df_b$received_treatment, na.rm = TRUE)
  
  late_ineligible_a <- sum(df_a$late_ineligible &
                             (df_a$injury_type == "ankle" | is.na(df_a$injury_type)) &
                             df_a$randomized,
                           na.rm = TRUE)
  
  late_ineligible_b <- sum(df_b$late_ineligible &
                             (df_b$injury_type == "ankle" | is.na(df_b$injury_type)) &
                             df_b$randomized,
                           na.rm = TRUE)
  
  diverging_review_a <- sum((df_a$injury_type == "ankle" | is.na(df_a$injury_type)) &
                              df_a$randomized &
                              (!df_a$late_ineligible | is.na(df_a$late_ineligible)) &
                              !df_a$per_protocol_sample,
                            na.rm = TRUE)
  
  diverging_review_b <- sum((df_b$injury_type == "ankle" | is.na(df_b$injury_type)) &
                              df_b$randomized &
                              (!df_b$late_ineligible | is.na(df_b$late_ineligible)) &
                              !df_b$per_protocol_sample,
                            na.rm = TRUE)
  
  died_a <- sum(as.Date(df_a$death_date)-as.Date(df_a$consent_date)<365, na.rm = TRUE)
  died_b <- sum(as.Date(df_b$death_date)-as.Date(df_b$consent_date)<365, na.rm = TRUE)
  
  withdrew_a <- sum(as.Date(df_a$withdraw_date)-as.Date(df_a$consent_date)<365, na.rm = TRUE)
  withdrew_b <- sum(as.Date(df_b$withdraw_date)-as.Date(df_b$consent_date)<365, na.rm = TRUE)
  
  extract_outcome_expected <- function(inner_df) {
    long_outcomes <- inner_df %>%
      select(outcome_data) %>%
      separate_rows(outcome_data, sep = ';') %>%
      separate(outcome_data, into = c("outcome_name", "target_days", "expected_days",
                                      "time_zero", "outcome_date_extended", "outcome_type",
                                      "outcome_days_extended", "outcome_days", "outcome_date"), sep = ',') %>%
      filter((as.Date(time_zero)+365)<Sys.Date()) %>% 
      mutate(
        target_days = as.numeric(target_days),
        expected_days = as.numeric(expected_days),
        outcome_days_extended = as.numeric(outcome_days_extended),
        outcome_days = as.numeric(outcome_days)
      ) %>%
      group_by(outcome_name) %>%
      summarise(
        pct_expected = paste0(round(sum(outcome_days, na.rm = TRUE)/ sum(expected_days, na.rm = TRUE) *100, 0), "%")
      )
    long_outcomes
  }
  
  outcome_extracted_a <- extract_outcome_expected(df_a)
  outcome_extracted_b <- extract_outcome_expected(df_b)
  
  afc_expected_a <- outcome_extracted_a %>% filter(outcome_name == 'admission_for_complication') %>% pull(pct_expected)
  rtw_expected_a <- outcome_extracted_a %>% filter(outcome_name == 'returned_to_work') %>% pull(pct_expected)
  
  afc_expected_b <- outcome_extracted_b %>% filter(outcome_name == 'admission_for_complication') %>% pull(pct_expected)
  rtw_expected_b <- outcome_extracted_b %>% filter(outcome_name == 'returned_to_work') %>% pull(pct_expected)
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      title [style="rounded,filled", fillcolor="#a4d3ee", pos="2,5.5!", shape = box, width=2.4, height=.5, 
        label = "', screened, ' Patients screened for eligibility"];
        
      box1 [style="rounded,filled", fillcolor="#a4d3ee", pos="4.5,3.25!", shape = box, width=2.4, height=.5, 
      labeljust=l,
      label = <
        <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
          <TR><TD ALIGN="LEFT">', ineligible, ' Did not meet eligibility criteria</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', top_reasons_count$n[1], ' ', top_reasons_count$ineligibility_reasons[1], '</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', top_reasons_count$n[2], ' ', top_reasons_count$ineligibility_reasons[2], '</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', top_reasons_count$n[3], ' ', top_reasons_count$ineligibility_reasons[3], '</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', top_reasons_count$n[4], ' ', top_reasons_count$ineligibility_reasons[4], '</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', top_reasons_count$n[5], ' ', top_reasons_count$ineligibility_reasons[5], '</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', top_reasons_count$n[6], ' ', top_reasons_count$ineligibility_reasons[6], '</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', top_reasons_count$n[7], ' ', top_reasons_count$ineligibility_reasons[7], '</TD></TR>
          <TR><TD ALIGN="LEFT">', refused, ' Declined consent</TD></TR>
          <TR><TD ALIGN="LEFT">', constraint_unavailable, ' Patient not available for consent</TD></TR>
          <TR><TD ALIGN="LEFT">', constraint_surgeon_unwilling, ' Had surgeon unwilling to randomize</TD></TR>          
          <TR><TD ALIGN="LEFT">', constraint, ' Had other reasons not enrolled</TD></TR>
          <TR><TD ALIGN="LEFT">', late_discontinuation, ' Discontinued after consent, prior to randomization</TD></TR>
          <TR><TD ALIGN="LEFT">', plateau_injuries, ' Enrolled patients with tibial plateau fractures</TD></TR>
        </TABLE>
      >];
        
      title2 [style="rounded,filled", fillcolor="#a4d3ee", pos="2,1!", shape = box, width=2.4, height=.5, 
        label = "', randomized, ' Underwent randomization"];
        
      box2 [style="rounded,filled", fillcolor="#a4d3ee", pos="-0.25,-0.75!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', randomized_a, ' Assigned to ', arm_text[1], '</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', late_ineligible_a, ' Late ineligible</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', diverging_review_a, ' Weight bearing instructions review diverged</TD></TR>
            <TR><TD ALIGN="LEFT">from protocol</TD></TR>
            <TR><TD ALIGN="LEFT">', randomized_a-late_ineligible_a-diverging_review_a, ' Included in primary analysis</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', died_a, ' Died prior to 365 days</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', withdrew_a, ' Withdrew prior to 365 days</TD></TR>
            <TR><TD ALIGN="LEFT">', afc_expected_a, ' Admitted for complication out of expected</TD></TR>
            <TR><TD ALIGN="LEFT">', rtw_expected_a, ' Returned to work out of expected</TD></TR>
          </TABLE>
        >];
          
      box3 [style="rounded,filled", fillcolor="#a4d3ee", pos="4.25,-0.75!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', randomized_b, ' Assigned to ', arm_text[2], '</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', late_ineligible_b, ' Late ineligible</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', diverging_review_b, ' Weight bearing instructions review diverged</TD></TR>
            <TR><TD ALIGN="LEFT">from protocol</TD></TR>
            <TR><TD ALIGN="LEFT">', randomized_b-late_ineligible_b-diverging_review_b, ' Included in primary analysis</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', died_b, ' Died prior to 365 days</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', withdrew_b, ' Withdrew prior to 365 days</TD></TR>
            <TR><TD ALIGN="LEFT">', afc_expected_b, ' Admitted for complication out of expected</TD></TR>
            <TR><TD ALIGN="LEFT">', rtw_expected_b, ' Returned to work out of expected</TD></TR>
          </TABLE>
        >]
        
      midpoint [style=invis, pos="1.35,3.125!, width=0, height=0"]
      
      # Relationships
      title -> title2
      midpoint -> box1
      title2 -> box2
      title2 -> box3
    }
  '))
  svg_content <- DiagrammeRsvg::export_svg(consort_diagram)
  temp_svg_path <- tempfile(fileext = ".svg")
  writeLines(svg_content, temp_svg_path)
  temp_png_path <- tempfile(fileext = ".png")
  rsvg::rsvg_png(temp_svg_path, temp_png_path, width = 1200, height = 1200)
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Consort Diagram" style="max-width: 100%%; width: 1200px;">', image_data)
  file.remove(c(temp_svg_path, temp_png_path))
  return(img_tag)
}

#' NSAID Consort Diagram: publication
#'
#' @description
#' The closed version of consort_diagram_nsaid_publication, breaking down the flow of
#' patients after randomization by treatment_arm.
#'
#' This consort diagram was made for the NSAID study, and so is unlikely to work for yours.
#'
#' @param analytic analytic data set that must include
#' study_id, screened, eligible, ineligibility_reasons, refused, not_consented, consented,
#' constraint_48hrs, constraint_admin, constraint_noconsent, constraint_other,
#' nonparticipation_other_study_coenrolled, nonparticipation_other_reason, randomized,
#' adjudicated_inappropriate_enrollment, adjudicated_late_ineligible, adjudicated_late_refusal,
#' adjudicated_physician_withdrawn, df_surg_start_date, surgery_or_healed_type, surgery_or_healed_days,
#' crossover, treatment_arm
#' @param outcome_day day at which the primary outcome status is assessed, defaults to 365
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' closed_consort_diagram_nsaid_publication("Replace with Analytic Tibble")
#'
closed_consort_diagram_nsaid_publication <- function(analytic, outcome_day=365){

  confirm_stability_of_related_visual('consort_diagram_nsaid_publication', '3015ae6abfb00e915281b11b16abc1a6')

  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("screened", "eligible", "ineligibility_reasons", "refused", "not_consented",
                           "consented", "constraint_48hrs", "constraint_admin", "constraint_noconsent",
                           "constraint_other", "nonparticipation_other_study_coenrolled", "nonparticipation_other_reason",
                           "randomized", "adjudicated_inappropriate_enrollment", "adjudicated_late_ineligible",
                           "adjudicated_late_refusal", "adjudicated_physician_withdrawn", "df_surg_start_date",
                           "surgery_or_healed_type", "surgery_or_healed_days", "crossover", "adherent", "treatment_arm",
                           "primary_entry_day",
                           "dead", "withdrawn_consent", "not_completed_reason",
                           "bpi_severity_score_3mo", "bpi_interference_score_3mo",
                           "opioid_days_baseline", "opioid_days_3mo", "opioid_days_6mo", "opioid_days_12mo"),
    example_types = c("Boolean", "Boolean", "Category-NS", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Date",
                      "NamedCategory['check' 'favorable_event' 'unfavorable_event']", "Number-U365", "Boolean", "Boolean", "TreatmentArm",
                      "Number",
                      "Boolean", "Boolean", "NamedCategory['Unreachable' 'Other']",
                      "Number", "Number",
                      "Number", "Number", "Number", "Number"))

  df <- analytic %>%
    select(study_id, screened, eligible, ineligibility_reasons, refused, not_consented, consented,
           constraint_48hrs, constraint_admin, constraint_noconsent, constraint_other,
           nonparticipation_other_study_coenrolled, nonparticipation_other_reason,
           randomized, adjudicated_inappropriate_enrollment, adjudicated_late_ineligible,
           adjudicated_late_refusal, adjudicated_physician_withdrawn, df_surg_start_date,
           surgery_or_healed_type, surgery_or_healed_days, crossover, any_of("adherent"), treatment_arm,
           primary_entry_day,
           dead, withdrawn_consent, not_completed_reason,
           bpi_severity_score_3mo, bpi_interference_score_3mo,
           opioid_days_baseline, opioid_days_3mo, opioid_days_6mo, opioid_days_12mo) %>%
    filter(screened)

  ir_count <- df %>%
    select(study_id, ineligibility_reasons) %>%
    filter(!is.na(ineligibility_reasons)) %>%
    separate_rows(ineligibility_reasons, sep = '; ') %>%
    count(ineligibility_reasons) %>%
    arrange(desc(n))

  top_reasons <- ir_count %>%
    pull(ineligibility_reasons)
  top_reasons <- top_reasons[1:6]

  ir_count_raw <- df %>%
    select(study_id, ineligibility_reasons) %>%
    filter(!is.na(ineligibility_reasons)) %>%
    count(ineligibility_reasons)

  top_reasons_count <- ir_count_raw %>%
    filter(ineligibility_reasons %in% top_reasons) %>%
    arrange(desc(n))

  other_count <- sum(df$screened, na.rm = TRUE) - sum(df$eligible, na.rm = TRUE) - sum(top_reasons_count$n)

  other_row <- tibble(
    ineligibility_reasons = 'Had other reasons',
    n = other_count
  )

  top_reasons_count <- rbind(top_reasons_count, other_row) %>%
    filter(!is.na(ineligibility_reasons))

  reason_rows <- paste0('<TR><TD ALIGN="LEFT">&#8203;        ', top_reasons_count$n, ' ',
                        top_reasons_count$ineligibility_reasons, '</TD></TR>', collapse = '')

  screened <- sum(df$screened, na.rm = TRUE)
  eligible <- sum(df$eligible, na.rm = TRUE)
  ineligible <- screened - eligible

  eligible_df <- df %>% filter(eligible)
  refused <- sum(eligible_df$refused, na.rm = TRUE)
  not_enrolled_other <- sum(eligible_df$not_consented, na.rm = TRUE)

  ne_reasons <- eligible_df %>%
    filter(not_consented) %>%
    mutate(ne_reason = case_when(
      constraint_admin %in% TRUE ~ 'admin',
      constraint_noconsent %in% TRUE ~ 'noconsent',
      constraint_48hrs %in% TRUE ~ '48hrs',
      constraint_other %in% TRUE ~ 'other_constraint',
      nonparticipation_other_study_coenrolled %in% TRUE ~ 'coenrolled',
      nonparticipation_other_reason %in% TRUE ~ 'other_nonparticipation',
      TRUE ~ 'unknown')) %>%
    pull(ne_reason)
  constraint_admin <- sum(ne_reasons == 'admin')
  constraint_noconsent <- sum(ne_reasons == 'noconsent')
  constraint_48hrs <- sum(ne_reasons == '48hrs')
  constraint_other <- sum(ne_reasons == 'other_constraint')
  coenrolled <- sum(ne_reasons == 'coenrolled')
  other_nonparticipation <- sum(ne_reasons == 'other_nonparticipation')
  ne_unknown <- sum(ne_reasons == 'unknown')

  rand_df <- eligible_df %>%
    filter(consented) %>%
    filter(randomized)
  randomized <- nrow(rand_df)
  excluded <- screened - randomized

  arm_counts <- function(inner_df) {
    assigned <- nrow(inner_df)
    inappropriately_enrolled <- sum(inner_df$adjudicated_inappropriate_enrollment, na.rm = TRUE)
    late_ineligible <- sum(inner_df$adjudicated_late_ineligible, na.rm = TRUE)
    late_refusal <- sum(inner_df$adjudicated_late_refusal, na.rm = TRUE)
    physician_withdrawn <- sum(inner_df$adjudicated_physician_withdrawn, na.rm = TRUE)

    itt_df <- inner_df %>%
      filter(!adjudicated_inappropriate_enrollment | is.na(adjudicated_inappropriate_enrollment)) %>%
      filter(!adjudicated_late_ineligible | is.na(adjudicated_late_ineligible)) %>%
      filter(!adjudicated_late_refusal | is.na(adjudicated_late_refusal)) %>%
      filter(!adjudicated_physician_withdrawn | is.na(adjudicated_physician_withdrawn))

    no_definitive_fixation <- sum(is.na(itt_df$df_surg_start_date))
    itt_df <- itt_df %>%
      filter(!is.na(df_surg_start_date))

    itt <- nrow(itt_df)
    surgery_or_healed_days_num <- suppressWarnings(as.numeric(itt_df$surgery_or_healed_days))
    full_follow_up <- !is.na(surgery_or_healed_days_num) & surgery_or_healed_days_num >= 365
    known_outcome <- sum(itt_df$surgery_or_healed_type %in% 'favorable_event' |
                           (itt_df$surgery_or_healed_type %in% 'check' & full_follow_up))
    adjudicated_healed <- sum(itt_df$surgery_or_healed_type %in% 'favorable_event')
    unfavorable_event <- sum(itt_df$surgery_or_healed_type %in% 'unfavorable_event')
    if ("adherent" %in% names(itt_df)) {
      pp_n <- sum(itt_df$adherent %in% TRUE)
      non_adherent <- itt - pp_n
    } else {
      non_adherent <- sum(itt_df$crossover, na.rm = TRUE)
    }
    crossover_n <- sum(itt_df$crossover %in% TRUE)

    # Amended SAP section 3 elements, per arm. Risk-set entry and person-time
    # describe the primary analysis, so they run on the intention-to-treat set;
    # the day-180/365 statuses and the dispositions also run on the arm's
    # intention-to-treat set: per the study PI (8/28), participants branched out
    # in the adjudication-exclusions box must not re-enter downstream boxes.
    # Days count from Time Zero; the SAP phrases the status days as
    # following discharge, recorded in SAP_Issues_and_Questions.md.
    # Participant-specific primary risk entry, revised SAP; missing entry falls
    # back to day 90. An event before entry never enters the risk set.
    entry_num <- suppressWarnings(as.numeric(itt_df$primary_entry_day))
    entry_num <- ifelse(is.na(entry_num), 90, entry_num)
    entry_boundary <- entry_num - 1
    itt_event <- itt_df$surgery_or_healed_type %in% 'unfavorable_event'
    in_risk <- !is.na(surgery_or_healed_days_num) & surgery_or_healed_days_num > entry_boundary & !(itt_event & surgery_or_healed_days_num < entry_num)
    risk_set_n <- sum(in_risk)
    person_days <- sum(pmax(0, pmin(surgery_or_healed_days_num[in_risk], 365) - entry_boundary[in_risk]), na.rm = TRUE)

    status_at <- function(d) {
      event_by <- itt_df$surgery_or_healed_type %in% 'unfavorable_event' & !is.na(surgery_or_healed_days_num) & surgery_or_healed_days_num <= d
      free_through <- !event_by & !is.na(surgery_or_healed_days_num) & surgery_or_healed_days_num >= d
      c(event = sum(event_by), free = sum(free_through),
        unknown = nrow(itt_df) - sum(event_by) - sum(free_through))
    }

    list(
      s180 = status_at(180),
      s365 = status_at(365),
      risk_set_n = risk_set_n,
      person_days = person_days,
      deaths_n = sum(itt_df$dead %in% TRUE),
      withdrew_n = sum(itt_df$withdrawn_consent %in% TRUE),
      ltfu_n = sum(itt_df$not_completed_reason %in% 'Unreachable'),
      bpi_sev_n = sum(!is.na(suppressWarnings(as.numeric(itt_df$bpi_severity_score_3mo)))),
      bpi_int_n = sum(!is.na(suppressWarnings(as.numeric(itt_df$bpi_interference_score_3mo)))),
      opioid_n = sum(!is.na(suppressWarnings(as.numeric(itt_df$opioid_days_baseline))) |
                       !is.na(suppressWarnings(as.numeric(itt_df$opioid_days_3mo))) |
                       !is.na(suppressWarnings(as.numeric(itt_df$opioid_days_6mo))) |
                       !is.na(suppressWarnings(as.numeric(itt_df$opioid_days_12mo)))),
      assigned = assigned,
      inappropriately_enrolled = inappropriately_enrolled,
      late_ineligible = late_ineligible,
      late_refusal = late_refusal,
      physician_withdrawn = physician_withdrawn,
      no_definitive_fixation = no_definitive_fixation,
      itt = itt,
      known_outcome = known_outcome,
      unfavorable_event = unfavorable_event,
      unknown_outcome = itt - known_outcome - unfavorable_event,
      adjudicated_healed = adjudicated_healed,
      per_protocol = itt - non_adherent,
      non_adherent = non_adherent,
      crossover_n = crossover_n
    )
  }

  # The two arm labels are detected from the treatment_arm column (sorted);
  # anything but exactly two non-missing levels stops loudly instead of
  # drawing a diagram of zeros.
  arms <- sort(unique(stats::na.omit(rand_df$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }

  a <- arm_counts(rand_df %>% filter(treatment_arm == arms[1]))
  b <- arm_counts(rand_df %>% filter(treatment_arm == arms[2]))

  show_no_df <- (a$no_definitive_fixation + b$no_definitive_fixation) > 0

  arm_column <- function(arm, arm_str, x, suffix) {
    no_df_row <- ifelse(show_no_df,
                        paste0('<TR><TD ALIGN="LEFT">&#8203;    ', arm$no_definitive_fixation, ' Did not complete definitive fixation</TD></TR>'),
                        '')
    paste0('
      assigned', suffix, ' [style="rounded,filled", fillcolor="#DDE9F5", color="#2E5F8A", penwidth=1.5, pos="', x, ',-1.5!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', arm$assigned, ' Were assigned to receive ', arm_str, '</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$inappropriately_enrolled, ' Were determined to be inappropriately</TD></TR>
            <TR><TD ALIGN="LEFT">enrolled by blinded adjudication committee</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$late_ineligible, ' Were determined to be late ineligible by</TD></TR>
            <TR><TD ALIGN="LEFT">blinded adjudication committee</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$late_refusal, ' Were determined to be late refusals by</TD></TR>
            <TR><TD ALIGN="LEFT">blinded adjudication committee</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$physician_withdrawn, ' Were determined to be physician</TD></TR>
            <TR><TD ALIGN="LEFT">withdrawn by blinded adjudication committee</TD></TR>
            ', no_df_row, '
          </TABLE>
        >];

      itt', suffix, ' [style="rounded,filled", fillcolor="#DDE9F5", color="#2E5F8A", penwidth=1.5, pos="', x, ',-3.4!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', arm$itt, ' Were included in the intention-to-treat</TD></TR>
            <TR><TD ALIGN="LEFT">analysis</TD></TR>
          </TABLE>
        >];

      outcome', suffix, ' [style="rounded,filled", fillcolor="#E3F1E7", color="#2E7D4F", penwidth=1.5, pos="', x, ',-5.3!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', arm$known_outcome, ' Had ', outcome_day, ' days of follow-up without</TD></TR>
            <TR><TD ALIGN="LEFT">a surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$adjudicated_healed, ' Were adjudicated as healed at the</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    final follow-up x ray and are counted as</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    having 365 days of event-free follow-up</TD></TR>
            <TR><TD ALIGN="LEFT">', arm$unfavorable_event, ' Had a surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">', arm$unknown_outcome, ' Had less than ', outcome_day, ' days of follow-up</TD></TR>
            <TR><TD ALIGN="LEFT">without a surgery to promote union and</TD></TR>
            <TR><TD ALIGN="LEFT">were censored at last contact</TD></TR>
          </TABLE>
        >];

      pp', suffix, ' [style="rounded,filled", fillcolor="#E3F1E7", color="#2E7D4F", penwidth=1.5, pos="', x, ',-7.5!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', arm$per_protocol, ' Were included in the per-protocol</TD></TR>
            <TR><TD ALIGN="LEFT">analysis</TD></TR>
            <TR><TD ALIGN="LEFT">', arm$non_adherent, ' Were excluded from the per-protocol</TD></TR>
            <TR><TD ALIGN="LEFT">analysis due to non-adherence</TD></TR>
            <TR><TD ALIGN="LEFT">', arm$crossover_n, ' Met the opposite arm&#39;s adherence</TD></TR>
            <TR><TD ALIGN="LEFT">criteria (crossover, revised definition)</TD></TR>
          </TABLE>
        >];

      sap1', suffix, ' [style="rounded,filled", fillcolor="#FAF3DF", color="#B08A2E", penwidth=1.2, pos="', x, ',-10.1!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">Primary analysis accounting</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$risk_set_n, ' Entered the primary risk set</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', format(arm$person_days, big.mark = ","), ' Primary likelihood person-days</TD></TR>
            <TR><TD ALIGN="LEFT">Status at day 180:</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$s180['event'], ' Surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$s180['free'], ' Known event-free</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$s180['unknown'], ' Status unknown</TD></TR>
            <TR><TD ALIGN="LEFT">Status at day 365:</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$s365['event'], ' Surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$s365['free'], ' Known event-free</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$s365['unknown'], ' Status unknown</TD></TR>
          </TABLE>
        >];

      sap2', suffix, ' [style="rounded,filled", fillcolor="#FAF3DF", color="#B08A2E", penwidth=1.2, pos="', x, ',-12.7!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">Dispositions (intention-to-treat)</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$deaths_n, ' Died</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$withdrew_n, ' Withdrew consent</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$ltfu_n, ' Lost to follow-up</TD></TR>
            <TR><TD ALIGN="LEFT">Included in secondary analyses:</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$bpi_sev_n, ' Day-90 BPI pain intensity</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$bpi_int_n, ' Day-90 BPI pain interference</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', arm$opioid_n, ' Reported opioid use</TD></TR>
          </TABLE>
        >];
    ')
  }

  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline, bgcolor="white"]
      node [fontname="Helvetica", fontsize=12, margin="0.14,0.08"]
      edge [color="#5B6B7C", penwidth=1.1, arrowsize=0.7]

      title [style="rounded,filled", fillcolor="#DDE9F5", color="#2E5F8A", penwidth=1.5, pos="2,7.2!", shape = box, width=2.4, height=.5,
        label = "', screened, ' Patients were assessed for eligibility"];

      box1 [style="rounded,filled", fillcolor="#EEF1F5", color="#8A93A0", penwidth=1.2, pos="5.4,3.8!", shape = box, width=2.4, height=.5,
      labeljust=l,
      label = <
        <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
          <TR><TD ALIGN="LEFT">', excluded, ' Were excluded</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', ineligible, ' Did not meet eligibility criteria</TD></TR>
          ', reason_rows, '
          <TR><TD ALIGN="LEFT">&#8203;    ', refused, ' Declined consent</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;    ', not_enrolled_other, ' Were not enrolled for other reasons</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;        ', constraint_admin, ' Had administrative reasons</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;        ', constraint_noconsent, ' Had no one there to consent them</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;        ', constraint_48hrs, ' Were more than 48 hours post</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;            definitive fixation surgery</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;        ', constraint_other, ' Had other constraints</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;        ', coenrolled, ' Were enrolled in a study that does</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;            not allow co-enrollment</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;        ', other_nonparticipation, ' Were not able to participate for</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;            other reasons</TD></TR>
          <TR><TD ALIGN="LEFT">&#8203;        ', ne_unknown, ' Had other or unknown reasons</TD></TR>
        </TABLE>
      >];

      title2 [style="rounded,filled", fillcolor="#DDE9F5", color="#2E5F8A", penwidth=1.5, pos="2,0.4!", shape = box, width=2.4, height=.5,
        label = "', randomized, ' Underwent randomization"];
    ',
    arm_column(a, arms[1], '-0.85', '_a'),
    arm_column(b, arms[2], '4.85', '_b'),
    '
      midpoint [style=invis, pos="2,3.8!", width=0, height=0, fixedsize=true]

      # Relationships
      title -> midpoint [arrowhead=none]
      midpoint -> title2
      midpoint -> box1
      title2 -> assigned_a
      title2 -> assigned_b
      assigned_a -> itt_a
      itt_a -> outcome_a
      outcome_a -> pp_a
      assigned_b -> itt_b
      itt_b -> outcome_b
      outcome_b -> pp_b
      pp_a -> sap1_a [style=dashed, arrowhead=none]
      sap1_a -> sap2_a [style=dashed, arrowhead=none]
      pp_b -> sap1_b [style=dashed, arrowhead=none]
      sap1_b -> sap2_b [style=dashed, arrowhead=none]
    }
  '))
  svg_content <- DiagrammeRsvg::export_svg(consort_diagram)
  temp_svg_path <- tempfile(fileext = ".svg")
  writeLines(svg_content, temp_svg_path)
  temp_png_path <- tempfile(fileext = ".png")
  rsvg::rsvg_png(temp_svg_path, temp_png_path, width = 1200, height = 1200)
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Consort Diagram" style="max-width: 100%%; width: 1200px;">', image_data)
  file.remove(c(temp_svg_path, temp_png_path))
  return(img_tag)
}


#' Posterior figure of the risk difference behind a noninferiority table
#'
#' @description
#' Renders the exact risk-difference posterior behind a return_fit = TRUE result of
#' closed_survival_analysis_bayes_poisson: the same draws as the table it accompanies,
#' no additional fit. Density over the risk-difference draws with the median, the 95%
#' credible bounds, the zero line, and the noninferiority margin with the region past
#' it shaded, the margin read from the fit's settings. The caption belongs to the
#' calling report via VisualizationTools::figure().
#'
#' @param survival_result the list returned by closed_survival_analysis_bayes_poisson
#' with return_fit = TRUE
#'
#' @return An HTML img tag with the figure embedded as a data URI.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_risk_difference_posterior_figure(survival_result)
#' }
closed_risk_difference_posterior_figure <- function(survival_result) {
  rd     <- 100 * survival_result$posterior$risk_difference
  rd_med <- median(rd)
  rd_lo  <- unname(quantile(rd, 0.025))
  rd_hi  <- unname(quantile(rd, 0.975))
  margin_pct <- 100 * survival_result$settings$ni_margin
  p_fig <- ggplot2::ggplot(data.frame(rd = rd), ggplot2::aes(x = rd)) +
    ggplot2::annotate("rect", xmin = margin_pct, xmax = Inf, ymin = -Inf, ymax = Inf,
                      fill = "#D62828", alpha = 0.08) +
    ggplot2::geom_density(fill = "#DDE9F5", color = "#17365D", linewidth = 0.9, adjust = 1.2) +
    ggplot2::geom_vline(xintercept = 0, color = "#8A93A0", linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = c(rd_lo, rd_hi), color = "#2E5F8A", linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = rd_med, color = "#17365D", linewidth = 0.8) +
    ggplot2::geom_vline(xintercept = margin_pct, color = "#D62828", linewidth = 0.9) +
    ggplot2::annotate("text", x = margin_pct, y = Inf,
                      label = sprintf("+%.0f point noninferiority margin", margin_pct),
                      hjust = 1.05, vjust = 2, color = "#D62828", size = 3.4, fontface = "bold") +
    ggplot2::labs(x = "Absolute risk difference, treatment minus control (percentage points)", y = NULL,
                  subtitle = sprintf("Median %+.1f  |  95%% credible interval %+.1f to %+.1f  |  97.5th percentile %+.1f",
                                     rd_med, rd_lo, rd_hi, rd_hi)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::theme_minimal(base_family = "Helvetica", base_size = 12) +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major.y = ggplot2::element_blank(),
                   plot.subtitle = ggplot2::element_text(color = "#17365D", face = "bold", size = 10))
  fig_path <- tempfile(fileext = ".png")
  ggplot2::ggsave(fig_path, p_fig, width = 8.5, height = 3.4, dpi = 150, bg = "white")
  img_tag <- sprintf('<img src="data:image/png;base64,%s" style="max-width:100%%" alt="Posterior distribution of the risk difference"/>',
                     base64enc::base64encode(fig_path))
  file.remove(fig_path)
  return(img_tag)
}


#' Summary forest of noninferiority analyses
#'
#' @description
#' Forest figure of the median and 95% credible interval of the risk-difference
#' posterior for a set of noninferiority fits. Each entry carries a
#' return_fit = TRUE result of closed_survival_analysis_bayes_poisson, so the
#' forest is built from the same fits as the tables it summarizes; no additional
#' model runs. Points are posterior medians and lines are 95% credible
#' intervals; a vertical line marks no difference, and, only when show_margin
#' is TRUE, a second line marks the noninferiority margin read from the first
#' entry's settings. Per the 8/30 statistician direction, the margin belongs
#' only to the primary-and-supportive figure (manuscript Figure 2); subgroup
#' and secondary-outcome forests show the zero line alone, and no
#' per-analysis noninferiority verdict is displayed. The caption belongs to
#' the calling report via VisualizationTools::figure().
#'
#' @param analyses list of entries, each a list with number (the analysis's table
#' number), label (its display name), and result (its return_fit = TRUE result of
#' closed_survival_analysis_bayes_poisson)
#' @param show_margin when TRUE (the default), draws the noninferiority-margin
#' reference line and shades the region beyond it; when FALSE only the
#' no-difference line is drawn
#'
#' @return An HTML img tag with the figure embedded as a data URI, or invisible NULL
#' when analyses is empty.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_noninferiority_forest(list(list(number = "8.3", label = "Primary Analysis", result = survival_result)))
#' }
closed_noninferiority_forest <- function(analyses, show_margin = TRUE) {
  if (length(analyses) == 0) {
    return(invisible(NULL))
  }
  fr <- do.call(rbind, lapply(analyses, function(a) {
    rd <- 100 * a$result$posterior$risk_difference
    data.frame(number = a$number, label = a$label,
               med = median(rd),
               lo  = unname(quantile(rd, 0.025)),
               hi  = unname(quantile(rd, 0.975)))
  }))
  margin_pct <- 100 * analyses[[1]]$result$settings$ni_margin
  fr$axis_label <- sprintf("%s   (%s)", fr$label, fr$number)
  fr$axis_label <- factor(fr$axis_label, levels = rev(fr$axis_label))
  p_forest <- ggplot2::ggplot(fr, ggplot2::aes(x = med, y = axis_label))
  if (show_margin) {
    p_forest <- p_forest +
      ggplot2::annotate("rect", xmin = margin_pct, xmax = Inf, ymin = -Inf, ymax = Inf,
                        fill = "#D62828", alpha = 0.08) +
      ggplot2::geom_vline(xintercept = margin_pct, color = "#D62828", linewidth = 0.9)
  }
  p_forest <- p_forest +
    ggplot2::geom_vline(xintercept = 0, color = "#8A93A0", linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, yend = axis_label),
                          color = "#17365D", linewidth = 1.1) +
    ggplot2::geom_point(color = "#17365D", size = 2.4) +
    ggplot2::labs(x = "Absolute risk difference, treatment minus control (percentage points)", y = NULL) +
    ggplot2::theme_minimal(base_family = "Helvetica", base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   legend.position = "none",
                   axis.text.y = ggplot2::element_text(color = "#17365D"))
  fig_path <- tempfile(fileext = ".png")
  ggplot2::ggsave(fig_path, p_forest, width = 9.5, height = 1.4 + 0.34 * nrow(fr),
                  dpi = 150, bg = "white", limitsize = FALSE)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" style="max-width:100%%" alt="Forest plot of noninferiority analyses"/>',
                     base64enc::base64encode(fig_path))
  file.remove(fig_path)
  return(img_tag)
}


#' Forest of secondary-outcome mean differences
#'
#' @description
#' Forest figure of the median and 95% credible interval of the between-group
#' mean-difference posterior for a set of Gaussian secondary-outcome fits
#' (manuscript Figure 3). Each entry carries a return_fit = TRUE result of
#' closed_bpi_day90_gaussian, so the forest is built from the same fits as the
#' tables it summarizes; no additional model runs. A single vertical line marks
#' no difference; no noninferiority margin applies on this scale, and negative
#' values favor the treatment arm because higher scores are worse. The caption
#' belongs to the calling report via VisualizationTools::figure().
#'
#' @param analyses list of entries, each a list with number (the analysis's table
#' number), label (its display name), and result (its return_fit = TRUE result of
#' closed_bpi_day90_gaussian)
#'
#' @return An HTML img tag with the figure embedded as a data URI, or invisible NULL
#' when analyses is empty.
#' @export
#'
#' @examples
#' \dontrun{
#' closed_mean_difference_forest(list(list(number = "9.1a", label = "BPI Pain Intensity, Day 90", result = bpi_result)))
#' }
closed_mean_difference_forest <- function(analyses) {
  if (length(analyses) == 0) {
    return(invisible(NULL))
  }
  fr <- do.call(rbind, lapply(analyses, function(a) {
    md <- a$result$posterior$mean_difference
    data.frame(number = a$number, label = a$label,
               med = median(md),
               lo  = unname(quantile(md, 0.025)),
               hi  = unname(quantile(md, 0.975)))
  }))
  fr$axis_label <- sprintf("%s   (%s)", fr$label, fr$number)
  fr$axis_label <- factor(fr$axis_label, levels = rev(fr$axis_label))
  p_forest <- ggplot2::ggplot(fr, ggplot2::aes(x = med, y = axis_label)) +
    ggplot2::geom_vline(xintercept = 0, color = "#8A93A0", linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, yend = axis_label),
                          color = "#17365D", linewidth = 1.1) +
    ggplot2::geom_point(color = "#17365D", size = 2.4) +
    ggplot2::labs(x = "Mean difference, treatment minus control (scale points)", y = NULL) +
    ggplot2::theme_minimal(base_family = "Helvetica", base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   legend.position = "none",
                   axis.text.y = ggplot2::element_text(color = "#17365D"))
  fig_path <- tempfile(fileext = ".png")
  ggplot2::ggsave(fig_path, p_forest, width = 9.5, height = 1.4 + 0.5 * nrow(fr),
                  dpi = 150, bg = "white", limitsize = FALSE)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" style="max-width:100%%" alt="Forest plot of secondary-outcome mean differences"/>',
                     base64enc::base64encode(fig_path))
  file.remove(fig_path)
  return(img_tag)
}


#' Participant Trajectory Figure by Treatment Arm
#'
#' @description
#' Closed version of trajectory_figure: participant values by visit coloured by treatment arm
#' and labelled with the assignment mode.
#'
#' @inheritParams trajectory_figure
#' @inheritParams closed_participant_risk_analysis
#'
#' @return An HTML img tag with the figure embedded as a data URI.
#' @export
#'
#' @examples
#' closed_trajectory_figure("Replace with Analytic Tibble", blinded = TRUE)
closed_trajectory_figure <- function(analytic, readings_construct = "durometer_readings_set_1",
                                     fields = c("set", "event", "position", "injection", "reading"), value_field = "reading",
                                     score_family = NULL, score_families = default_score_families(),
                                     promis_construct = "promis_data", blinded = FALSE, assignment_map = NULL,
                                     seed = 20260922, control_arm = "Group A") {
  analytic <- if_needed_generate_example_data(
    analytic, example_constructs = c("enrolled", readings_construct, unlist(score_families, use.names = FALSE), promis_construct),
    example_types = c("Boolean", measurement_example_type(fields, value_field), rep("Number", length(unlist(score_families))),
                      if (!is.null(promis_construct)) promis_data_example_type))
  confirm_stability_of_related_visual('trajectory_figure', 'b4af05d09f6cb925d48d06bdf32c9cc1')
  assignment <- resolve_treatment_assignment(analytic, blinded, assignment_map, seed, control_arm)
  td <- trajectory_data(analytic, readings_construct, fields, value_field, score_family, score_families, promis_construct)
  d <- td$data %>% inner_join(assignment$map, by = "study_id")
  trajectory_plot(d, td$ylab, assignment_caption(assignment))
}

#' Forest figure of between-arm differences in change
#'
#' @description
#' Forest figure of the location-specific two-sample differences and the mixed-model overall
#' difference in change, with 95% intervals, for a set of location change analyses. Each
#' entry carries a return_fit = TRUE result of closed_location_change_analysis, so the
#' figure is built from the same fits as the tables it summarizes. A vertical line marks no
#' difference. The caption belongs to the calling report via VisualizationTools::figure();
#' the assignment mode of the fits is drawn beneath the plot.
#'
#' @param analyses list of entries, each a list with number (the analysis's table number),
#' label (its display name) and result (its return_fit = TRUE result of
#' closed_location_change_analysis)
#'
#' @return An HTML img tag with the figure embedded as a data URI, or invisible NULL when
#' analyses is empty.
#' @export
#'
#' @examples
#' fit <- closed_location_change_analysis("Replace with Analytic Tibble", blinded = TRUE, return_fit = TRUE)
#' closed_effect_forest(list(list(number = "4", label = "Skin firmness", result = fit)))
closed_effect_forest <- function(analyses) {
  if (length(analyses) == 0) return(invisible(NULL))
  fr <- bind_rows(lapply(analyses, function(a) {
    facet <- sprintf("%s   (%s)", a$label, a$number)
    bind_rows(a$result$contrasts %>% transmute(facet = facet, label = paste0(position, " (t-test)"), estimate, lower, upper),
              a$result$model %>% transmute(facet = facet, label = "Overall (mixed model)", estimate, lower, upper))
  })) %>% filter(!is.na(estimate))
  fr$label <- factor(fr$label, levels = rev(unique(fr$label)))
  fr$facet <- factor(fr$facet, levels = unique(fr$facet))
  captions <- unique(vapply(analyses, function(a) a$result$assignment$caption, character(1)))
  p <- ggplot2::ggplot(fr, ggplot2::aes(x = estimate, y = label)) +
    ggplot2::geom_vline(xintercept = 0, color = "#8A93A0", linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(x = lower, xend = upper, yend = label), color = "#17365D", linewidth = 1) +
    ggplot2::geom_point(color = "#17365D", size = 2.2) +
    ggplot2::facet_wrap(~ facet, scales = "free_x", ncol = 1) +
    ggplot2::labs(x = paste0("Difference in change, ", analyses[[1]]$result$assignment$contrast, " (95% CI)"), y = NULL,
                  caption = paste(captions, collapse = "; ")) +
    ggplot2::theme_minimal(base_size = 12)
  ggplot_img_tag(p, 8, 1.5 + 0.45 * nrow(fr), "Forest plot of between-arm differences in change")
}


#' Kaplan-Meier curves by treatment group
#'
#' @description
#' Kaplan-Meier curves of the cumulative probability of the outcome for each arm
#' from day 0 to outcome_length, with the log-rank p-value on the plot and a
#' number-at-risk table below it. Uses the same event coding as
#' closed_survival_analysis_kaplan_meier(): type "event" = 1, "check" = 0,
#' anything else dropped; events after outcome_length are censored there, and
#' zero-day events are dropped when remove_zero_day_events is TRUE. Built for
#' the SEXTANT SAP (section 10.3). The caption belongs to the calling report via
#' VisualizationTools::figure().
#'
#' @param analytic analytic dataset with study_id, enrolled, treatment_arm and
#' the type and days constructs
#' @param type_construct outcome type construct ("event" / "check")
#' @param days_construct days-to-outcome construct
#' @param outcome_length follow-up window in days
#' @param outcome_label label for the y-axis
#' @param remove_zero_day_events drop events on day 0 (default TRUE)
#' @param risk_times days at which to show the number at risk
#'
#' @return An HTML img tag with the figure embedded as a data URI
#' @export
#'
#' @examples
#' \dontrun{
#' closed_kaplan_meier_curve(analytic, "deep_ssi_primary_type", "deep_ssi_primary_days", 182, "Deep SSI")
#' }
closed_kaplan_meier_curve <- function(analytic, type_construct, days_construct, outcome_length,
                                      outcome_label = "Outcome", remove_zero_day_events = TRUE,
                                      risk_times = c(0, 30, 60, 90, 120, 150, 182)) {
  format_p <- function(p) {
    ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
  }

  enrolled_df <- analytic %>% filter(enrolled, !is.na(treatment_arm))
  arms <- sort(unique(as.character(enrolled_df$treatment_arm)))
  if (length(arms) != 2) {
    stop(sprintf("expected exactly two treatment_arm levels among enrolled participants, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }

  df <- enrolled_df %>%
    transmute(treatment_arm,
              type = .data[[type_construct]],
              days = as.numeric(.data[[days_construct]])) %>%
    mutate(outcome = case_when(type == "event" ~ 1, type == "check" ~ 0, TRUE ~ NA_real_)) %>%
    filter(!is.na(outcome), !is.na(days))
  if (remove_zero_day_events) {
    df <- df %>% filter(!(outcome == 1 & days == 0))
  }
  df <- df %>%
    mutate(outcome = ifelse(days > outcome_length, 0, outcome),
           days = pmin(days, outcome_length),
           treatment_arm = factor(treatment_arm, levels = arms))

  fit <- survival::survfit(survival::Surv(days, outcome) ~ treatment_arm, data = df)
  lr <- survival::survdiff(survival::Surv(days, outcome) ~ treatment_arm, data = df)
  lr_p <- stats::pchisq(lr$chisq, df = length(lr$n) - 1, lower.tail = FALSE)

  s <- summary(fit, censored = TRUE)
  curve <- tibble(time = s$time, surv = s$surv, strata = sub("^treatment_arm=", "", as.character(s$strata)))
  curve <- bind_rows(tibble(time = 0, surv = 1, strata = arms), curve) %>%
    arrange(strata, time) %>%
    mutate(cum_inc = 1 - surv, strata = factor(strata, levels = arms))

  risk_times <- risk_times[risk_times <= outcome_length]
  at_risk <- summary(fit, times = risk_times, extend = TRUE)
  risk <- tibble(time = at_risk$time, n = at_risk$n.risk,
                 strata = factor(sub("^treatment_arm=", "", as.character(at_risk$strata)), levels = arms))

  colors <- c("#17365D", "#D62828")
  p_curve <- ggplot2::ggplot(curve, ggplot2::aes(x = time, y = cum_inc, color = strata)) +
    ggplot2::geom_step(linewidth = 1) +
    ggplot2::scale_color_manual(values = colors, name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, outcome_length), breaks = risk_times) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x), "%")) +
    ggplot2::annotate("text", x = outcome_length * 0.02, y = Inf, vjust = 1.5, hjust = 0,
                      label = paste("Log-rank p =", format_p(lr_p)), size = 4) +
    ggplot2::labs(x = "Days since definitive wound closure",
                  y = paste("Cumulative probability of", outcome_label)) +
    ggplot2::theme_minimal(base_family = "Helvetica", base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "top")

  p_risk <- ggplot2::ggplot(risk, ggplot2::aes(x = time, y = strata, label = n, color = strata)) +
    ggplot2::geom_text(size = 3.6) +
    ggplot2::scale_color_manual(values = colors, guide = "none") +
    ggplot2::scale_x_continuous(limits = c(0, outcome_length), breaks = risk_times) +
    ggplot2::scale_y_discrete(limits = rev(arms)) +
    ggplot2::labs(x = NULL, y = NULL, title = "Number at risk") +
    ggplot2::theme_minimal(base_family = "Helvetica", base_size = 11) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(size = 11))

  fig_path <- tempfile(fileext = ".png")
  grDevices::png(fig_path, width = 9.5, height = 6.2, units = "in", res = 150, bg = "white")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1, heights = grid::unit(c(4.9, 1.3), "in"))))
  print(p_curve, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p_risk, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
  grDevices::dev.off()
  img_tag <- sprintf('<img src="data:image/png;base64,%s" style="max-width:100%%" alt="Kaplan-Meier curves by treatment group"/>',
                     base64enc::base64encode(fig_path))
  file.remove(fig_path)
  return(img_tag)
}


#' Closed Consort Diagram
#'
#' @description 
#' CONSORT diagram by treatment arm. Screening through randomization is pooled, because no arm exists before
#' randomization; from randomization on, each treatment_arm has its own column: participants discontinued by
#' adjudication, enrolled, reaching the definitive event, and their status at final_period.
#'
#' @param analytic analytic data set that must include study_id, treatment_arm, screened, ineligible, eligible,
#' refused, consented, randomized, enrolled, time_zero, adjudicated_discontinued, completed, not_completed,
#' not_expected, active, missed_final_followup, incomplete_final_followup
#' @param final_period label of the period of study completion, defaults to "12 Month"
#' @param definitive_event label of the definitive event, defaults to "Definitive Fixation Complete"
#' @param status_from_followup defaults to FALSE; TRUE works out the final statuses at final_period from
#' followup_data, as in consort_diagram
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' closed_consort_diagram("Replace with Analytic Tibble")
#' 
closed_consort_diagram <- function(analytic, final_period = "12 Month", definitive_event = "Definitive Fixation Complete",
                                   status_from_followup = FALSE){
  confirm_stability_of_related_visual('consort_diagram', '71a26223875664226dc416bfb4801add')
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("treatment_arm", "screened", "ineligible", "eligible", "refused", "consented", 
                           "randomized", "enrolled", "adjudicated_discontinued", "completed", "not_completed", 
                           "not_expected", "active", "missed_final_followup", "incomplete_final_followup", "time_zero"), 
    example_types = c("TreatmentArm", rep("Boolean", 14), "Date"))
  
  if(status_from_followup){
    analytic <- consort_status_from_followup(analytic, final_period)
  }
  
  count_true <- function(x) sum(x %in% TRUE)
  
  screened_df <- analytic %>% filter(screened %in% TRUE)
  eligible_df <- screened_df %>% filter(eligible %in% TRUE)
  refused <- count_true(eligible_df$refused)
  consented <- count_true(eligible_df$consented[!eligible_df$refused %in% TRUE])
  not_consented <- nrow(eligible_df) - (consented + refused)
  consented_df <- screened_df %>% filter(consented %in% TRUE)
  randomized_df <- consented_df %>% filter(randomized %in% TRUE)
  ed_consented <- count_true(consented_df$adjudicated_discontinued[!consented_df$randomized %in% TRUE])
  
  arms <- sort(unique(as.character(stats::na.omit(randomized_df$treatment_arm))))
  if(length(arms) != 2){
    stop(sprintf("expected exactly two treatment_arm levels among randomized participants, found %d (%s)",
                 length(arms), paste(arms, collapse = ", ")))
  }
  no_arm <- sum(is.na(randomized_df$treatment_arm))
  
  node <- function(id, x, y, label, height = 1){
    sprintf('%s [style="rounded,filled", fillcolor="#a4d3ee", pos="%s,%s!", shape=box, width=3.2, height=%s, label="%s"];',
            id, x, y, height, label)
  }
  n_line <- function(label, n) paste0(label, " (n=", n, ")")
  
  arm_column <- function(arm, id, x, side_x){
    arm_df <- randomized_df %>% filter(treatment_arm == arm)
    enrolled_df <- arm_df %>% filter(enrolled %in% TRUE)
    fu_df <- enrolled_df %>% filter(!is.na(time_zero))
    discontinued <- count_true(arm_df$adjudicated_discontinued)
    other <- sum(!arm_df$enrolled %in% TRUE & !arm_df$adjudicated_discontinued %in% TRUE)
    side <- n_line("Adjudicated Discontinued\\n(Randomized)", discontinued)
    if(other > 0) side <- paste0(side, "\\n", n_line("Not Enrolled, Other", other))
    
    c(node(paste0(id, "_arm"), x, 4, n_line(arm, nrow(arm_df))),
      node(paste0(id, "_side"), side_x, 4, side),
      node(paste0(id, "_enrolled"), x, 2, n_line("Eligible and Enrolled", nrow(enrolled_df))),
      node(paste0(id, "_tz"), x, 0, n_line(definitive_event, nrow(fu_df))),
      node(paste0(id, "_fu"), x, -2.4, height = 1.8, label = paste(
        n_line(paste(final_period, "Follow-Up Complete"), count_true(fu_df$completed)),
        n_line(paste(final_period, "Follow-Up Incomplete"), count_true(fu_df$incomplete_final_followup)),
        n_line("Missed", count_true(fu_df$missed_final_followup)),
        n_line("Not Completed", count_true(fu_df$not_completed)),
        n_line("Not Expected", count_true(fu_df$not_expected)),
        n_line("Active", count_true(fu_df$active)), sep = "\\n")),
      sprintf("randomized -> %s_arm", id),
      sprintf("%s_arm -> %s_side", id, id),
      sprintf("%s_arm -> %s_enrolled", id, id),
      sprintf("%s_enrolled -> %s_tz", id, id),
      sprintf("%s_tz -> %s_fu", id, id))
  }
  
  randomized_label <- n_line("Randomized", nrow(randomized_df))
  if(no_arm > 0) randomized_label <- paste0(randomized_label, "\\n", n_line("Arm Not Recorded", no_arm))
  
  graph <- c(
    "digraph g {",
    "graph [layout=neato, overlap=true, splines=polyline]",
    node("screened", 6, 12, n_line("Screened", nrow(screened_df))),
    node("ineligible", 11, 12, n_line("Ineligible", count_true(screened_df$ineligible))),
    node("eligible", 6, 10, n_line("Eligible", nrow(eligible_df))),
    node("refused", 11, 10, paste0(n_line("Not Consented", not_consented), "\\n", n_line("Refused", refused))),
    node("consented", 6, 8, n_line("Consented", consented)),
    node("ed_consented", 11, 8, n_line("Adjudicated Discontinued\\n(Consented)", ed_consented)),
    node("randomized", 6, 6, randomized_label),
    "screened -> eligible", "screened -> ineligible", "eligible -> refused", "eligible -> consented",
    "consented -> ed_consented", "consented -> randomized",
    arm_column(arms[1], "a", 3.5, -0.5),
    arm_column(arms[2], "b", 8.5, 12.5),
    "}")
  
  svg_content <- DiagrammeRsvg::export_svg(grViz(paste(graph, collapse = "\n")))
  temp_svg_path <- tempfile(fileext = ".svg")
  writeLines(svg_content, temp_svg_path)
  temp_png_path <- tempfile(fileext = ".png")
  rsvg::rsvg_png(temp_svg_path, temp_png_path, width = 1400)
  image_data <- base64enc::base64encode(temp_png_path)
  file.remove(c(temp_svg_path, temp_png_path))
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Consort Diagram by Treatment Arm" style="max-width: 100%%; width: 1200px;">', image_data)
  return(img_tag)
}
