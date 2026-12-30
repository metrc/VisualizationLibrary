#' DSMB Consort Diagram
#'
#' @description This function visualizes the categorical percentages of Study Status for any study, similar to the NSAID consort diagram, but with customization endpoints.
#' 
#' For other consort diagrams that may better fit your study, refer to: consort_diagram, consort_diagram_no_definitive_event, 
#' dsmb_consort_diagram, dsmb_consort_diagram_pre_no_def, dsmb_consort_diagram_pre_no_def_shifted_consent, 
#' dsmb_consort_diagram_pre_shifted_consent, dsmb_nsaid_consort_diagram. 
#'
#' @param analytic analytic data set that must include the following columns: screened, eligible, 
#' consented, refused, discontinued_pre_randomization, randomized, late_ineligible, enrolled, completed, 
#' not_completed, not_expected, active, missed_final_followup, incomplete_final_followup
#' @param not_enrolled_other a column in the dataset for cases that are eligible but not enrolled for 
#' reasons other than refusal (optional, if not given is the number of eligible minus consented minus
#' refused).
#' @param final_period string specifying the label for the completion status box. Defaults to "12-month".
#' @param late_inelgible construct used for the count in the late ineligible box
#' @param late_inelgible_str labels the not expected box as adjudicated
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' dsmb_consort_diagram("Replace with Analytic Tibble")
#' dsmb_consort_diagram("Replace with Analytic Tibble", late_ineligible = 'test', late_ineligible_str = "Test Column", 
#'   not_expected_adjudicated = TRUE)
#' 
dsmb_consort_diagram <- function(analytic, not_enrolled_other=NULL, final_period = '12 Month', late_ineligible="late_ineligible", 
                                 late_ineligible_str="Late Ineligible", not_expected_adjudicated=FALSE){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c('screened', 'eligible', 'consented', 'refused', 'discontinued_pre_randomization', 
                           'randomized', 'late_ineligible',
                           'enrolled', 'completed', 'not_completed', 'not_expected', 
                           'active', 'missed_final_followup', 'incomplete_final_followup', 'test'),
    example_types = c('Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 
                      'Boolean', 'Boolean',
                      'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean'))

  analytic <- analytic %>% 
  filter(screened == TRUE) 
  late_ineligible_var <- late_ineligible
  Screened <- sum(analytic$screened, na.rm=TRUE)
  Eligible <- sum(analytic$eligible, na.rm=TRUE)
  Consented <- sum(analytic %>% 
                     filter(eligible) %>% 
                     pull(consented), na.rm=TRUE)
  Refused <- sum(analytic %>% 
                   filter(eligible) %>% 
                   pull(refused), na.rm=TRUE)
  Disconintued_Pre <- sum(analytic %>% 
                            filter(eligible) %>% 
                            filter(consented) %>% 
                            pull(discontinued_pre_randomization), na.rm=TRUE)
  Randomized <- sum(analytic %>% 
                      filter(eligible) %>% 
                      filter(consented) %>% 
                      pull(randomized), na.rm=TRUE)
  Late_Ineligible <- sum(analytic %>% 
                           filter(eligible) %>% 
                           filter(consented) %>% 
                           pull(late_ineligible_var), na.rm=TRUE)
  Enrolled <- sum(analytic %>% 
                    filter(eligible) %>% 
                    filter(consented) %>% 
                    filter(randomized) %>% 
                    pull(enrolled), na.rm=TRUE)
  Ineligible <- Screened - Eligible
  if(is.null(not_enrolled_other)){
    Not_Enrolled_Other <- Eligible - Consented - Refused
  } else{
    temp <- analytic %>% 
      filter(eligible)
    Not_Enrolled_Other <- sum(temp[[not_enrolled_other]], na.rm=TRUE)
  }
  
  en_df <- analytic %>% 
    filter(eligible) %>% 
    filter(consented) %>% 
    filter(randomized) %>%
    filter(enrolled)
  
  complete <- sum(en_df$completed, na.rm = TRUE)
  not_complete <- sum(en_df$not_completed, na.rm = TRUE)
  missed <- sum(en_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(en_df$incomplete_final_followup, na.rm = TRUE)
  active <- sum(en_df$active, na.rm = TRUE)
  not_expected <- sum(en_df$not_expected, na.rm = TRUE)
  if(not_expected_adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      start [style="rounded,filled", fillcolor="#ccccff", pos="5,12!", shape = box, width=2.4, height=1, label = "Screened (n=',Screened,')"];
      elig [style="rounded,filled", fillcolor="#ccccff", pos="5,10!", shape = box, width=2.4, height=1, label = "Eligible (n=',Eligible,')"];
      cons [style="rounded,filled", fillcolor="#ccccff", pos="5,8!", shape = box, width=2.4, height=1, label = "Consented (n=',Consented,')"];
      pre_rand [style="rounded,filled", fillcolor="#ccccff", pos="9,8!", shape = box, width=2.4, height=1, label = "Discontinued (n=',Disconintued_Pre,')"];

      rand [style="rounded,filled", fillcolor="#ccccff", pos="5,6!", shape = box, width=2.4, height=1, label = "Randomized (n=',Randomized,')"];
      late_inelig [style="rounded,filled", fillcolor="#ccccff", pos="9,6!", shape = box, width=2.4, height=1, label = "',late_ineligible_str,', (n=',Late_Ineligible,')"];
      
      enrolled [style="rounded,filled", fillcolor="#ccccff", pos="5,4!", shape = box, width=2.4, height=1, label = "Enrolled (n=',Enrolled,')"];
      
      ineligible [style="rounded,filled", fillcolor="#ccccff", pos="9,12!", shape = box, width=2.4, height=1, label = "Ineligible (n=',Ineligible,')"];
      refused [style="rounded,filled", fillcolor="#ccccff", pos="9,10!", shape = box, width=2.4, height=1, label = "Refused (n=',Refused,')"];
      
      not_enrolled [style="rounded,filled", fillcolor="#ccccff", pos="1,10!", shape = box, width=2.4, height=1, label = "Not Enrolled Other (n=',Not_Enrolled_Other,')"];

      active [style="rounded,filled", fillcolor="#ccccff", pos="1,2!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#ccccff", pos="5,2!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#ccccff", pos="9,2!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];
      
      # Relationships
      start -> elig
      start -> ineligible
      elig -> cons
      elig -> refused
      elig -> not_enrolled
      cons -> rand
      cons -> pre_rand
      rand -> enrolled
      rand -> late_inelig
      enrolled -> active
      enrolled -> not_expected
      enrolled -> fu_complete
      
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


#' DSMB NSAID Consort Diagram
#'
#' @description This function visualizes the categorical percentages of Study Status
#' for the NSAID study
#' 
#' For other consort diagrams that may better fit your study, refer to: consort_diagram, consort_diagram_no_definitive_event, 
#' dsmb_consort_diagram, dsmb_consort_diagram_pre_no_def, dsmb_consort_diagram_pre_no_def_shifted_consent, 
#' dsmb_consort_diagram_pre_shifted_consent, dsmb_nsaid_consort_diagram. 
#'
#' @param analytic This is the analytic data set that must include screened, eligible, 
#' consented, not_consented, randomized, enrolled, refused, df_surg_completed, completed, 
#' not_completed, not_expected, active, missed_final_followup, incomplete_final_followup,
#' adjudicated_discontinued
#' @param final_period Defaults to 12 Month
#' @param definitive_event Event either DF or DWC
#' @param not_expected_adjudicated whether to note that the Not Expected was adjudicated
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' dsmb_nsaid_consort_diagram("Replace with Analytic Tibble")
#' 
dsmb_nsaid_consort_diagram <- function(analytic, final_period="12 Month", not_expected_adjudicated=TRUE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("screened", "eligible", "adjudicated_discontinued",
                           "consented", "not_consented", "randomized", "enrolled", "refused", 
                           "df_surg_completed", "completed", 
                           "not_completed", "not_expected", "active", "missed_final_followup", 
                           "incomplete_final_followup"),
    example_types = c("Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean"))
  
  analytic <- analytic %>% 
    filter(screened == TRUE) 
  
  Screened <- sum(analytic$screened, na.rm=TRUE)
  Eligible <- sum(analytic$eligible, na.rm=TRUE)
  Ineligible <- Screened - Eligible
  
  Consented <- sum(analytic %>% 
                     filter(eligible) %>% 
                     pull(consented), na.rm=TRUE)
  Refused <- sum(analytic %>% 
                   filter(eligible) %>% 
                   pull(refused), na.rm=TRUE)
  Not_Consented <- sum(analytic %>% 
                         filter(eligible) %>% 
                         pull(not_consented), na.rm=TRUE)
  Consented <- sum(analytic %>% 
                     filter(eligible) %>% 
                     pull(consented), na.rm=TRUE)
  
  Randomized <- sum(analytic %>% 
                      filter(eligible) %>% 
                      filter(consented) %>% 
                      pull(randomized), na.rm=TRUE)
  
  Enrolled <- sum(analytic %>% 
                    filter(eligible) %>% 
                    filter(consented) %>% 
                    filter(randomized) %>% 
                    pull(enrolled), na.rm=TRUE)
  Adjudicated_Discontinuation <- sum(analytic %>% 
                                       filter(eligible) %>% 
                                       filter(consented) %>% 
                                       filter(randomized) %>%
                                       pull(adjudicated_discontinued), na.rm=TRUE)
  Definitive_Fixation_Complete <- sum(analytic %>% 
                                        filter(eligible) %>% 
                                        filter(consented) %>% 
                                        filter(randomized) %>%
                                        filter(enrolled) %>% 
                                        pull(df_surg_completed), na.rm=TRUE)
  
  fu_df <- analytic %>% 
    filter(eligible) %>% 
    filter(consented) %>% 
    filter(randomized) %>%
    filter(enrolled) %>% 
    filter(df_surg_completed)
  
  complete <- sum(fu_df$completed, na.rm = TRUE)
  not_complete <- sum(fu_df$not_completed, na.rm = TRUE)
  missed <- sum(fu_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(fu_df$incomplete_final_followup, na.rm = TRUE)
  active <- sum(fu_df$active, na.rm = TRUE)
  not_expected <- sum(fu_df$not_expected, na.rm = TRUE)
  if(not_expected_adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  
  NSAID_consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      screened [style="rounded,filled", fillcolor="#ccccff", pos="5,12!", shape = box, width=2.4, height=1, label = "Screened (n=',Screened,')"];
      ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,12!", shape = box, width=2.4, height=1, label = "Ineligible (n=',Ineligible,')"];
      eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,10!", shape = box, width=2.4, height=1, label = "Eligible (n=',Eligible,')"];
      
      refused [style="rounded,filled", fillcolor="#ccccff", pos="10,10!", shape = box, width=2.4, height=1, label = "Not Consented (n=',Not_Consented,')\nRefused (n=',Refused,')"];

      cons [style="rounded,filled", fillcolor="#ccccff", pos="5,8!", shape = box, width=2.4, height=1, label = "Consented (n=',Consented,')"];

      rand [style="rounded,filled", fillcolor="#ccccff", pos="5,6!", shape = box, width=2.4, height=1, label = "Randomized (n=',Randomized,')"];
      
      enrolled [style="rounded,filled", fillcolor="#ccccff", pos="5,4!", shape = box, width=2.4, height=1, label = "Eligible and Enrolled (n=',Enrolled,')"];
      discon [style="rounded,filled", fillcolor="#ccccff", pos="10,6!", shape = box, width=2.4, height=1, label = "Adjudicated Discontinued (n=',Adjudicated_Discontinuation,')"];

      compl [style="rounded,filled", fillcolor="#ccccff", pos="5,2!", shape = box, width=2.4, height=1, label = "Definitive Fixation Complete (n=',Definitive_Fixation_Complete,')"];
      
      active [style="rounded,filled", fillcolor="#ccccff", pos="0,0!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#ccccff", pos="5,0!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#ccccff", pos="10,0!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];
      
      # Relationships
      screened -> eligible
      screened -> ineligible
      eligible -> cons
      cons -> rand
      rand -> discon
      eligible -> refused
      rand -> enrolled
      enrolled -> compl
      compl -> active
      compl -> not_expected
      compl -> fu_complete
      
    }
  '))
  svg_content <- DiagrammeRsvg::export_svg(NSAID_consort_diagram)
  temp_svg_path <- tempfile(fileext = ".svg")
  writeLines(svg_content, temp_svg_path)
  temp_png_path <- tempfile(fileext = ".png")
  rsvg::rsvg_png(temp_svg_path, temp_png_path, width = 1200, height = 1200)
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Consort Diagram" style="max-width: 100%%; width: 1200px;">', image_data)
  file.remove(c(temp_svg_path, temp_png_path))
  return(img_tag)
}


#' DSMB consort diagram with pre-screening and no definitive event
#'
#' @description 
#' Visualizes the counts of different study statuses, including prescreening statuses. The diagram works
#' from the final_followup constructs rather than any df ones.
#' 
#' See dsmb_consort_diagram and consort_diagram for similar options.
#'
#' @param analytic This is the analytic data set that must include pre_screened, pre_eligible, pre_ineligible, 
#' screened, eligible, ineligible, consented, not_consented, randomized, enrolled, refused, completed, 
#' not_completed, not_expected, active, missed_final_followup, incomplete_final_followup
#' @param final_period label of the final period
#' @param adjudicated visual option to say that discontinuation was adjudicated, defaults to false
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' dsmb_consort_diagram_pre_no_def("Replace with Analytic Tibble")
#' dsmb_consort_diagram_pre_no_def("Replace with Analytic Tibble", final_period = '3 Month', adjudicated = TRUE)
#' 
dsmb_consort_diagram_pre_no_def <- function(analytic, final_period="12 Month", adjudicated=FALSE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("screened", "ineligible", "eligible", "refused", "consented", 
                           "randomized", "enrolled", "adjudicated_discontinued", "not_consented",
                           "completed", "safety_set", "exclusive_safety_set", "not_completed", 
                           "not_expected", "active", "missed_final_followup", "incomplete_final_followup", 
                           "pre_screened", "pre_eligible", "pre_ineligible",
                           "discontinued"), 
    example_types = c("Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean"))
  
  pre_analytic <- analytic
  
  pre_Screened <- sum(pre_analytic$pre_screened, na.rm=TRUE)
  pre_Eligible <- sum(pre_analytic$pre_eligible, na.rm=TRUE)
  pre_Ineligible <- sum(pre_analytic$pre_ineligible, na.rm=TRUE)
  
  analytic <- analytic %>% 
    filter(screened == TRUE) 
  
  Screened <- sum(analytic$screened, na.rm=TRUE)
  Eligible <- sum(analytic$eligible, na.rm=TRUE)
  Ineligible <- sum(analytic$ineligible, na.rm=TRUE)
  
  Consented <- sum(analytic %>% 
                     filter(eligible) %>% 
                     pull(consented), na.rm=TRUE)
  Refused <- sum(analytic %>% 
                   filter(eligible) %>% 
                   pull(refused), na.rm=TRUE)
  Not_Consented <- sum(analytic %>% 
                         filter(eligible) %>% 
                         pull(not_consented), na.rm=TRUE)
  Consented <- sum(analytic %>% 
                     filter(eligible) %>% 
                     pull(consented), na.rm=TRUE)
  
  Randomized <- sum(analytic %>% 
                      filter(eligible) %>% 
                      filter(consented) %>% 
                      pull(randomized), na.rm=TRUE)
  
  Enrolled <- sum(analytic %>% 
                    filter(eligible) %>% 
                    filter(consented) %>% 
                    filter(randomized) %>% 
                    pull(enrolled), na.rm=TRUE)
  if(adjudicated){
    Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(randomized) %>%
                             pull(adjudicated_discontinued), na.rm=TRUE)
  } else{
    Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(randomized) %>%
                             pull(discontinued), na.rm=TRUE)
  }
  
  
  fu_df <- analytic %>% 
    filter(eligible) %>% 
    filter(consented) %>% 
    filter(randomized) %>%
    filter(enrolled)
  
  complete <- sum(fu_df$completed, na.rm = TRUE)
  not_complete <- sum(fu_df$not_completed, na.rm = TRUE)
  missed <- sum(fu_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(fu_df$incomplete_final_followup, na.rm = TRUE)
  active <- sum(fu_df$active, na.rm = TRUE)
  not_expected <- sum(fu_df$not_expected, na.rm = TRUE)
  if(adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  if(adjudicated){
    disc_str= "Adjudicated Discontinued"
  } else{
    disc_str= "Discontinued"
  }
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      pre_screened [style="rounded,filled", fillcolor="#ccccff", pos="5,14!", shape = box, width=2.4, height=1, label = "Pre-Screened (n=',pre_Screened,')"];
      pre_ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,14!", shape = box, width=2.4, height=1, label = "Pre-Ineligible (n=',pre_Ineligible,')"];
      pre_eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,12!", shape = box, width=2.4, height=1, label = "Pre-Eligible (n=',pre_Eligible,')"];
      
      screened [style="rounded,filled", fillcolor="#ccccff", pos="5,10!", shape = box, width=2.4, height=1, label = "Screened (n=',Screened,')"];
      ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,10!", shape = box, width=2.4, height=1, label = "Ineligible (n=',Ineligible,')"];
      eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,8!", shape = box, width=2.4, height=1, label = "Eligible (n=',Eligible,')"];
      
      refused [style="rounded,filled", fillcolor="#ccccff", pos="10,8!", shape = box, width=2.4, height=1, label = "Not Consented (n=',Not_Consented,')\nRefused (n=',Refused,')"];

      cons [style="rounded,filled", fillcolor="#ccccff", pos="5,6!", shape = box, width=2.4, height=1, label = "Consented (n=',Consented,')"];

      rand [style="rounded,filled", fillcolor="#ccccff", pos="5,4!", shape = box, width=2.4, height=1, label = "Randomized (n=',Randomized,')"];
      
      enrolled [style="rounded,filled", fillcolor="#ccccff", pos="5,2!", shape = box, width=2.4, height=1, label = "Eligible and Enrolled (n=',Enrolled,')"];
      discon [style="rounded,filled", fillcolor="#ccccff", pos="10,4!", shape = box, width=2.4, height=1, label = "',disc_str,' (n=',Discontinuation,')"];

      active [style="rounded,filled", fillcolor="#ccccff", pos="0,0!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#ccccff", pos="5,0!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#ccccff", pos="10,0!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];
      
      # Relationships
      pre_screened -> pre_eligible
      pre_screened -> pre_ineligible
      pre_eligible -> screened
      screened -> eligible
      screened -> ineligible
      eligible -> cons
      cons -> rand
      rand -> discon
      eligible -> refused
      rand -> enrolled
      enrolled -> active
      enrolled -> not_expected
      enrolled -> fu_complete
      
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



#' DSMB consort diagram with pre-screening and no definitive event
#'
#' @description 
#' Visualizes the counts of different study statuses, including prescreening statuses. The diagram works
#' from the final_followup constructs rather than any df ones.
#' 
#' See dsmb_consort_diagram and consort_diagram for similar options.
#'
#' @param analytic This is the analytic data set that must include pre_screened, pre_eligible, pre_ineligible, 
#' screened, eligible, ineligible, consented, not_consented, randomized, enrolled, refused, completed, 
#' not_completed, not_expected, active, missed_final_followup, incomplete_final_followup
#' @param missing_post_consent_check construct name for missing post event check
#' @param missing_post_consent_check_label label for post missing event check
#' @param post_consent_check construct name for post event check
#' @param post_consent_check_label label for post event check
#' @param post_consent_eligible construct name for post event eligible
#' @param post_consent_eligible_label label for post event eligible
#' @param post_consent_ineligible construct name for post event ineligible
#' @param post_consent_ineligible_label label for post event ineligible
#' @param final_period label of the final period
#' @param adjudicated visual option to say that discontinuation was adjudicated, defaults to false
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' dsmb_consort_diagram_pre_post_consent_check("Replace with Analytic Tibble", "pre_eligible_not_continue", "Pre Eligible Not Continuing", "missing_double_check", "Missing Double Check", "not_started_post_consent_check", "Not Started Double Check", "late_post_consent_check", "Late Double Check", "post_consent_check", "Post Consent Check", "post_consent_eligible", "Post Consent Eligible", "post_consent_ineligible", "Post Consent Ineligible", final_period = '3 Month', adjudicated = TRUE)
#' 
dsmb_consort_diagram_pre_post_consent_check <- function(analytic, pre_eligible_not_continuing, pre_eligible_not_continuing_label,
 missing_post_consent_check, missing_post_consent_check_label, not_started_post_consent_check, not_started_post_consent_check_label,
 late_post_consent_check, late_post_consent_check_label, post_consent_check, post_consent_check_label,
 post_consent_eligible, post_consent_eligible_label, post_consent_ineligible, post_consent_ineligible_label, final_period="12 Month", adjudicated=FALSE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("screened", "ineligible", "eligible",
                           "refused", "consented", "pre_eligible_not_continue", "not_started_double_check", "late_double_check",
                           "randomized", "enrolled", "adjudicated_discontinued", "not_consented",
                           "completed", "safety_set", "exclusive_safety_set", "not_completed", 
                           "not_expected", "active", "missed_final_followup", "incomplete_final_followup", 
                           "pre_screened", "pre_eligible", "pre_ineligible",
                           "discontinued", "double_check", "double_check_eligible", "double_check_ineligible", "missing_double_check"), 
    example_types = c("Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean"))

  # rename constructs by variable column names (won't necessarily be called that in the data so we need to rename them using the variable column names in dplyr)
  analytic <- analytic %>% 
    rename(missing_double_check = {{missing_post_consent_check}},
           double_check = {{post_consent_check}},
           double_check_eligible = {{post_consent_eligible}},
           double_check_ineligible = {{post_consent_ineligible}},
           pre_eligible_not_continue = {{pre_eligible_not_continuing}},
           not_started_double_check = {{not_started_post_consent_check}},
           late_double_check = {{late_post_consent_check}}) 
  
  pre_analytic <- analytic
  
  pre_Screened <- sum(pre_analytic$pre_screened, na.rm=TRUE)
  pre_Eligible <- sum(pre_analytic$pre_eligible, na.rm=TRUE)
  pre_Ineligible <- sum(pre_analytic$pre_ineligible, na.rm=TRUE)
  pre_eligible_not_continue <- sum(pre_analytic %>% filter(pre_eligible) %>% pull(pre_eligible_not_continue), na.rm=TRUE)
  
  analytic <- analytic %>% 
    filter(screened == TRUE) 
  
  Screened <- sum(analytic$screened, na.rm=TRUE)
  Eligible <- sum(analytic$eligible, na.rm=TRUE)
  Ineligible <- sum(analytic$ineligible, na.rm=TRUE)
  
  Consented <- sum(analytic %>% 
                     filter(eligible) %>% 
                     pull(consented), na.rm=TRUE)
  Refused <- sum(analytic %>% 
                   filter(eligible) %>% 
                   pull(refused), na.rm=TRUE)
  Not_Consented <- sum(analytic %>% 
                         filter(eligible) %>% 
                         pull(not_consented), na.rm=TRUE)
  Consented <- sum(analytic %>% 
                     filter(eligible) %>% 
                     pull(consented), na.rm=TRUE)

  missing_post_consent_check <- sum(analytic %>% 
                                      filter(eligible) %>% 
                                      filter(consented) %>% 
                                      pull(missing_double_check), na.rm=TRUE)

  not_started_post_consent_check <- sum(analytic %>% 
                                      filter(eligible) %>% 
                                      filter(consented) %>% 
                                      pull(not_started_double_check), na.rm=TRUE)

  late_post_consent_check <- sum(analytic %>% 
                                      filter(eligible) %>% 
                                      filter(consented) %>% 
                                      pull(late_double_check), na.rm=TRUE)                         

  post_consent_check <- sum(analytic %>% 
                              filter(eligible) %>% 
                              filter(consented) %>% 
                              pull(double_check), na.rm=TRUE)
  post_consent_eligible <- sum(analytic %>% 
                                 filter(eligible) %>% 
                                 filter(consented) %>% 
                                 filter(double_check) %>% 
                                 pull(double_check_eligible), na.rm=TRUE)
  Randomized <- sum(analytic %>% 
                      filter(eligible) %>% 
                      filter(consented) %>% 
                      filter(double_check) %>% 
                      filter(double_check_eligible) %>% 
                      pull(randomized), na.rm=TRUE)
  
  Enrolled <- sum(analytic %>% 
                    filter(eligible) %>% 
                    filter(consented) %>% 
                    filter(double_check) %>% 
                    filter(double_check_eligible) %>% 
                    filter(randomized) %>% 
                    pull(enrolled), na.rm=TRUE)
  if(adjudicated){
    Post_Randomization_Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(double_check) %>% 
                             filter(double_check_eligible) %>% 
                             filter(randomized) %>%
                             pull(adjudicated_discontinued), na.rm=TRUE)

    Pre_Randomization_Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(!randomized|is.na(randomized)) %>%
                             pull(adjudicated_discontinued), na.rm=TRUE)
    
    post_consent_ineligible <- sum(analytic %>% 
                                     filter(eligible) %>% 
                                     filter(consented) %>% 
                                     filter(double_check) %>% 
                                     filter(!adjudicated_discontinued|is.na(adjudicated_discontinued)) %>% 
                                     pull(double_check_ineligible), na.rm=TRUE)
  } else{
    Post_Randomization_Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(double_check) %>% 
                             filter(double_check_eligible) %>% 
                             filter(randomized) %>%
                             pull(discontinued), na.rm=TRUE)

    Pre_Randomization_Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(!randomized|is.na(randomized)) %>%
                             pull(discontinued), na.rm=TRUE)
    
    post_consent_ineligible <- sum(analytic %>% 
                                     filter(eligible) %>% 
                                     filter(consented) %>% 
                                     filter(double_check) %>% 
                                     filter(!discontinued|is.na(discontinued)) %>% 
                                     pull(double_check_ineligible), na.rm=TRUE)
  }
  
  
  fu_df <- analytic %>% 
    filter(eligible) %>% 
    filter(consented) %>% 
    filter(double_check) %>% 
    filter(double_check_eligible) %>% 
    filter(randomized) %>%
    filter(enrolled)
  
  complete <- sum(fu_df$completed, na.rm = TRUE)
  not_complete <- sum(fu_df$not_completed, na.rm = TRUE)
  missed <- sum(fu_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(fu_df$incomplete_final_followup, na.rm = TRUE)
  active <- sum(fu_df$active, na.rm = TRUE)
  not_expected <- sum(fu_df$not_expected, na.rm = TRUE)
  if(adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  if(adjudicated){
    disc_str= "Adjudicated Discontinued"
  } else{
    disc_str= "Discontinued"
  }
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      pre_screened [style="rounded,filled", fillcolor="#ccccff", pos="5,18!", shape = box, width=2.4, height=1, label = "Pre-Screened (n=',pre_Screened,')"];
      pre_ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,18!", shape = box, width=2.4, height=1, label = "Pre-Ineligible (n=',pre_Ineligible,')"];
      pre_eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,16!", shape = box, width=2.4, height=1, label = "Pre-Eligible (n=',pre_Eligible,')"];
      pre_eligible_not_continue [style="rounded,filled", fillcolor="#ccccff", pos="10,16!", shape = box, width=2.4, height=1, label = "',pre_eligible_not_continuing_label,' (n=',pre_eligible_not_continue,')"];
      
      screened [style="rounded,filled", fillcolor="#ccccff", pos="5,14!", shape = box, width=2.4, height=1, label = "Screened (n=',Screened,')"];
      ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,14!", shape = box, width=2.4, height=1, label = "Ineligible (n=',Ineligible,')"];
      eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,12!", shape = box, width=2.4, height=1, label = "Eligible (n=',Eligible,')"];
      
      refused [style="rounded,filled", fillcolor="#ccccff", pos="10,12!", shape = box, width=2.4, height=1, label = "Not Consented (n=',Not_Consented,')\nRefused (n=',Refused,')"];

      cons [style="rounded,filled", fillcolor="#ccccff", pos="5,10!", shape = box, width=2.4, height=1, label = "Consented (n=',Consented,')"];

      missing_post_consent_check [style="rounded,filled", fillcolor="#ccccff", pos="10,10!", shape = box, width=2.4, height=1, label = "Pre Randomization\n',disc_str,' (n=',Pre_Randomization_Discontinuation,')\n',missing_post_consent_check_label,' (n=',missing_post_consent_check,')\n',not_started_post_consent_check_label,' (n=',not_started_post_consent_check,')\n',late_post_consent_check_label,' (n=',late_post_consent_check,')"];

      post_consent_check [style="rounded,filled", fillcolor="#ccccff", pos="5,8!", shape = box, width=2.4, height=1, label = "',post_consent_check_label,' (n=',post_consent_check,')"];
      post_consent_eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,6!", shape = box, width=2.4, height=1, label = "',post_consent_eligible_label,' (n=',post_consent_eligible,')"];
      
      post_consent_ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,8!", shape = box, width=2.4, height=1, label = "',post_consent_ineligible_label,' (n=',post_consent_ineligible,')"];
      
      rand [style="rounded,filled", fillcolor="#ccccff", pos="5,4!", shape = box, width=2.4, height=1, label = "Randomized (n=',Randomized,')"];
      
      enrolled [style="rounded,filled", fillcolor="#ccccff", pos="5,2!", shape = box, width=2.4, height=1, label = "Eligible and Enrolled (n=',Enrolled,')"];
      post_randomization_discontinuation [style="rounded,filled", fillcolor="#ccccff", pos="10,4!", shape = box, width=2.4, height=1, label = "',disc_str,' (n=',Post_Randomization_Discontinuation,')"];

      active [style="rounded,filled", fillcolor="#ccccff", pos="0,0!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#ccccff", pos="5,0!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#ccccff", pos="10,0!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];
      
      # Relationships
      pre_screened -> pre_eligible
      pre_screened -> pre_ineligible
      pre_eligible -> pre_eligible_not_continue
      pre_eligible -> screened
      screened -> eligible
      screened -> ineligible
      eligible -> cons
      eligible -> refused
      cons -> missing_post_consent_check
      cons -> post_consent_check
      post_consent_check -> post_consent_eligible
      post_consent_check -> post_consent_ineligible
      post_consent_eligible -> rand
      rand -> post_randomization_discontinuation
      rand -> enrolled
      enrolled -> active
      enrolled -> not_expected
      enrolled -> fu_complete
      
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


#' DSMB Consort Diagram With Pre Screened and No Definitive Event
#'
#' @description This function visualizes the categorical percentages of Study Status
#' 
#' For other consort diagrams that may better fit your study, refer to: consort_diagram, consort_diagram_no_definitive_event, 
#' dsmb_consort_diagram, dsmb_consort_diagram_pre_no_def, dsmb_consort_diagram_pre_no_def_shifted_consent, 
#' dsmb_consort_diagram_pre_shifted_consent, dsmb_nsaid_consort_diagram. 
#'
#' @param analytic analytic data set that must include pre_screened, pre_eligible, screened, eligible,
#' consented, not_consented, randomized, enrolled, refused, completed, not_completed, not_expected, active, missed_final_followup, incomplete_final_followup
#' @param final_period labels the final follow-up period box, defaults to "12 Month"
#' @param adjudicated whether to use construct adjudicated_discontinued instead of discontinued and 
#' labels it as such
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' dsmb_consort_diagram_pre_no_def_shifted_consent("Replace with Analytic Tibble")
#' 
dsmb_consort_diagram_pre_no_def_shifted_consent <- function(analytic, final_period="12 Month", adjudicated=FALSE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("screened", "ineligible", "eligible", "refused", "consented", 
                           "randomized", "enrolled", "adjudicated_discontinued", "not_consented",
                           "completed", "safety_set", "exclusive_safety_set", "not_completed", 
                           "not_expected", "active", "missed_final_followup", "incomplete_final_followup", 
                           "time_zero", "pre_screened", "pre_eligible", "pre_ineligible",
                           "discontinued"), 
    example_types = c("Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Boolean", "Boolean", "Date", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean"))
  
  pre_analytic <- analytic %>% 
    filter(pre_screened == TRUE)
  
  pre_Screened <- sum(pre_analytic$pre_screened, na.rm=TRUE)
  pre_Eligible <- sum(pre_analytic$pre_eligible, na.rm=TRUE)
  pre_Ineligible <- pre_Screened - pre_Eligible
  
  Consented <- sum(pre_analytic %>% 
                     filter(pre_eligible) %>% 
                     pull(consented), na.rm=TRUE)
  
  Not_Consented <- sum(pre_analytic %>% 
                         filter(pre_eligible) %>% 
                         pull(not_consented), na.rm=TRUE)
  
  Refused <- sum(pre_analytic %>% 
                   filter(eligible) %>% 
                   pull(refused), na.rm=TRUE)
  
  analytic <- analytic %>% 
    filter(screened == TRUE & consented==TRUE) 
  
  Screened <- sum(analytic$screened, na.rm=TRUE)
  Eligible <- sum(analytic$eligible, na.rm=TRUE)
  Ineligible <- Screened - Eligible
  
  Randomized <- sum(analytic %>% 
                      filter(eligible) %>% 
                      filter(consented) %>% 
                      pull(randomized), na.rm=TRUE)
  
  Enrolled <- sum(analytic %>% 
                    filter(eligible) %>% 
                    filter(consented) %>% 
                    filter(randomized) %>% 
                    pull(enrolled), na.rm=TRUE)
  if(adjudicated){
    Discontinuation <- sum(analytic %>% 
                                         filter(eligible) %>% 
                                         filter(consented) %>% 
                                         filter(randomized) %>%
                                         pull(adjudicated_discontinued), na.rm=TRUE)
  } else{
    Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(randomized) %>%
                             pull(discontinued), na.rm=TRUE)
  }

  
  fu_df <- analytic %>% 
    filter(eligible) %>% 
    filter(consented) %>% 
    filter(randomized) %>%
    filter(enrolled)
  
  complete <- sum(fu_df$completed, na.rm = TRUE)
  not_complete <- sum(fu_df$not_completed, na.rm = TRUE)
  missed <- sum(fu_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(fu_df$incomplete_final_followup, na.rm = TRUE)
  active <- sum(fu_df$active, na.rm = TRUE)
  not_expected <- sum(fu_df$not_expected, na.rm = TRUE)
  if(adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  if(adjudicated){
    disc_str= "Adjudicated Discontinued"
  } else{
    disc_str= "Discontinued"
  }
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      pre_screened [style="rounded,filled", fillcolor="#ccccff", pos="5,14!", shape = box, width=2.4, height=1, label = "Pre-Screened (n=',pre_Screened,')"];
      pre_ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,14!", shape = box, width=2.4, height=1, label = "Pre-Ineligible (n=',pre_Ineligible,')"];
      pre_eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,12!", shape = box, width=2.4, height=1, label = "Pre-Eligible (n=',pre_Eligible,')"];
      
      refused [style="rounded,filled", fillcolor="#ccccff", pos="10,12!", shape = box, width=2.4, height=1, label = "Not Consented (n=',Not_Consented,')\nRefused (n=',Refused,')"];

      cons [style="rounded,filled", fillcolor="#ccccff", pos="5,10!", shape = box, width=2.4, height=1, label = "Consented (n=',Consented,')"];
      
      screened [style="rounded,filled", fillcolor="#ccccff", pos="5,8!", shape = box, width=2.4, height=1, label = "Screened (n=',Screened,')"];
      ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,8!", shape = box, width=2.4, height=1, label = "Ineligible (n=',Ineligible,')"];
      eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,6!", shape = box, width=2.4, height=1, label = "Eligible (n=',Eligible,')"];
      
      rand [style="rounded,filled", fillcolor="#ccccff", pos="5,4!", shape = box, width=2.4, height=1, label = "Randomized (n=',Randomized,')"];
      
      enrolled [style="rounded,filled", fillcolor="#ccccff", pos="5,2!", shape = box, width=2.4, height=1, label = "Eligible and Enrolled (n=',Enrolled,')"];
      discon [style="rounded,filled", fillcolor="#ccccff", pos="10,4!", shape = box, width=2.4, height=1, label = "',disc_str,' (n=',Discontinuation,')"];

      active [style="rounded,filled", fillcolor="#ccccff", pos="0,0!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#ccccff", pos="5,0!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#ccccff", pos="10,0!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];
      
      # Relationships
      pre_screened -> pre_eligible
      pre_screened -> pre_ineligible
      pre_eligible -> cons
      pre_eligible -> refused
      cons -> screened
      screened -> eligible
      screened -> ineligible
      eligible -> rand
      rand -> enrolled
      rand -> discon
      enrolled -> active
      enrolled -> not_expected
      enrolled -> fu_complete
      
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


#' DSMB Consort Diagram With Pre Screened and No Definitive Event and with the Consented Group moved up
#'
#' @description 
#' Visualizes all counts of study statuses.
#' 
#' Very similar to dsmb_consort_diagram_pre_no_def except the consented group is before screened in the
#' chain of study statuses.
#'
#' @param analytic analytic data set that must include pre_screened, pre_eligible, screened, eligible,
#' consented, not_consented, randomized, enrolled, refused, completed, not_completed, not_expected, active, missed_final_followup, incomplete_final_followup
#' @param final_period visual option to name the last followup period
#' @param adjudicated visual option to show that discontinuation was adjudicated
#' @param definitive_event label for the definitive event
#' @param pre_screened_name label for pre-screened
#' @param screened_name label for screened
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' dsmb_consort_diagram_pre_shifted_consent("Replace with Analytic Tibble")
#' dsmb_consort_diagram_pre_shifted_consent("Replace with Analytic Tibble", definitive_event = 'TEST')
#' 
dsmb_consort_diagram_pre_shifted_consent <- function(analytic, final_period="12 Month", adjudicated=FALSE, definitive_event = "Nerve Surgery", pre_screened_name = NULL, screened_name = NULL){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c('pre_screened', 'pre_eligible', 'screened', 'eligible', 'consented', 'not_consented', 
                           'randomized', 'enrolled', 'refused', 'completed', 'not_completed', 'not_expected', 
                           'active', 'missed_final_followup', 'incomplete_final_followup', 'discontinued',
                           'time_zero', 'incomplete'),
    example_types = c('Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean',
                      'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean', 'Boolean',
                      'Date', 'Boolean'))

  pre_analytic <- analytic %>% 
    filter(pre_screened == TRUE)
  
  pre_Screened <- sum(pre_analytic$pre_screened, na.rm=TRUE)
  pre_Eligible <- sum(pre_analytic$pre_eligible, na.rm=TRUE)
  pre_Ineligible <- pre_Screened - pre_Eligible
  
  Consented <- sum(pre_analytic %>% 
                     filter(pre_eligible) %>% 
                     pull(consented), na.rm=TRUE)
  
  Not_Consented <- sum(pre_analytic %>% 
                         filter(pre_eligible) %>% 
                         pull(not_consented), na.rm=TRUE)
  
  Refused <- sum(pre_analytic %>% 
                   filter(pre_eligible) %>% 
                   pull(refused), na.rm=TRUE)
  
  analytic <- analytic %>% 
    filter(screened == TRUE) 
  
  Screened <- sum(analytic$screened, na.rm=TRUE)
  Eligible <- sum(analytic$eligible, na.rm=TRUE)
  Ineligible <- Screened - Eligible
  
  
  Randomized <- sum(analytic %>% 
                      filter(eligible) %>% 
                      filter(consented) %>% 
                      pull(randomized), na.rm=TRUE)
  
  Enrolled <- sum(analytic %>% 
                    filter(eligible) %>% 
                    filter(consented) %>% 
                    filter(randomized) %>% 
                    pull(enrolled), na.rm=TRUE)
  if(adjudicated){
    Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(randomized) %>%
                             pull(adjudicated_discontinued), na.rm=TRUE)
  } else{
    Discontinuation <- sum(analytic %>% 
                             filter(eligible) %>% 
                             filter(consented) %>% 
                             filter(randomized) %>%
                             pull(discontinued), na.rm=TRUE)
  }
  
  
  fu_df <- analytic %>% 
    filter(eligible) %>% 
    filter(consented) %>% 
    filter(randomized) %>%
    filter(enrolled) %>% 
    filter(!is.na(time_zero))
  
  Definitive <- nrow(fu_df)
  
  complete <- sum(fu_df$completed, na.rm = TRUE)
  not_complete <- sum(fu_df$not_completed, na.rm = TRUE)
  missed <- sum(fu_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(fu_df$incomplete, na.rm = TRUE)
  active <- sum(fu_df$active, na.rm = TRUE)
  not_expected <- sum(fu_df$not_expected, na.rm = TRUE)
  if(adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  if(adjudicated){
    disc_str= "Adjudicated Discontinued"
  } else{
    disc_str= "Discontinued"
  }
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      pre_screened [style="rounded,filled", fillcolor="#ccccff", pos="5,16!", shape = box, width=2.4, height=1, label = "',pre_screened_name,' (n=',pre_Screened,')"];
      pre_ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,16!", shape = box, width=2.4, height=1, label = "Pre-Ineligible (n=',pre_Ineligible,')"];
      pre_eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,14!", shape = box, width=2.4, height=1, label = "Pre-Eligible (n=',pre_Eligible,')"];
      
      cons [style="rounded,filled", fillcolor="#ccccff", pos="5,12!", shape = box, width=2.4, height=1, label = "Consented (n=',Consented,')"];
      
      refused [style="rounded,filled", fillcolor="#ccccff", pos="10,14!", shape = box, width=2.4, height=1, label = "Not Consented (n=',Not_Consented,')\nRefused (n=',Refused,')"];
      
      screened [style="rounded,filled", fillcolor="#ccccff", pos="5,10!", shape = box, width=2.4, height=1, label = "',screened_name,' (n=',Screened,')"];
      ineligible [style="rounded,filled", fillcolor="#ccccff", pos="10,10!", shape = box, width=2.4, height=1, label = "Ineligible (n=',Ineligible,')"];
      eligible [style="rounded,filled", fillcolor="#ccccff", pos="5,8!", shape = box, width=2.4, height=1, label = "Eligible (n=',Eligible,')"];

      rand [style="rounded,filled", fillcolor="#ccccff", pos="5,6!", shape = box, width=2.4, height=1, label = "Randomized (n=',Randomized,')"];
      
      enrolled [style="rounded,filled", fillcolor="#ccccff", pos="5,4!", shape = box, width=2.4, height=1, label = "Eligible and Enrolled (n=',Enrolled,')"];
      discon [style="rounded,filled", fillcolor="#ccccff", pos="10,6!", shape = box, width=2.4, height=1, label = "',disc_str,' (n=',Discontinuation,')"];
      
      df_complete [style="rounded,filled", fillcolor="#ccccff", pos="5,2!", shape = box, width=2.4, height=1, label = "',definitive_event,' (n=',Definitive,')"];

      active [style="rounded,filled", fillcolor="#ccccff", pos="0,0!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#ccccff", pos="5,0!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#ccccff", pos="10,0!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];
      
      # Relationships
      pre_screened -> pre_eligible
      pre_screened -> pre_ineligible
      pre_eligible -> cons
      pre_eligible -> refused
      cons -> screened
      screened -> eligible
      screened -> ineligible
      eligible -> rand
      rand -> enrolled
      rand -> discon
      enrolled -> df_complete
      df_complete -> active
      df_complete -> not_expected
      df_complete -> fu_complete
      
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


#' Cumulative percentage for ankle injuries
#'
#' @description 
#' Visualizes the percentage of study participant enrollment over time, using the consent_date construct. 
#' Only ankle injuries are accounted for.
#'
#' @param analytic analytic data set that must include study_id, injury_type (with an ankle value), 
#' enrolled
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' cumulative_percentage_ankle_injuries("Replace with Analytic Tibble")
#' 
cumulative_percentage_ankle_injuries <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('injury_type', 'enrolled', "consent_date"), 
    example_types = c('NamedCategory[\'ankle\']', 'Boolean', "Date"))

  df <- analytic %>%  select(study_id, injury_type, enrolled, consent_date) %>% 
    filter(enrolled = TRUE) %>% 
    filter(!is.na(injury_type)) %>% 
    filter(!is.na(consent_date)) %>% 
    filter(injury_type == "ankle")
  
  df$consent_date <- ymd(df$consent_date)
  
  yyyy_mm <- df %>% mutate(year_month = str_remove(consent_date, '...$')) %>% 
    group_by(year_month) %>%
    summarise(Total = n()) %>%
    ungroup() %>% 
    arrange(year_month) %>%
    mutate(
      cumulative_value = cumsum(Total),
      cumulative_percentage = (cumulative_value / 526))
  
  
  g <- ggplot(yyyy_mm, aes(x = factor(year_month), y = cumulative_percentage)) +
    geom_bar(stat = "identity", fill = "yellow", color = "black", size = 0.3) +
    labs(x = "Month", y = "Cumulative Percent") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +  # Rotate labels vertically
    scale_y_continuous(labels = scales::percent_format(scale = 100), limits = c(0,1))
  
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Cumulative Percentage Enrollment for Ankle injury" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}


#' Cumulative percentage for Tibial Plateau injuries
#'
#' @description 
#' Visualizes the percentage of study participant enrollment over time, using the consent_date construct. 
#' Only plateau injuries are accounted for.
#'
#' @param analytic analytic data set that must include study_id, injury_type (with a plateau 
#' value), enrolled
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' cumulative_percentage_plateau_injuries("Replace with Analytic Tibble")
#' 
cumulative_percentage_plateau_injuries <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("injury_type", "enrolled", "consent_date"), 
    example_types = c("NamedCategory[\'plateau\']", "Boolean", "Date"))
  
  df <- analytic %>%  select(study_id, injury_type, enrolled, consent_date) %>% 
    filter(enrolled = TRUE) %>% 
    filter(!is.na(injury_type)) %>%
    filter(!is.na(consent_date)) %>% 
    filter(injury_type == "plateau")
  
  df$consent_date <- ymd(df$consent_date)
  
  yyyy_mm <- df %>% 
    mutate(year_month = str_remove(consent_date, '...$')) %>% 
    group_by(year_month) %>%
    summarise(Total = n()) %>%
    ungroup() %>% 
    arrange(year_month) %>%
    mutate(
      cumulative_value = cumsum(Total),
      cumulative_percentage = (cumulative_value / 100))
  
  
  g <- ggplot(yyyy_mm, aes(x = factor(year_month), y = cumulative_percentage)) +
    geom_bar(stat = "identity", fill = "blue", color = "black", size = 0.3) +
    labs(x = "Month", y = "Cumulative Percent") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +  # Rotate labels vertically
    scale_y_continuous(labels = scales::percent_format(), limits = c(0,1))
  
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Cumulative Percentage Enrollment for Plateau injury" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
   return(img_tag)
   
}

#' Enrollment of subjects for ankle and plateau injuries by each site
#'
#' @description 
#' Visualizes the enrollment by each site for each injury_type, in split bar chart with
#' each section of the bar indicating injury type.
#' 
#' NOTE: Currently, this function only works if injury_type only includes plateau and ankle injuries
#'
#' @param analytic This is the analytic data set that must include study_id, injury_type, enrolled, facilitycode
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' enrollment_by_injury_and_site("Replace with Analytic Tibble")
#' 
enrollment_by_injury_and_site <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('injury_type', "enrolled", "facilitycode", 'consent_date'), 
    example_types = c("NamedCategory[\'ankle\' \'plateau\']", "Boolean", 'FacilityCode', 'Date'))

  df <- analytic %>%  select(study_id, injury_type, enrolled, facilitycode, consent_date) %>% 
    filter(enrolled = TRUE) %>% 
    filter(!is.na(injury_type)) %>% 
    filter(!is.na(consent_date)) %>% 
    group_by(facilitycode, injury_type) %>%
    summarise(EnrolledPatients = n()) 
  
  g <- ggplot(df, aes(x = facilitycode, y = EnrolledPatients, fill = injury_type)) +
    geom_bar(stat = "identity", color = "black", size = 0.5, width = 0.8) +
    labs(title = "Number of patients enrolled by site and fracture type", x = "Site", y = "Number enrolled") +
    scale_fill_manual(values = c( "ankle" = "yellow", "plateau" = "blue")) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "top",  # Center the legend at the top
          legend.title = element_blank())
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Enrollment by each injury type and site" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}


#' Enrollment of subjects by each site
#'
#' @description 
#' This function visualizes the count of enrollment for each site.
#'
#' @param analytic analytic data set that must include study_id, enrolled, facilitycode, consent_date
#' @param number_order arranges output by number of enrolled
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' enrollment_by_site("Replace with Analytic Tibble")
#' enrollment_by_site("Replace with Analytic Tibble", number_order = TRUE)
#' 
enrollment_by_site <- function(analytic, number_order = FALSE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("facilitycode", "enrolled", "consent_date"), 
    example_types = c("FacilityCode", "Boolean", "Date"))
  
  df <- analytic %>%  select(study_id, enrolled, facilitycode, consent_date) %>% 
    filter(enrolled == TRUE) %>% 
    filter(!is.na(consent_date)) %>% 
    group_by(facilitycode) %>%
    summarise(EnrolledPatients = n()) %>%
    arrange(facilitycode)
  
  if (number_order) {
    df <- df %>%
      arrange(desc(EnrolledPatients))
  }
  
  g <- ggplot(df, aes(x = factor(facilitycode,  levels = facilitycode), y = EnrolledPatients)) +
    geom_bar(stat = "identity", fill = 'blue3', color = 'black', size = 0.5, width = 0.8) +
    labs(title = "Number of patients enrolled by site", x = "Site", y = "Number enrolled") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "top",
          legend.title = element_blank())
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Enrollment by site" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}

#' Cumulative enrollment
#'
#' @description This function visualizes the cumulative number of patients enrolled, by month.
#'
#' @param analytic This is the analytic data set that must include study_id, enrolled, consent_date
#' @param bar_mode if false, uses a line to indicate total enrollment, and bars to indicate enrollment
#' change
#' @param goal number, the goal of enrollment
#' @param goal_percent if goal is supplied then sets the y axis label to percent
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' cumulative_enrolled("Replace with Analytic Tibble")
#' cumulative_enrolled("Replace with Analytic Tibble", bar_mode=TRUE)
#' cumulative_enrolled("Replace with Analytic Tibble", goal = 1000)
#' cumulative_enrolled("Replace with Analytic Tibble", goal = 1000, goal_percent = TRUE)
#' 
cumulative_enrolled <- function(analytic, bar_mode=FALSE, goal=NULL, goal_percent=FALSE){
  analytic <- if_needed_generate_example_data(analytic, 
                                              example_constructs = c('enrolled', "consent_date"), 
                                              example_types = c('Boolean', "Date"))
  
  df <- analytic %>%  select(study_id, enrolled, consent_date) %>% 
    filter(!is.na(consent_date)) %>% 
    filter(enrolled == TRUE) 
  
  df$consent_date <- ymd(df$consent_date)
  
  yyyy_mm <- df %>% 
    mutate(year_month = str_remove(consent_date, '...$')) %>% 
    group_by(year_month) %>%
    summarise(Total = n()) %>%
    ungroup() %>% 
    arrange(year_month) %>%
    mutate(cumulative_value = cumsum(Total))
  
  if(!is.null(goal) && goal_percent) {
    yyyy_mm <- yyyy_mm %>%
      mutate(
        Total = (Total/goal) * 100,
        cumulative_value = (cumulative_value/goal) * 100
      )
    y_lab <- "Cumulative Percent"
    y_max <- max(100, max(yyyy_mm$cumulative_value))
    y_scale <- scale_y_continuous(labels = function(x) paste0(x, "%"))
  } else if(!is.null(goal)) {
    y_lab <- "Enrolled"
    y_max <- goal
    y_scale <- scale_y_continuous()
  } else {
    y_lab <- "Enrolled"
    y_max <- max(yyyy_mm$cumulative_value)
    y_scale <- scale_y_continuous()
  }
  
  if(!bar_mode){
    g <- ggplot(yyyy_mm) +
      geom_bar(aes(x = factor(year_month), y = Total, group = 1), stat = "identity", fill = "blue3", color = "black", size = 0.3) +
      geom_line(aes(x = factor(year_month), y = cumulative_value), data = yyyy_mm, stat = "identity", group = 1) +
      labs(title = "Cumulative Enrollment with Discrete Enrollment by Month", x = "Month", y = y_lab) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +
      coord_cartesian(ylim = c(0, y_max)) +
      y_scale
  } else {
    g <- ggplot(yyyy_mm) +
      geom_col(aes(x = factor(year_month), y = cumulative_value), fill = "blue3") +
      labs(title = "Cumulative Enrollment by Month", x = "Month", y = y_lab) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +
      coord_cartesian(ylim = c(0, y_max)) +
      y_scale
  }
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Cumulative Enrollment with Discrete Enrollment by Month" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}

#' Monthly Discrete Enrollment
#'
#' @description 
#' Visualizes the discrete number of participants enrolled by month using the consent_date construct. 
#' Notably, once a participant has been disenrolled, they are removed from this visualization.
#'
#' @param analytic analytic data set that must include enrolled, consent_date 
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' discrete_enrolled("Replace with Analytic Tibble")
#' 
discrete_enrolled <- function(analytic){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("enrolled", "consent_date"),
    example_types = c("Boolean", "Date")) 
  
  df <- analytic %>%  select(study_id, enrolled, consent_date) %>% 
    filter(!is.na(consent_date)) %>% 
    filter(enrolled == TRUE) 
  
  df$consent_date <- ymd(df$consent_date)
  
  yyyy_mm <- df %>% 
    mutate(year_month = str_remove(consent_date, '...$')) %>% 
    group_by(year_month) %>%
    summarise(Total = n()) %>%
    ungroup() %>% 
    arrange(year_month) %>%
    mutate(cumulative_value = cumsum(Total))
  
  g <- ggplot(yyyy_mm) +
    geom_bar(aes(x = factor(year_month), y = Total, group = 1), stat = "identity", fill = "blue3", color = "black", size = 0.3) +
    labs(title = "Discrete Enrollment by Month", x = "Month", y = "Enrolled") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Cumulative Enrollment with Discrete Enrollment by Month" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}



#' Cumulative enrollment for Length of Stay
#'
#' @description 
#' Visualizes the distribution of the number of days recorded across the study in the ih_los_days construct.
#'
#' @param analytic analytic data set that must include study_id, ih_los_days
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' cumulative_enrolled_los("Replace with Analytic Tibble")
#' 
cumulative_enrolled_los <- function(analytic){
  
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("ih_los_days"), 
    example_types = c("Number-U30"))
  
  df <- analytic %>%  select(study_id, ih_los_days) %>% 
    filter(ih_los_days != 'Missing' & !is.na(ih_los_days))
  
  count_data <- df %>% 
    group_by(ih_los_days) %>% 
    summarise(count = n()) %>% 
    arrange(desc(count), as.numeric(as.character(ih_los_days)))
  
  df$ih_los_days <- factor(df$ih_los_days, levels = count_data$ih_los_days)
  
  g <- ggplot(df, aes(x = ih_los_days)) +
    geom_bar(fill = "blue", color = "white") +
    geom_text(stat = "count", aes(label = paste("N =", ..count..)), vjust = -0.5,size = 2) +
    labs(title = "Histogram of LOS Days",
         x = "Hospital Length of Stay(Number of Days)",
         y = "Cumulative Enrollment, N") +
    theme_minimal() +
    scale_x_discrete(limits = count_data$ih_los_days)
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Cumulative Enrollment with Discrete Enrollment by Month" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}




#' Cumulative Enrollment with Goals
#'
#' @description Visualizes the cumulative number of patients enrolled, accompanied by 
#' a participant goal curve which demonstrates the goal relative to the actual cumulative participant enrollment process, 
#' and a second curve which demonstrates the necessary growth in order to meet that goal, all within a specified start and end date.
#'
#' @param analytic This is the analytic data set that must include study_id, enrolled, consent_date.
#' @param start_date The start date for the analysis.
#' @param end_date The end date for the analysis.
#' @param participant_goal The goal number of participants for the study.
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format. (intended for plotting)
#' @export
#'
#' @examples
#' cumulative_enrollment_goals("Replace with Analytic Tibble", start_date = "01-01-2025", end_date = "12-31-2026", 
#'   participant_goal = 500)
#' 
cumulative_enrollment_goals <- function(analytic, start_date, end_date, participant_goal){
  analytic <- if_needed_generate_example_data(analytic, 
                                              example_constructs = c('enrolled', 'consent_date'), 
                                              example_types = c('Boolean', 'Date'))
  
  df <- analytic %>% 
    select(study_id, enrolled, consent_date)
  
  df <- analytic %>%  select(study_id, enrolled, consent_date) %>% 
    filter(!is.na(consent_date)) %>% 
    filter(enrolled == TRUE) 
  
  yyyy_mm <- df %>% 
    mutate(year_month = as.Date(str_replace(consent_date, '...$', '-01'))) %>% 
    group_by(year_month) %>%
    summarise(Total = n()) %>%
    ungroup() %>% 
    arrange(year_month) %>%
    mutate(cumulative_value = cumsum(Total)) %>% 
    slice(-1)
  
  df$consent_date <- ymd(df$consent_date)
  
  most_recent_row <- yyyy_mm %>% slice_tail(n = 1)
  
  current_participants <- most_recent_row$cumulative_value
  
  most_recent_entry <- most_recent_row$year_month
  
  g <- ggplot(yyyy_mm) +
    geom_line(aes(x = year_month, y = cumulative_value), data = yyyy_mm, stat = "identity", group = 1, linewidth = 1) + 
    geom_segment(aes(x = as.Date(start_date), xend = as.Date(end_date), y = 0, yend = participant_goal), color = 'red', linetype = 2) +
    geom_segment(aes(x = as.Date(most_recent_entry), xend = as.Date(end_date), y = current_participants, yend = participant_goal), color = 'green', linetype = 2) +
    scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
    labs(title = "Cumulative Enrollment with Projections and Targets", x = "Month", y = "Enrolled") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 60, vjust = 0.5))
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Cumulative Enrollment with Projections and Targets" style="max-width: 100%%; width: 80%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}  

#' Final consort statuses at a follow-up period
#'
#' Replaces the final statuses in the analytic data set with the ones at final_period, worked out from the Overall
#' rows of followup_data. Used by consort_diagram and closed_consort_diagram.
#'
#' @param analytic analytic data set
#' @param final_period follow-up period as named in followup_data, e.g. "6 Month"
#'
#' @return The analytic data set with completed, not_completed, not_expected, missed_final_followup,
#' incomplete_final_followup and active set at final_period.
#' @noRd
consort_status_from_followup <- function(analytic, final_period){
  period_status <- analytic %>% 
    select(study_id, followup_data) %>% 
    filter(!is.na(followup_data)) %>% 
    unzip_long_file(followup_data, into = c("redcap_event_name", "followup_period", "form", "status", "form_dates"), 
                    row_sep = ";", col_sep = ",") %>% 
    filter(followup_period == final_period & form == "Overall") %>% 
    mutate(period_status = na_if(status, "NA")) %>% 
    select(study_id, period_status)
  
  if(nrow(period_status) == 0){
    stop("followup_data has no Overall rows for final_period \"", final_period, "\"")
  }
  
  # A withdrawal or death dated after the period's window leaves that period's own status in place
  analytic <- analytic %>% 
    left_join(period_status, by = "study_id") %>% 
    mutate(completed = str_detect(period_status, "^Complete") %in% TRUE,
           not_completed = !completed & !is.na(not_completed_reason),
           after_window = period_status %in% c("Missed", "Incomplete", "Not Started") & !is.na(not_expected_date),
           not_expected = !completed & !is.na(not_expected_reason) & !after_window,
           missed_final_followup = period_status %in% "Missed" & !not_completed & !not_expected,
           incomplete_final_followup = period_status %in% "Incomplete" & !not_completed & !not_expected,
           active = enrolled %in% TRUE & !completed & !not_completed & !not_expected & 
             !missed_final_followup & !incomplete_final_followup)
  
  return(analytic)
}

#' Consort Diagram
#'
#' @description 
#' Visualizes the categorical percentages of study status as well as followup completions. 
#' Consort diagrams are almost fully customizable in their implementation. 
#' 
#' For other consort diagrams that may better fit your study, refer to: consort_diagram_no_definitive_event, 
#' dsmb_consort_diagram, dsmb_consort_diagram_pre_no_def, dsmb_consort_diagram_pre_no_def_shifted_consent, 
#' dsmb_consort_diagram_pre_shifted_consent, dsmb_nsaid_consort_diagram. 
#'
#' @param analytic analytic data set that must include study_id, screened, ineligible, eligible,
#' refused, consented, randomized, enrolled, time_zero, adjudicated_discontinued, completed, 
#' safety_set, exclusive_safety_set, not_completed, not_expected, active, missed_final_followup, incomplete_final_followup
#' @param final_period visual label of period of study completion, defaults to "12 Month"
#' @param definitive_event visual label of definitive event, defaults to "Definitive Fixation Complete" 
#' (attached to the count of the df_complete field)
#' @param not_expected_adjudicated whether to note that the Not Expected was adjudicated, purely visual
#' change
#' @param not_enrolled_missing_df_reason adds reasons for not enrollment beyond adjudication to consort
#' @param status_from_followup defaults to FALSE, which takes the final statuses from completed, not_completed, not_expected,
#' active, missed_final_followup and incomplete_final_followup. TRUE works them out at final_period (e.g. "6 Month") from
#' the Overall rows of followup_data instead; needs followup_data, not_completed_reason, not_expected_reason, not_expected_date
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' consort_diagram("Replace with Analytic Tibble")
#' 
consort_diagram <- function(analytic, final_period="12 Month", definitive_event = "Definitive Fixation Complete" , 
                            not_expected_adjudicated=TRUE, not_enrolled_missing_df_reason=FALSE,
                            status_from_followup=FALSE){
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c("screened", "ineligible", "eligible", "refused", "consented", 
                           "randomized", "enrolled", "adjudicated_discontinued", 
                           "completed", "safety_set", "exclusive_safety_set", "not_completed", 
                           "not_expected", "active", "missed_final_followup", "incomplete_final_followup", 
                           "time_zero"), 
    example_types = c("Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Boolean", "Boolean", "Date"))
  if(status_from_followup){
    analytic <- consort_status_from_followup(analytic, final_period)
  }
  
  df <- analytic %>% 
    select(study_id, screened, ineligible, eligible, refused, consented, randomized, enrolled, time_zero, 
           adjudicated_discontinued, completed, safety_set, exclusive_safety_set, not_completed, not_expected, 
           active, missed_final_followup, incomplete_final_followup) %>% 
    mutate(time_zero = ifelse(!is.na(time_zero), TRUE, FALSE))
  
  screened <- sum(analytic$screened, na.rm = TRUE)
  
  eligible_df <- df %>% 
    filter(screened)
  
  safety <- sum(df$safety_set, na.rm = TRUE)
  ex_safety <- sum(df$exclusive_safety_set, na.rm = TRUE)
  
  eligible <- sum(eligible_df$eligible, na.rm = TRUE)
  
  ineligible <- sum(eligible_df$ineligible, na.rm = TRUE)
  
  eligble_df <- eligible_df %>% 
    filter(eligible)
  
  refused <- sum(eligble_df$refused, na.rm = TRUE)
  
  not_refused_df <- eligble_df %>% 
    filter(refused == FALSE | is.na(refused))
  
  consented <- sum(not_refused_df$consented, na.rm = TRUE)
  
  # First identity (no construct used for not consented)
  not_consented <- eligible - (consented + refused)
  
  consented_df <- eligible_df %>% 
    filter(consented)
  
  randomized <- sum(consented_df$randomized, na.rm = TRUE)
  
  not_randomized_df <- consented_df %>% 
    filter(!randomized | is.na(randomized))
  
  ed_consented <- sum(not_randomized_df$adjudicated_discontinued, na.rm = TRUE)
  
  randomized_df <- consented_df %>% 
    filter(randomized)
  
  ed_randomized <- sum(randomized_df$adjudicated_discontinued, na.rm = TRUE)
  
  enrolled_df <- randomized_df %>% 
    filter(enrolled)
  
  enrolled <- sum(enrolled_df$enrolled, na.rm = TRUE)
  df_complete <- sum(enrolled_df$time_zero, na.rm = TRUE)
  
  fu_df <- enrolled_df %>% 
    filter(time_zero)
  
  complete <- sum(fu_df$completed, na.rm = TRUE)
  not_complete <- sum(fu_df$not_completed, na.rm = TRUE)
  missed <- sum(fu_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(fu_df$incomplete_final_followup, na.rm = TRUE)
  active <- sum(fu_df$active, na.rm = TRUE)
  not_expected <- sum(fu_df$not_expected, na.rm = TRUE)
  if(not_expected_adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  
  if(not_enrolled_missing_df_reason){
    reasons <- analytic %>% filter(!is.na(not_enrolled_missing_df_reason)) %>% pull(not_enrolled_missing_df_reason)
    reasons <- c(sort(reasons[reasons!="Missing Definitive Fixation"]), reasons[reasons=="Missing Definitive Fixation"])
    missing_not_enrolled_str <- ""
    for(reason in unique(reasons)){
      missing_not_enrolled_str <- paste0(missing_not_enrolled_str, "\n", ifelse(reason=="Missing Definitive Fixation","","Missing Definitive Fixation: "), reason," (n=",length(reasons[reasons==reason]),")")
    }
  } else{
    missing_not_enrolled_str <- ""
  }
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      screened [style="rounded,filled", fillcolor="#a4d3ee", pos="6,12!", shape = box, width=2.4, height=1, label = "Screened (n=',screened,')"];
      ineligible [style="rounded,filled", fillcolor="#a4d3ee", pos="10,12!", shape = box, width=2.4, height=1, label = "Ineligible (n=',ineligible,')"];
      eligible [style="rounded,filled", fillcolor="#a4d3ee", pos="6,10!", shape = box, width=2.4, height=1, label = "Eligible (n=',eligible,')"];
      
      refused [style="rounded,filled", fillcolor="#a4d3ee", pos="10,10!", shape = box, width=2.4, height=1, label = "Not Consented (n=',not_consented,')\nRefused (n=',refused,')"];

      consented [style="rounded,filled", fillcolor="#a4d3ee", pos="6,8!", shape = box, width=2.4, height=1, label = "Consented (n=',consented,')"];
      
      randomized [style="rounded,filled", fillcolor="#a4d3ee", pos="6,6!", shape = box, width=2.4, height=1, label = "Randomized (n=',randomized,')"];

      ed_consented [style="rounded,filled", fillcolor="#a4d3ee", pos="10,8!", shape = box, width=2.4, height=1, label = "Adjudicated Discontinued (Consented) (n=',ed_consented,')"];
      
      ed_randomized [style="rounded,filled", fillcolor="#a4d3ee", pos="10,6!", shape = box, width=2.4, height=1, label = "Adjudicated Discontinued (Randomized) (n=',ed_randomized,')', missing_not_enrolled_str,'"];
      
      safety [style="rounded,filled", fillcolor="#a4d3ee", pos="2,6!", shape = box, width=2.4, height=1, label = "Full Safety Set (n=',safety,')\nSafety Set & Not Enrolled (n=',ex_safety,')"];
      
      enrolled [style="rounded,filled", fillcolor="#a4d3ee", pos="6,4!", shape = box, width=2.4, height=1, label = "Eligible and Enrolled (n=',enrolled,')"];
      df_complete [style="rounded,filled", fillcolor="#a4d3ee", pos="6,2!", shape = box, width=2.4, height=1, label = "',definitive_event,' (n=',df_complete,')"];

      active [style="rounded,filled", fillcolor="#a4d3ee", pos="2,0!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#a4d3ee", pos="6,0!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#a4d3ee", pos="10,0!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];

      # Relationships
      screened -> eligible
      screened -> ineligible
      eligible -> refused
      eligible -> consented
      consented -> randomized
      consented -> ed_consented
      randomized -> enrolled
      randomized -> ed_randomized
      enrolled -> df_complete
      df_complete -> active
      df_complete -> not_expected
      df_complete -> fu_complete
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


#' Consort Diagram: Weight Bearing publication
#'
#' @description 
#' Visualizes the categorical percentages of study status as well as followup completions. 
#' Consort diagrams are almost fully customizable in their implementation. 
#' 
#' This consort diagram was made for the Weight Bearing study, and so is unlikely to work for yours.
#' 
#' For other consort diagrams that may better fit your study, refer to: consort_diagram_no_definitive_event, 
#' dsmb_consort_diagram, dsmb_consort_diagram_pre_no_def, dsmb_consort_diagram_pre_no_def_shifted_consent, 
#' dsmb_consort_diagram_pre_shifted_consent, dsmb_nsaid_consort_diagram. 
#'
#' @param analytic analytic data set that must include 
#' study_id, screened, ineligible, ineligibility_reasons, refused, constraint_other, constraint_other_txt, consented, 
#' discontinued_pre_randomization, injury_type (must have ankle and plateau values), randomized, 
#' late_ineligible, per_protocol_sample, enrolled, consent_date, death_date, withdraw_date,
#' preinjury_work_status, followup_expected_12mo, completed, outcome_data
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' consort_diagram_wb_publication("Replace with Analytic Tibble")
#' 
consort_diagram_wb_publication <- function(analytic){
  
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("screened", "ineligible", "ineligibility_reasons", "refused", "constraint_unavailable",
                           "constraint_other", "constraint_issue", "constraint_other_txt", "constraint_unavailable", "constraint_surgeon_unwilling",
                           "consented", "discontinued_pre_randomization", "received_treatment",
                           "injury_type", "randomized", "late_ineligible", "per_protocol_sample", "enrolled", 
                           "consent_date", "death_date", "not_consented", "withdraw_date", "preinjury_work_status", "followup_expected_12mo",
                           "completed", "outcome_data"),
    example_types = c("Boolean", "Boolean", "Category-NS", "Boolean", "Boolean", "Boolean", "Boolean", "Character",
                      "Boolean", "Boolean", "Boolean", "NamedCategory['ankle' 'plateau']", "Boolean", "Boolean", 
                      "Boolean", "Boolean", "Date", "Date", "Date", "Boolean","Boolean", "Boolean", "Boolean",
                      "(';', ',')NamedCategory['returned_to_work' 'admission_for_complication']|Number|Number|Date|NamedCategory['event' 'check']|Number|Number|Date"))
  
  df <- analytic %>% 
    select(study_id, screened, ineligible, ineligibility_reasons, refused, constraint_other, constraint_issue, constraint_other_txt, 
           constraint_unavailable, constraint_surgeon_unwilling, consented, discontinued_pre_randomization, received_treatment,
           injury_type, randomized, late_ineligible, per_protocol_sample, enrolled, consent_date, death_date, not_consented,
           withdraw_date, preinjury_work_status, followup_expected_12mo, completed, outcome_data) %>% 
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
  constraint <- sum(df$constraint_other, na.rm = TRUE) + sum(df$constraint_issue, na.rm = TRUE)
  constraint_unavailable <- sum(df$constraint_unavailable & (is.na(df$constraint_other)|!df$constraint_other), na.rm = TRUE)
  constraint_surgeon_unwilling <- sum(df$constraint_surgeon_unwilling & (is.na(df$constraint_other)|!df$constraint_other)& (is.na(df$constraint_unavailable)|!df$constraint_unavailable), na.rm = TRUE)
  
  late_discontinuation <- sum(df$discontinued_pre_randomization & 
                                df$consented, na.rm = TRUE)
  
  plateau_injuries <- sum(df$injury_type=='plateau', na.rm = TRUE)
  
  accounted_ids <- df %>% filter(ineligible|refused|constraint_other|constraint_issue|constraint_unavailable|constraint_surgeon_unwilling|(discontinued_pre_randomization & consented)|injury_type=='plateau'|(injury_type=='ankle' & randomized)) %>% pull(study_id)
  
  not_consented <- sum(df %>% filter(!study_id %in% accounted_ids) %>% pull(not_consented), na.rm = TRUE)
  
  randomized <- sum((df$injury_type=='ankle'|is.na(df$injury_type)) & df$randomized, na.rm = TRUE)
  
  late_ineligible <- sum((df$injury_type=='ankle'|is.na(df$injury_type)) & df$randomized & df$late_ineligible, na.rm = TRUE)
  diverging_review <- sum((df$injury_type=='ankle'|is.na(df$injury_type)) & df$randomized & (!df$late_ineligible|is.na(df$late_ineligible))&!df$per_protocol_sample, na.rm = TRUE)
  
  died <- sum(as.Date(df$death_date)-as.Date(df$consent_date)<365, na.rm = TRUE)
  withdrew <- sum(as.Date(df$withdraw_date)-as.Date(df$consent_date)<365, na.rm = TRUE)
  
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
  
  outcome_extracted <- extract_outcome_expected(df)
  afc_expected <- outcome_extracted %>% filter(outcome_name == 'admission_for_complication') %>% pull(pct_expected)
  rtw_expected <- outcome_extracted %>% filter(outcome_name == 'returned_to_work') %>% pull(pct_expected)
  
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
        
      box2 [style="rounded,filled", fillcolor="#a4d3ee", pos="2,-0.5!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', late_ineligible, ' Late ineligible</TD></TR>
            <TR><TD ALIGN="LEFT">', diverging_review, ' Weight bearing instructions review diverged from protocol</TD></TR>
            <TR><TD ALIGN="LEFT">', randomized-late_ineligible-diverging_review, ' Included in primary analysis</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', died, ' Died prior to 365 days</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', withdrew, ' Withdrew prior to 365 days</TD></TR>
            <TR><TD ALIGN="LEFT">', afc_expected, ' Admitted for complication out of expected</TD></TR>
            <TR><TD ALIGN="LEFT">', rtw_expected, ' Returned to work out of expected</TD></TR>
          </TABLE>
        >]
        
      midpoint [style=invis, pos="1.34,3.125!, width=0, height=0"]
        
      # Relationships
      title -> title2
      midpoint -> box1
      title2 -> box2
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
#' Visualizes the flow of patients from screening through the primary and per-protocol
#' analyses in the style of a publication CONSORT diagram. Treatment arms are pooled,
#' making this the open companion of closed_consort_diagram_nsaid_publication.
#'
#' This consort diagram was made for the NSAID study, and so is unlikely to work for yours.
#'
#' For other consort diagrams that may better fit your study, refer to: consort_diagram, consort_diagram_no_definitive_event,
#' dsmb_consort_diagram, dsmb_consort_diagram_pre_no_def, dsmb_consort_diagram_pre_no_def_shifted_consent,
#' dsmb_consort_diagram_pre_shifted_consent, dsmb_nsaid_consort_diagram.
#'
#' @param analytic analytic data set that must include
#' study_id, screened, eligible, ineligibility_reasons, refused, not_consented, consented,
#' constraint_48hrs, constraint_admin, constraint_noconsent, constraint_other,
#' nonparticipation_other_study_coenrolled, nonparticipation_other_reason, randomized,
#' adjudicated_inappropriate_enrollment, adjudicated_late_ineligible, adjudicated_late_refusal,
#' adjudicated_physician_withdrawn, df_surg_start_date, surgery_or_healed_type, surgery_or_healed_days, crossover,
#' dead, withdrawn_consent, not_completed_reason, bpi_severity_score_3mo, bpi_interference_score_3mo,
#' opioid_days_baseline, opioid_days_3mo, opioid_days_6mo, opioid_days_12mo
#' @param outcome_day day at which the primary outcome status is assessed, defaults to 365
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' consort_diagram_nsaid_publication("Replace with Analytic Tibble")
#'
consort_diagram_nsaid_publication <- function(analytic, outcome_day=365){

  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("screened", "eligible", "ineligibility_reasons", "refused", "not_consented",
                           "consented", "constraint_48hrs", "constraint_admin", "constraint_noconsent",
                           "constraint_other", "nonparticipation_other_study_coenrolled", "nonparticipation_other_reason",
                           "randomized", "adjudicated_inappropriate_enrollment", "adjudicated_late_ineligible",
                           "adjudicated_late_refusal", "adjudicated_physician_withdrawn", "df_surg_start_date",
                           "surgery_or_healed_type", "surgery_or_healed_days", "crossover", "adherent",
                           "primary_entry_day",
                           "dead", "withdrawn_consent", "not_completed_reason",
                           "bpi_severity_score_3mo", "bpi_interference_score_3mo",
                           "opioid_days_baseline", "opioid_days_3mo", "opioid_days_6mo", "opioid_days_12mo"),
    example_types = c("Boolean", "Boolean", "Category-NS", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Date",
                      "NamedCategory['check' 'favorable_event' 'unfavorable_event']", "Number-U365", "Boolean", "Boolean",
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
           surgery_or_healed_type, surgery_or_healed_days, crossover, any_of("adherent"),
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

  inappropriately_enrolled <- sum(rand_df$adjudicated_inappropriate_enrollment, na.rm = TRUE)
  late_ineligible <- sum(rand_df$adjudicated_late_ineligible, na.rm = TRUE)
  late_refusal <- sum(rand_df$adjudicated_late_refusal, na.rm = TRUE)
  physician_withdrawn <- sum(rand_df$adjudicated_physician_withdrawn, na.rm = TRUE)

  itt_df <- rand_df %>%
    filter(!adjudicated_inappropriate_enrollment | is.na(adjudicated_inappropriate_enrollment)) %>%
    filter(!adjudicated_late_ineligible | is.na(adjudicated_late_ineligible)) %>%
    filter(!adjudicated_late_refusal | is.na(adjudicated_late_refusal)) %>%
    filter(!adjudicated_physician_withdrawn | is.na(adjudicated_physician_withdrawn))

  no_definitive_fixation <- sum(is.na(itt_df$df_surg_start_date))
  itt_df <- itt_df %>%
    filter(!is.na(df_surg_start_date))

  no_df_row <- ifelse(no_definitive_fixation > 0,
                      paste0('<TR><TD ALIGN="LEFT">', no_definitive_fixation, ' Did not complete definitive fixation</TD></TR>'),
                      '')

  itt <- nrow(itt_df)
  surgery_or_healed_days_num <- suppressWarnings(as.numeric(itt_df$surgery_or_healed_days))
  full_follow_up <- !is.na(surgery_or_healed_days_num) & surgery_or_healed_days_num >= 365
  known_outcome <- sum(itt_df$surgery_or_healed_type %in% 'favorable_event' |
                         (itt_df$surgery_or_healed_type %in% 'check' & full_follow_up))
  adjudicated_healed <- sum(itt_df$surgery_or_healed_type %in% 'favorable_event')
  unfavorable_event <- sum(itt_df$surgery_or_healed_type %in% 'unfavorable_event')
  unknown_outcome <- itt - known_outcome - unfavorable_event
  # Revised SAP: the adherer per-protocol set is adherent participants; crossover
  # (opposite-arm adherence) is a distinct state shown on its own line. Falls back
  # to the crossover column as a non-adherence proxy until the regenerated dataset
  # carries the adherent construct.
  if ("adherent" %in% names(itt_df)) {
    per_protocol <- sum(itt_df$adherent %in% TRUE)
    non_adherent <- itt - per_protocol
  } else {
    non_adherent <- sum(itt_df$crossover, na.rm = TRUE)
    per_protocol <- itt - non_adherent
  }
  crossover_n <- sum(itt_df$crossover %in% TRUE)

  # Amended SAP section 3 elements. Risk-set entry and person-time are computed
  # over the intention-to-treat set, since they describe the primary analysis;
  # the day-180/365 statuses and the dispositions also run on the
  # intention-to-treat set: per the study PI (8/28), the CONSORT separates
  # pathways, so participants branched out in the adjudication-exclusions box
  # must not re-enter downstream boxes. Days are counted from Time Zero; the SAP phrases the
  # status days as following discharge, and that difference is recorded in
  # SAP_Issues_and_Questions.md for confirmation.
  # Participant-specific primary risk entry, revised SAP: fixation day 90 on the
  # Time Zero scale, inclusive (risk begins at the start of the entry day). A
  # missing entry falls back to day 90. An event before entry ends primary
  # follow-up and never enters the risk set.
  itt_days <- surgery_or_healed_days_num
  entry_num <- suppressWarnings(as.numeric(itt_df$primary_entry_day))
  entry_num <- ifelse(is.na(entry_num), 90, entry_num)
  entry_boundary <- entry_num - 1
  itt_event <- itt_df$surgery_or_healed_type %in% 'unfavorable_event'
  in_risk <- !is.na(itt_days) & itt_days > entry_boundary & !(itt_event & itt_days < entry_num)
  risk_set_n <- sum(in_risk)
  person_days <- sum(pmax(0, pmin(itt_days[in_risk], 365) - entry_boundary[in_risk]), na.rm = TRUE)

  status_at <- function(d) {
    event_by <- itt_df$surgery_or_healed_type %in% 'unfavorable_event' & !is.na(itt_days) & itt_days <= d
    free_through <- !event_by & !is.na(itt_days) & itt_days >= d
    c(event = sum(event_by), free = sum(free_through),
      unknown = nrow(itt_df) - sum(event_by) - sum(free_through))
  }
  s180 <- status_at(180)
  s365 <- status_at(365)

  deaths_n <- sum(itt_df$dead %in% TRUE)
  withdrew_n <- sum(itt_df$withdrawn_consent %in% TRUE)
  ltfu_n <- sum(itt_df$not_completed_reason %in% 'Unreachable')

  bpi_sev_n <- sum(!is.na(suppressWarnings(as.numeric(itt_df$bpi_severity_score_3mo))))
  bpi_int_n <- sum(!is.na(suppressWarnings(as.numeric(itt_df$bpi_interference_score_3mo))))
  opioid_n <- sum(!is.na(suppressWarnings(as.numeric(itt_df$opioid_days_baseline))) |
                    !is.na(suppressWarnings(as.numeric(itt_df$opioid_days_3mo))) |
                    !is.na(suppressWarnings(as.numeric(itt_df$opioid_days_6mo))) |
                    !is.na(suppressWarnings(as.numeric(itt_df$opioid_days_12mo))))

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

      box2 [style="rounded,filled", fillcolor="#DDE9F5", color="#2E5F8A", penwidth=1.5, pos="2,-1.3!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', inappropriately_enrolled, ' Were determined to be inappropriately</TD></TR>
            <TR><TD ALIGN="LEFT">enrolled by blinded adjudication committee</TD></TR>
            <TR><TD ALIGN="LEFT">', late_ineligible, ' Were determined to be late ineligible by</TD></TR>
            <TR><TD ALIGN="LEFT">blinded adjudication committee</TD></TR>
            <TR><TD ALIGN="LEFT">', late_refusal, ' Were determined to be late refusals by</TD></TR>
            <TR><TD ALIGN="LEFT">blinded adjudication committee</TD></TR>
            <TR><TD ALIGN="LEFT">', physician_withdrawn, ' Were determined to be physician</TD></TR>
            <TR><TD ALIGN="LEFT">withdrawn by blinded adjudication committee</TD></TR>
            ', no_df_row, '
          </TABLE>
        >];

      box3 [style="rounded,filled", fillcolor="#DDE9F5", color="#2E5F8A", penwidth=1.5, pos="2,-3.1!", shape = box, width=2.4, height=.5,
        label = "', itt, ' Were included in the intention-to-treat analysis"];

      box4 [style="rounded,filled", fillcolor="#E3F1E7", color="#2E7D4F", penwidth=1.5, pos="2,-4.9!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', known_outcome, ' Had ', outcome_day, ' days of follow-up without</TD></TR>
            <TR><TD ALIGN="LEFT">a surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', adjudicated_healed, ' Were adjudicated as healed at the</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    final follow-up x ray and are counted as</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    having 365 days of event-free follow-up</TD></TR>
            <TR><TD ALIGN="LEFT">', unfavorable_event, ' Had a surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">', unknown_outcome, ' Had less than ', outcome_day, ' days of follow-up</TD></TR>
            <TR><TD ALIGN="LEFT">without a surgery to promote union and</TD></TR>
            <TR><TD ALIGN="LEFT">were censored at last contact</TD></TR>
          </TABLE>
        >];

      box5 [style="rounded,filled", fillcolor="#E3F1E7", color="#2E7D4F", penwidth=1.5, pos="2,-7.1!", shape = box, width=2.4, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">', per_protocol, ' Were included in the per-protocol</TD></TR>
            <TR><TD ALIGN="LEFT">analysis</TD></TR>
            <TR><TD ALIGN="LEFT">', non_adherent, ' Were excluded from the per-protocol</TD></TR>
            <TR><TD ALIGN="LEFT">analysis due to non-adherence</TD></TR>
            <TR><TD ALIGN="LEFT">', crossover_n, ' Met the opposite arm&#39;s adherence</TD></TR>
            <TR><TD ALIGN="LEFT">criteria (crossover, revised definition)</TD></TR>
          </TABLE>
        >]

      sap_accounting [style="rounded,filled", fillcolor="#FAF3DF", color="#B08A2E", penwidth=1.2, pos="6.2,-3.1!", shape = box, width=2.6, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">Primary analysis accounting</TD></TR>
            <TR><TD ALIGN="LEFT">', risk_set_n, ' Entered the participant-specific primary risk set</TD></TR>
            <TR><TD ALIGN="LEFT">', format(person_days, big.mark = ","), ' Primary likelihood person-days</TD></TR>
            <TR><TD ALIGN="LEFT">contributed in the primary window</TD></TR>
          </TABLE>
        >];

      sap_status [style="rounded,filled", fillcolor="#FAF3DF", color="#B08A2E", penwidth=1.2, pos="6.2,-5.4!", shape = box, width=2.6, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">Status of randomized participants</TD></TR>
            <TR><TD ALIGN="LEFT">At day 180:</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', s180['event'], ' Had a surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', s180['free'], ' Known event-free through day 180</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', s180['unknown'], ' Status unknown at day 180</TD></TR>
            <TR><TD ALIGN="LEFT">At day 365:</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', s365['event'], ' Had a surgery to promote union</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', s365['free'], ' Known event-free through day 365</TD></TR>
            <TR><TD ALIGN="LEFT">&#8203;    ', s365['unknown'], ' Status unknown at day 365</TD></TR>
          </TABLE>
        >];

      sap_disp [style="rounded,filled", fillcolor="#FAF3DF", color="#B08A2E", penwidth=1.2, pos="6.2,-7.6!", shape = box, width=2.6, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">Dispositions (intention-to-treat)</TD></TR>
            <TR><TD ALIGN="LEFT">', deaths_n, ' Died</TD></TR>
            <TR><TD ALIGN="LEFT">', withdrew_n, ' Withdrew consent</TD></TR>
            <TR><TD ALIGN="LEFT">', ltfu_n, ' Lost to follow-up</TD></TR>
            <TR><TD ALIGN="LEFT">Physician withdrawals appear in the</TD></TR>
            <TR><TD ALIGN="LEFT">adjudication box above</TD></TR>
          </TABLE>
        >];

      sap_secondary [style="rounded,filled", fillcolor="#FAF3DF", color="#B08A2E", penwidth=1.2, pos="6.2,-9.3!", shape = box, width=2.6, height=.5, labeljust=l,
        label = <
          <TABLE BORDER="0" CELLBORDER="0" CELLPADDING="0">
            <TR><TD ALIGN="LEFT">Included in secondary-outcome analyses</TD></TR>
            <TR><TD ALIGN="LEFT">', bpi_sev_n, ' Day-90 BPI pain intensity</TD></TR>
            <TR><TD ALIGN="LEFT">', bpi_int_n, ' Day-90 BPI pain interference</TD></TR>
            <TR><TD ALIGN="LEFT">', opioid_n, ' Reported opioid use at any timepoint</TD></TR>
          </TABLE>
        >];

      midpoint [style=invis, pos="2,3.8!", width=0, height=0, fixedsize=true]

      # Relationships
      title -> midpoint [arrowhead=none]
      midpoint -> title2
      midpoint -> box1
      title2 -> box2
      box2 -> box3
      box3 -> box4
      box4 -> box5
      box3 -> sap_accounting [style=dashed, arrowhead=none]
      box4 -> sap_status [style=dashed, arrowhead=none]
      sap_status -> sap_disp [style=dashed, arrowhead=none]
      sap_disp -> sap_secondary [style=dashed, arrowhead=none]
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



#' Visualization Library: Issues per site (Basic)
#'
#' @description Visualizes the number of open and untouched issues per site,
#' determined by the status column in the query_database being set to "Detected".
#' NOTE: this is not a dsmb visualization
#' 
#' See also: vislib_query_issues_per_site
#'
#'
#' @return html table
#' @export
#'
#' @examples
#' \dontrun{
#' vislib_query_issues_per_site_basic()
#' }
vislib_query_issues_per_site_basic <- function(analytic) {

  queries <- analytic %>%
    select(analytic_query_database) %>%
    separate_rows(analytic_query_database, sep = 'NEWROW:') %>%
    separate(analytic_query_database, into = c("ID", "facilitycode", "construct", "Message", "ADDRESS", 
                                               "Field", "Value", "updated_value", "status", "detected_date", 
                                               "changed_date", "recent", "modified_date", "confirmed_date", 
                                               "confirmed_modified_date", "closed_date", "warning", "note"),
             sep = 'NEWCOLUMN:') %>%
    filter(!is.na(status) & status != 'NA')
  
  if (nrow(queries)==0){
    return("No Queries in Database.")
  }
  
  queries<- queries %>% 
    mutate(status = recode(status,
                               "Closed" = "Resolved Issue",
                               "Updated Form Value Unchanged" = "Open Issue",
                               "Dashboard Changed" = "Open Issue",
                               "Follow-up Requested" = "Open Issue",
                               "Changed & Confirmed" = "Resolved Issue",
                               "Confirmed" = "Resolved Issue",
                               "Changed" = "Resolved Issue",
                               "Detected" = "Open Issue",
                               "Indicated Data Change" = "Open Issue",
                               "Update Form & Indicated Data Change" = "Open Issue")) %>% 
    group_by(facilitycode) %>% 
    summarise(open = sum(status=="Open Issue"), closed=sum(status=="Resolved Issue")) %>%
    ungroup() %>% 
    arrange(desc(open))
  
  queries_long <- queries %>%
    pivot_longer(cols = c(open, closed), names_to = "status", values_to = "count")
  
  # Update the ggplot to use the long format data
  g <- ggplot(queries_long, aes(x = factor(facilitycode, levels=queries$facilitycode), y = count, fill = status)) +
    geom_bar(stat = "identity", position = "stack", color = 'black', size = 0.5, width = 0.8) +
    scale_fill_manual(values = c("open" = "red", "closed" = "blue3"),
                      labels = c("open" = "Open Issue", "closed" = "Resolved Issue")) +
    labs(title = "Number of Issues by Facility",
         x = "Site",
         y = "Issue Count") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "top",  # Center the legend at the top
          legend.title = element_blank())
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 2500, height = 1000, units = 'px')
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Enrollment by site" style="max-width: 100%%; width: 80%%;">', image_data)
  
  return(img_tag)
}


#' Visualization Library: Issues per site
#'
#' @description 
#' Returns interactive HTML of the query status of all the sites. The data displays the current and two
#' week previous status of the queries to show a sense of progress. To turn on this function, one must
#' not only set up queries but also talk to the Analytic Team to move the queries into the Analytic 
#' Codebase.
#'
#' @return HTML graph.
#' @export
#'
#' @examples
#' \dontrun{
#' vislib_query_issues_per_site()
#' }
vislib_query_issues_per_site <- function(analytic) {
  
  
  queries_full <- analytic %>%
    select(analytic_query_database) %>%
    separate_rows(analytic_query_database, sep = 'NEWROW:') %>%
    separate(analytic_query_database, into = c("ID", "facilitycode", "construct", "Message", "ADDRESS", 
                                               "Field", "Value", "updated_value", "status", "detected_date", 
                                               "changed_date", "recent", "modified_date", "confirmed_date", 
                                               "confirmed_modified_date", "closed_date", "warning", "note"),
             sep = 'NEWCOLUMN:') %>%
    filter(!is.na(status) & status != 'NA')
  
  weeks <- 2
  
  if (nrow(queries_full)==0){
    return("No Queries in Database.")
  }
  
  queries_full['recent'] <- as.logical(queries_full$recent)
  queries_full['ID'] <- as.character(queries_full$ID)
  
  fixed <- Sys.Date()
  today <- fixed
  indexes <- seq(1, weeks)
  t_cols <- c("Detected","Changed","Confirmed","Changed & Confirmed","Follow-up Requested","Dashboard Changed","Updated Form Value Unchanged","Closed","Indicated Data Change", "Update Form & Indicated Data Change")
  
  for (i in indexes){
    start <- Sys.time()
    queries <- queries_full
    
    queries['closed_fixed'] <- replace_na(as.Date(queries$closed_date, "%m/%d/%Y") <= fixed,FALSE)
    queries['changed_fixed'] <- replace_na(as.Date(queries$changed_date, "%m/%d/%Y") <= fixed,FALSE)
    queries['confirmed_fixed'] <- replace_na(as.Date(queries$confirmed_date, "%m/%d/%Y") <= fixed,FALSE)
    queries['detected_fixed'] <- replace_na(as.Date(queries$detected_date, "%m/%d/%Y") <= fixed,FALSE)
    
    queries['closed_dated'] <- as.Date(ifelse(queries$closed_fixed, queries$closed_date, NA), "%m/%d/%Y")
    queries['changed_dated'] <- as.Date(ifelse(queries$changed_fixed, queries$changed_date, NA), "%m/%d/%Y")
    queries['confirmed_dated'] <- as.Date(ifelse(queries$confirmed_fixed, queries$confirmed_date, NA), "%m/%d/%Y")
    queries['detected_dated'] <- as.Date(ifelse(queries$detected_fixed, queries$detected_date, NA), "%m/%d/%Y")
    
    queries <- queries %>% rowwise() %>%
      mutate(max_date= max(na.omit(c(detected_dated, changed_dated, confirmed_dated, changed_dated, closed_dated))))
    
    changed_confirmed <- c("Changed", "Confirmed")
    
    queries <- queries %>%
      mutate(status= NA) %>%
      mutate(status= ifelse(replace_na(detected_dated==max_date,FALSE), "Detected", status)) %>%
      mutate(status= ifelse(replace_na(changed_dated==max_date,FALSE), "Changed", status)) %>%
      mutate(status= ifelse(replace_na(confirmed_dated==max_date,FALSE), "Confirmed", status)) %>%
      mutate(status= ifelse(is.na(status)==FALSE & is.na(confirmed_dated)==FALSE & is.na(changed_dated)==FALSE & status %in% changed_confirmed,"Changed & Confirmed", status)) %>%
      mutate(status= ifelse(replace_na(closed_dated==max_date,FALSE), "Closed", status))
    
    queries <- queries %>%
      mutate(recent= replace_na(recent,FALSE)) %>%
      mutate(warning= ifelse(is.na(changed_date),NA, ifelse(as.Date(changed_date, "%m/%d/%Y") > as.Date(detected_date, "%m/%d/%Y"), ifelse(recent==TRUE, "WARNING: None Modified after Changed", NA), "WARNING: Detected after Changed"))) %>%
      select(colnames(queries))
    
    queries_count <- queries %>% group_by(facilitycode) %>% count(status)
    
    processed_data <- tibble('facilitycode'=unique(queries$facilitycode))
    
    for(new_col in t_cols){
      counts <- queries_count %>% filter(status==new_col)
      processed_data <- processed_data %>% rowwise() %>% mutate(!!new_col := ifelse(length(counts[counts$facilitycode==facilitycode,]$n)==0,0,counts[counts$facilitycode==facilitycode,]$n))
    }
    processed_data <- processed_data %>% rename(Site=facilitycode) %>% mutate(Site = paste(Site,format(fixed,"%b-%d"),sep=", "))
    
    if (i==1){
      processed_data_full <- processed_data
    } else{
      processed_data_full <- rbind(processed_data, processed_data_full)
    }
    fixed <- fixed - 7
  }
  
  
  
  fixed_names <- list("Closed"="MCC Closed Issue:\nClosed", "Updated Form Value Unchanged"="Open Issue:\nUpdated Form\nValue Unchanged", "Dashboard Changed"="Open Issue:\nDashboard Changed",
                      "Follow-up Requested"="Open Issue:\nFollow-up Requested", "Changed & Confirmed"="Site Addressed Issue:\nChanged & Confirmed", "Confirmed"="Site Addressed Issue:\nConfirmed",
                      "Changed"="Site Addressed Issue:\nChanged", "Detected"="Open Issue:\nUntouched", "Indicated Data Change"="Open Issue:\nIndicated Data Change",
                      "Update Form & Indicated Data Change"="Open Issue:\nUpdate Form &\nIndicated Data Change")
  
  sort_sites <- TRUE
  
  if(sort_sites==TRUE){
    sites_ordered <- processed_data_full %>% ungroup() %>% arrange(desc(Detected), Closed, Changed)
    sites_sorted <- str_sub(sites_ordered[str_detect(sites_ordered$Site,format(today,"%b-%d")),]$Site,end=3)
    dates_suffix <- rep(c(format(today-7,"%b-%d"),format(today,"%b-%d")),length(sites_sorted))
    site_order <- paste(rep(sites_sorted,each=2),dates_suffix,sep=", ")
    processed_data_full <- processed_data_full[match(site_order, processed_data_full$Site),]
  }
  
  p <- plotly::plot_ly(data = processed_data_full, x=~Site, y=~Detected, type = 'bar', name = unname(unlist(fixed_names['Detected']))) %>%
    add_trace(y = ~Changed, name = unname(unlist(fixed_names['Changed'])), marker = list(color = '#ff9933')) %>%
    add_trace(y = ~Confirmed, name = unname(unlist(fixed_names['Confirmed'])), marker = list(color = '#669933')) %>%
    add_trace(y = ~`Changed & Confirmed`, name = unname(unlist(fixed_names['Changed & Confirmed'])), marker = list(color = '#cc3333')) %>%
    add_trace(y = ~`Follow-up Requested`, name = unname(unlist(fixed_names['Follow-up Requested'])), marker = list(color = '#9966cc')) %>%
    add_trace(y = ~`Dashboard Changed`, name = unname(unlist(fixed_names['Dashboard Changed'])), marker = list(color = '#996666')) %>%
    add_trace(y = ~`Updated Form Value Unchanged`, name = unname(unlist(fixed_names['Updated Form Value Unchanged'])), marker = list(color = '#cc66cc')) %>%
    add_trace(y = ~`Indicated Data Change`, name = unname(unlist(fixed_names['Indicated Data Change'])), marker = list(color = '#cc66a0')) %>%
    add_trace(y = ~Closed, name = unname(unlist(fixed_names['Closed'])), marker = list(color = '#666666')) %>%
    add_trace(y = ~`Update Form & Indicated Data Change`, name = unname(unlist(fixed_names['Update Form & Indicated Data Change'])), marker = list(color = '#f0e690')) %>%
    plotly::layout(xaxis = list(title = "",categoryorder = "array", categoryarray = ~Site), yaxis = list(title = 'Count'), barmode = 'stack')
  
  html_page <- export_plotly(p)
  
  if(nrow(processed_data_full)==0){
    processed_data_full<-NA
  }
  
  return(html_page)
  
}



#' Consort Diagram No Definitive Event
#'
#' @description 
#' Visualizes study status data for studies without a definitive event. See functions consort_diagram,
#' dsmb_consort_diagram (all types) for related functions. The constructs completed, not_completed, 
#' missed_final_followup, and incomplete_final_followup are used in the last stage of the study, which
#' can be labelled by the final_period function parameter.
#' 
#' @param analytic analytic data set that must include study_id, screened, ineligible, eligible,
#' refused, consented, randomized, enrolled, adjudicated_discontinued, completed, 
#' safety_set, exclusive_safety_set, not_completed, not_expected, active, missed_final_followup, incomplete_final_followup
#' @param final_period labels the final follow-up period
#' @param not_expected_adjudicated whether to note that the Not Expected was adjudicated
#'
#' @return An HTML string containing an image tag with the base64-encoded consort diagram in PNG format.
#' @export
#'
#' @examples
#' consort_diagram_no_definitive_event("Replace with Analytic Tibble")
#' 
consort_diagram_no_definitive_event <- function(analytic, final_period="12 Month", not_expected_adjudicated=TRUE){
  analytic <- if_needed_generate_example_data(
    analytic,
    example_constructs = c("screened", "ineligible", "eligible", "refused", "consented", 
                           "randomized", "enrolled", 
                           "adjudicated_discontinued", "completed", "safety_set", 
                           "exclusive_safety_set", "not_completed", 
                           "not_expected", "active", "missed_final_followup", "incomplete_final_followup"),
    example_types = c("Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean",
                      "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean", "Boolean")) 
  
  df <- analytic %>% 
    select(study_id, screened, ineligible, eligible, refused, consented, randomized, enrolled, 
           adjudicated_discontinued, completed, safety_set, exclusive_safety_set, not_completed, not_expected, active, missed_final_followup, incomplete_final_followup)
  
  screened <- sum(analytic$screened, na.rm = TRUE)
  
  eligible_df <- df %>% 
    filter(screened)
  
  safety <- sum(df$safety_set, na.rm = TRUE)
  ex_safety <- sum(df$exclusive_safety_set, na.rm = TRUE)
  
  eligible <- sum(eligible_df$eligible, na.rm = TRUE)
  
  ineligible <- sum(eligible_df$ineligible, na.rm = TRUE)
  
  eligble_df <- eligible_df %>% 
    filter(eligible)
  
  refused <- sum(eligble_df$refused, na.rm = TRUE)
  
  not_refused_df <- eligble_df %>% 
    filter(refused == FALSE | is.na(refused))
  
  consented <- sum(not_refused_df$consented, na.rm = TRUE)
  
  # First identity (no construct used for not consented)
  not_consented <- eligible - (consented + refused)
  
  consented_df <- eligible_df %>% 
    filter(consented)
  
  randomized <- sum(consented_df$randomized, na.rm = TRUE)
  
  not_randomized_df <- consented_df %>% 
    filter(!randomized | is.na(randomized))
  
  ed_consented <- sum(not_randomized_df$adjudicated_discontinued, na.rm = TRUE)
  
  randomized_df <- consented_df %>% 
    filter(randomized)
  
  ed_randomized <- sum(randomized_df$adjudicated_discontinued, na.rm = TRUE)
  
  enrolled_df <- randomized_df %>% 
    filter(enrolled)
  
  enrolled <- sum(enrolled_df$enrolled, na.rm = TRUE)
  
  complete <- sum(enrolled_df$completed, na.rm = TRUE)
  not_complete <- sum(enrolled_df$not_completed, na.rm = TRUE)
  missed <- sum(enrolled_df$missed_final_followup, na.rm = TRUE)
  incomplete <- sum(enrolled_df$incomplete_final_followup, na.rm = TRUE)
  active <- sum(enrolled_df$active, na.rm = TRUE)
  not_expected <- sum(enrolled_df$not_expected, na.rm = TRUE)
  if(not_expected_adjudicated){
    not_expected_str= "Adjudicated Not Expected"
  } else{
    not_expected_str= "Not Expected"
  }
  
  consort_diagram <- grViz(paste0('
    digraph g {
      graph [layout=fdp, overlap = true, fontsize=1, splines=polyline]
      
      screened [style="rounded,filled", fillcolor="#a4d3ee", pos="6,12!", shape = box, width=2.4, height=1, label = "Screened (n=',screened,')"];
      ineligible [style="rounded,filled", fillcolor="#a4d3ee", pos="10,12!", shape = box, width=2.4, height=1, label = "Ineligible (n=',ineligible,')"];
      eligible [style="rounded,filled", fillcolor="#a4d3ee", pos="6,10!", shape = box, width=2.4, height=1, label = "Eligible (n=',eligible,')"];
      
      refused [style="rounded,filled", fillcolor="#a4d3ee", pos="10,10!", shape = box, width=2.4, height=1, label = "Not Consented (n=',not_consented,')\nRefused (n=',refused,')"];

      consented [style="rounded,filled", fillcolor="#a4d3ee", pos="6,8!", shape = box, width=2.4, height=1, label = "Consented (n=',consented,')"];
      
      randomized [style="rounded,filled", fillcolor="#a4d3ee", pos="6,6!", shape = box, width=2.4, height=1, label = "Randomized (n=',randomized,')"];

      ed_consented [style="rounded,filled", fillcolor="#a4d3ee", pos="10,8!", shape = box, width=2.4, height=1, label = "Adjudicated Discontinued (Consented) (n=',ed_consented,')"];
      
      ed_randomized [style="rounded,filled", fillcolor="#a4d3ee", pos="10,6!", shape = box, width=2.4, height=1, label = "Adjudicated Discontinued (Randomized) (n=',ed_randomized,')"];
      
      safety [style="rounded,filled", fillcolor="#a4d3ee", pos="2,6!", shape = box, width=2.4, height=1, label = "Full Safety Set (n=',safety,')\nSafety Set & Not Enrolled (n=',ex_safety,')"];
      
      enrolled [style="rounded,filled", fillcolor="#a4d3ee", pos="6,4!", shape = box, width=2.4, height=1, label = "Eligible and Enrolled (n=',enrolled,')"];

      active [style="rounded,filled", fillcolor="#a4d3ee", pos="2,2!", shape = box, width=2.4, height=1, label = "Active (n=',active,')"];
      not_expected [style="rounded,filled", fillcolor="#a4d3ee", pos="6,2!", shape = box, width=2.4, height=1, label = "',not_expected_str,' (n=',not_expected,')"];
      fu_complete [style="rounded,filled", fillcolor="#a4d3ee", pos="10,2!", shape = box, width=2.4, height=1, label = "',final_period,' Follow-Up Complete (n=',complete,')\n',final_period,' Follow-Up Incomplete (n=',incomplete,')\nNot Completed (n=',not_complete,')\nMissed (n=',missed,')"];

      # Relationships
      screened -> eligible
      screened -> ineligible
      eligible -> refused
      eligible -> consented
      consented -> randomized
      consented -> ed_consented
      randomized -> enrolled
      randomized -> ed_randomized
      enrolled -> active
      enrolled -> not_expected
      enrolled -> fu_complete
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

#' Visualize patient outcomes by ID over time
#'
#' @description 
#' Creates a timeline visualization for each patient showing events relative to time zero for SINGLE event outcomes.
#'
#' @param analytic analytic data set that must include study_id, facilitycode, events_data, outcome_data 
#' and time_zero
#' @param event_name specific event to track (will mark first occurrence specially)
#' @param random_sample optional integer to limit to a random sample of IDs
#' @param facilitycodes optional character vector to limit to a certain facilities
#' @param days_since_dz optional numeric keyowrd argument to filter only for rows whose time_zero occured 
#' at least that many days ago
#' @param sort_by_fu_days optional boolean that sorts the html by the span from time_zero of the most
#' available data we have
#'
#' @return An HTML string containing an image tag with the base64-encoded timeline visualization in PNG format.
#' @export
#'
#' @examples
#' outcome_by_id("Replace with Analytic Tibble", "test_outcome")
#' outcome_by_id("Replace with Analytic Tibble", "test_outcome", sort_by_followup_days = TRUE)
#' outcome_by_id("Replace with Analytic Tibble", "test_outcome", random_sample = 50, facilitycodes = c('AAA', 'AAB'))
#' 
outcome_by_id <- function(analytic, event_name, random_sample = NULL, facilitycodes = NULL, 
                          days_since_tz = 365, sort_by_fu_days = FALSE) {
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('outcome_data', 'enrolled', 'time_zero', 'facilitycode', 'events_data'), 
    example_types = c("(';', ',')NamedCategory['test_outcome']|Number|Number|Date|Date|NamedCategory['check' 'event']|Number|Number|Date",
                      'Boolean','Date','FacilityCode',
                      "(';', ',')Period|NamedCategory['test_outcome']|Form|NamedCategory['check' 'event']|Date"))
  
  
  # Check if required columns exist
  required_cols <- c("study_id", "facilitycode", "events_data", "outcome_data", "time_zero" , "enrolled")
  missing_cols <- required_cols[!required_cols %in% names(analytic)]
  
  if (length(missing_cols) > 0) {
    stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
  }
  
  analytic <- analytic %>% filter(enrolled == TRUE & !is.na(time_zero))

  if (!is.null(random_sample)) {
    sample_ids <- sample(unique(analytic$study_id), random_sample)
    analytic <- analytic %>% filter(study_id %in% sample_ids)
  }
  
  if (!is.null(facilitycodes)) {
    analytic <- analytic %>% filter(facilitycode %in% facilitycodes)
  }

  # Process the events_data column
  events_df <- analytic %>%
    select(study_id, facilitycode, events_data, outcome_data, time_zero) %>%
    separate_rows(events_data, sep = ";") %>%
    separate(events_data, into = c("period", "name", "form", "type", "date"), sep = ",") %>% 
    filter(name == event_name)
  
  # Parse the outcome_data
  outcome_raw <- analytic %>%
    select(study_id, outcome_data) %>%
    separate_rows(outcome_data, sep = ";") %>%
    separate(outcome_data, into = c("outcome_name", "target_days", "expected_days", 
                                   "time_zero", "outcome_date_extended", "outcome_type", 
                                   "outcome_days_extended", "outcome_days", "outcome_date"), 
             sep = ",") 

  outcome_parsed <- outcome_raw %>%
    mutate(target_days = as.numeric(target_days),
           expected_days = as.numeric(expected_days),
           outcome_days = as.numeric(outcome_days),
           outcome_days_extended = as.numeric(outcome_days_extended),
           time_zero = as.Date(time_zero),
           outcome_date = as.Date(outcome_date),
           outcome_date_extended = as.Date(outcome_date_extended)) %>% 
    filter(outcome_name == event_name)
  
  # Extract the information for the event of interest
  event_outcomes <- outcome_parsed %>% 
    filter(outcome_name == event_name) %>%
    select(study_id, target_days, expected_days, outcome_days, outcome_days_extended)
  
  # Convert date to proper format and join with outcome info
  dates_df <- events_df %>%
    mutate(date = as.Date(date),
           time_zero = as.Date(time_zero),
           days_from_zero = as.numeric(difftime(date, time_zero, units = "days")),
           patient_label = paste(facilitycode, study_id, sep = "-")) %>%
    # Filter out events before time_zero
    filter(days_from_zero >= 0) %>% 
    left_join(event_outcomes, by = "study_id") %>% 
    arrange(patient_label) %>% 
    filter((time_zero+days_since_tz)<Sys.Date()) %>% 
    select(-study_id, -facilitycode, -period) 
  
  patients_df <- dates_df %>%
    select(patient_label, outcome_days, outcome_days_extended, expected_days) %>% 
    distinct()
  
  # Get the global target_days (should be same for all patients)
  target_days <- unique(event_outcomes$target_days)[1]
  
  favorable_events_present <- nrow(events_df %>% filter(type == 'favorable_event')) > 0
  events_present <- nrow(events_df %>% filter(str_detect(type, 'event'))) > 0
  shape_breaks <- 16  # Circle for checks (always present)
  shape_labels <- "Check"
  if (events_present) {
    shape_breaks <- c(shape_breaks, 17)  
    shape_labels <- c(shape_labels, if(any(dates_df$type == "unfavorable_event")) "Unfavorable Event" else "Event")
  }
  if (favorable_events_present) {
    shape_breaks <- c(shape_breaks, 15)  
    shape_labels <- c(shape_labels, "Favorable Event")
  }
  
  # Create the plot
  g <- ggplot() +
    #solid black until outcome_days
    geom_segment(data = patients_df,
                aes(x = 0, y = patient_label,
                   xend = outcome_days,
                   yend = patient_label),
                size = 1) +
    
    geom_segment(data = dates_df %>% filter(type == 'favorable_event' & days_from_zero < outcome_days), 
                 aes(x = days_from_zero, 
                     y = patient_label, 
                     xend = outcome_days, yend = patient_label),
                 linetype = "dotted", size = 1, color = "green") +
    
    #if event occurs before expected days, then red dot line until expected days
    # Dotted line after first event until outcome_days
    geom_segment(data = patients_df %>% filter(outcome_days < expected_days), 
                 aes(x = outcome_days, 
                     y = patient_label, 
                     xend = expected_days, yend = patient_label),
                 linetype = "dotted", size = 1, color = "red") +
    
    # Dotted line after first event until outcome_days
    geom_segment(data = patients_df %>% filter(outcome_days < outcome_days_extended), 
                aes(x = outcome_days, 
                    y = patient_label, 
                    xend = outcome_days_extended, yend = patient_label),
                linetype = "dotted", size = 1) +
    
    # Vertical line at target_days
    geom_vline(xintercept = target_days, linetype = "dashed", color = "red") +
    
    # Event points - now with size mapping for "event" type
    geom_point(data = dates_df, 
              aes(x = days_from_zero, y = patient_label, color = form, 
                  shape = case_when(type == "check" ~ 16,
                                    type %in% c('event', 'unfavorable_event') ~ 17,
                                    type == 'favorable_event' ~ 15,
                                    TRUE ~ 16),
                  size = str_detect(type, "event"))) +
    scale_shape_identity(
      name = "Event type",
      guide = "legend",
      breaks = shape_breaks,
      labels = shape_labels) +
  
    # Formatting with classic paper theme
    scale_size_manual(values = c("TRUE" = 5, "FALSE" = 2), guide = "none") +
    scale_color_brewer(palette = "Set1", direction = -1) + 
    labs(title = paste("Patient outcomes tracking:", str_replace_all(event_name, "_"," ")),
         subtitle = "Solid line until first event or expected follow-up date. Red line at target date.",
         x = "Days from time zero",
         y = "Study ID") +
    theme_minimal() +
    theme(text = element_text(family = "serif"),
          plot.background = element_rect(fill = "white", color = NA),
          panel.grid.major = element_line(color = "gray90"),
          panel.grid.minor = element_line(color = "gray95"),
          axis.line = element_line(color = "black"),
          axis.ticks = element_line(color = "black"),
          legend.position = "bottom",
          plot.title = element_text(size = 14, face = "bold"),
          plot.subtitle = element_text(size = 10, face = "italic", margin = margin(b = 20)),  
          plot.margin = margin(t = 20, r = 20, b = 20, l = 20))  
  
  # Add annotation for target days mark
  g <- g + annotate("text", x = target_days, y = 0, 
                   label = paste0("Target (", target_days, " days)"), 
                   vjust = 2, color = "red")
  
  # section for arranging final output
  if (sort_by_fu_days) {
    order_df <- dates_df %>% 
      group_by(patient_label) %>%
      summarize(days_of_followup = max(days_from_zero)) %>%
      ungroup() %>%
      arrange(days_of_followup)
  } else {
    order_df <- dates_df %>% arrange(desc(patient_label))
  }
  order <- order_df %>%
    pull(patient_label) %>%
    unique()
  g <- g + scale_y_discrete(limits = order)
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 10, height = max(8, nrow(patients_df) * 0.2), units = 'in', dpi = 200, limitsize = FALSE)
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Patient outcomes timeline" style="max-width: 100%%; width: 100%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}


#' Weight Dearing adherence by ID
#'
#' @description 
#' Creates a timeline visualization for each patient showing adherence recording in text and call logs.
#' Will most likely work only for Weight Bearing, but potential changes to the adherence_data could make
#' this work for your study, so please contact an ADS member if you're interested in this visualization.
#' 
#' Data is filtered for enrolled participants.
#'
#' @param analytic analytic data set that must include study_id, facilitycode, adherence_data (adherence_data must
#' be a long file with four columns: week, redcap_pt_call_status, text_logs_status, combined_status)
#' @param random_sample optional integer to limit to a random sample of IDs
#' @param facilitycodes optional character vector to limit to a certain facilities
#'
#' @return An HTML string containing an image tag with the base64-encoded timeline visualization in PNG format.
#' @export
#'
#' @examples
#' adherence_by_id("Replace with Analytic Tibble")
#' adherence_by_id("Replace with Analytic Tibble", random_sample = 10, facilitycodes = c('AAA', 'AAB'))
#' 
adherence_by_id <- function(analytic, random_sample = NULL, facilitycodes = NULL) {
  cached_arg <- analytic
  analytic <- if_needed_generate_example_data(
    analytic, 
    example_constructs = c('adherence_data', 'facilitycode', 'enrolled'), 
    example_types = c("(';', ',')Number-U4|Boolean|Boolean|Boolean", 'FacilityCode', 'Boolean'))
  
  analytic <- analytic %>%
    filter(enrolled)
  
  if (!is.null(random_sample)) {
    sample_ids <- sample(unique(analytic$study_id), random_sample)
    analytic <- analytic %>% filter(study_id %in% sample_ids)
  }
  
  if (!is.null(facilitycodes)) {
    analytic <- analytic %>% filter(facilitycode %in% facilitycodes)
  }
  
  adherence_df <- analytic %>%
    select(study_id, facilitycode, adherence_data) %>%
    separate_rows(adherence_data, sep = ";") %>%
    separate(adherence_data, into = c("week", "redcap_pt_call_status", "text_logs_status", "combined_status"), sep = ",") %>%
    mutate(week = as.numeric(week))
  
  adherence_df <- adherence_df %>%
    mutate(patient_label = paste(facilitycode, study_id, sep = "-")) %>%
    arrange(patient_label) %>% 
    select(-study_id, -facilitycode) 
  
  if(length(cached_arg) == 1) {
    if (cached_arg == 'Replace with Analytic Tibble') {
      adherence_df <- adherence_df %>%
        group_by(patient_label, week) %>%
        slice(1) %>%
        ungroup()
      }
  }
  
  adherence_df <- adherence_df %>%
    mutate(combined_status = factor(combined_status, levels = c("TRUE", "FALSE")))
  
  first_nonadherent_or_last_adherent <- adherence_df %>%
    group_by(patient_label) %>%
    summarize(first_false_week = case_when(
        first(na.omit(combined_status)) == "TRUE" & any(combined_status == "FALSE", na.rm = TRUE) ~ 
          min(week[combined_status == "FALSE"], na.rm = TRUE),
        first(na.omit(combined_status)) == "TRUE" ~ max(week[combined_status == "TRUE"], na.rm = TRUE),
        TRUE ~ 0)
      ) %>%
    ungroup()
        
  g <- ggplot(adherence_df, aes(x = week, y = patient_label)) +
    geom_segment(
      data = first_nonadherent_or_last_adherent,
      aes(x = 0, y = patient_label, xend = first_false_week, yend = patient_label),
      inherit.aes = FALSE,
      color = "black",
      size = 1
    ) +
    geom_point(aes(color = combined_status), size = 3) +
    scale_color_manual(
      values = c("TRUE" = "forestgreen", "FALSE" = "firebrick"),
      name = "Adherence Status",
      labels = c("Adherent", "Non-Adherent")
    ) +
    labs(
      title = "Patient Adherence by Week",
      x = "Week",
      y = "Patient",
      color = "Status"
    ) +
    theme_minimal() +
    theme(
      text = element_text(family = "serif"),
      plot.title = element_text(size = 16, face = "bold"),
      axis.title.x = element_text(vjust = -1),
      axis.title.y = element_text(vjust = 1), 
      axis.text.y = element_text(size = 6),
      legend.position = "top", 
      legend.box = "horizontal",
      plot.margin = margin(t = 40, r = 20, b = 20, l = 20) 
    )
  
  temp_png_path <- tempfile(fileext = ".png")
  ggsave(temp_png_path, plot = g, width = 10, height = max(8, nrow(adherence_df %>% select(patient_label) %>% unique()) * 0.2), units = 'in', dpi = 200, limitsize = FALSE)
  image_data <- base64enc::base64encode(temp_png_path)
  img_tag <- sprintf('<img src="data:image/png;base64,%s" alt="Patient adherence timeline" style="max-width: 100%%; width: 100%%;">', image_data)
  file.remove(temp_png_path)
  
  return(img_tag)
}




#' Embed a ggplot as a base64 PNG image tag
#' @noRd
ggplot_img_tag <- function(plot, width, height, alt) {
  fig_path <- tempfile(fileext = ".png")
  ggplot2::ggsave(fig_path, plot, width = width, height = height, dpi = 150, bg = "white", limitsize = FALSE)
  tag <- sprintf('<img src="data:image/png;base64,%s" style="max-width:100%%" alt="%s"/>',
                 base64enc::base64encode(fig_path), alt)
  file.remove(fig_path)
  tag
}

#' Long visit values for a trajectory figure
#' @noRd
trajectory_data <- function(analytic, readings_construct, fields, value_field, score_family, score_families,
                            promis_construct = "promis_data") {
  event_levels <- c("injection_1", "injection_2", "2_week", "1_month", "2_month", "3_month")
  if (!is.null(score_family)) {
    d <- unpack_score_families(analytic, score_families, promis_construct = promis_construct) %>%
      filter(instrument == !!score_family, !is.na(score)) %>%
      transmute(study_id, set = "score", visit = as.character(visit), value = score, position = as.character(instrument))
    list(data = d, ylab = paste0(score_family, " score"))
  } else {
    d <- measurement_visit_means(unpack_measurement_readings(analytic, readings_construct, fields, value_field)) %>%
      filter(available) %>%
      transmute(study_id, set, visit = factor(event, levels = unique(c(event_levels, event))), value = mean, position)
    list(data = d, ylab = paste0("Location mean ", value_field))
  }
}

#' Draw participant trajectories
#' @noRd
trajectory_plot <- function(d, ylab, caption) {
  p <- ggplot2::ggplot(d, ggplot2::aes(x = visit, y = value, group = study_id, color = treatment_arm)) +
    ggplot2::geom_line(alpha = 0.6) + ggplot2::geom_point(size = 1.4) +
    ggplot2::facet_grid(set ~ position) +
    ggplot2::labs(x = "Visit", y = ylab, color = NULL, caption = caption) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1), legend.position = "bottom")
  ggplot_img_tag(p, 10, 3 + 2.2 * n_distinct(d$set), "Participant trajectories by visit")
}

#' Participant Trajectory Figure
#'
#' @description
#' Pooled participant values by visit from a packed measurement construct (one facet per
#' location and set) or from a score family, drawn from the same long tables as the
#' descriptive tables. Visits and sets are distinguished by facets. No treatment assignment
#' is used; see closed_trajectory_figure for the by-arm version.
#'
#' @param analytic analytic data set that must include study_id, enrolled and either the
#' readings construct or the score constructs
#' @param readings_construct packed measurement construct (ignored when score_family is set)
#' @param fields packed field names, including set, event and position
#' @param value_field the packed field holding the measurement
#' @param score_family optional name of a score family (or PROMIS-29 domain label) to plot instead
#' @param score_families named list from default_score_families
#' @param promis_construct packed PROMIS-29 construct whose domains can be named in score_family; NULL to omit
#'
#' @return An HTML img tag with the figure embedded as a data URI.
#' @export
#'
#' @examples
#' trajectory_figure("Replace with Analytic Tibble")
#' trajectory_figure("Replace with Analytic Tibble", score_family = "DLQI")
trajectory_figure <- function(analytic, readings_construct = "durometer_readings_set_1",
                              fields = c("set", "event", "position", "injection", "reading"), value_field = "reading",
                              score_family = NULL, score_families = default_score_families(),
                              promis_construct = "promis_data") {
  analytic <- if_needed_generate_example_data(
    analytic, example_constructs = c("enrolled", readings_construct, unlist(score_families, use.names = FALSE), promis_construct),
    example_types = c("Boolean", measurement_example_type(fields, value_field), rep("Number", length(unlist(score_families))),
                      if (!is.null(promis_construct)) promis_data_example_type))
  td <- trajectory_data(analytic, readings_construct, fields, value_field, score_family, score_families, promis_construct)
  d <- td$data %>% mutate(treatment_arm = "All participants")
  trajectory_plot(d, td$ylab, "Open display: pooled participants, no treatment assignment used")
}

#' Kaplan-Meier curve, pooled
#'
#' @description
#' Open (pooled) version of closed_kaplan_meier_curve(): one curve of the
#' cumulative probability of the outcome among all enrolled participants from day
#' 0 to outcome_length, with a shaded 95% confidence interval and a number-at-risk
#' row below it. No treatment assignment is used and no test is shown. Same event
#' coding: type "event" = 1, "check" = 0, anything else dropped; events after
#' outcome_length are censored there, and zero-day events are dropped when
#' remove_zero_day_events is TRUE. Built for the SEXTANT SAP (section 10.3).
#'
#' @param analytic analytic dataset with study_id, enrolled and the type and days
#' constructs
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
#' kaplan_meier_curve(analytic, "deep_ssi_primary_type", "deep_ssi_primary_days", 182, "Deep SSI")
#' }
kaplan_meier_curve <- function(analytic, type_construct, days_construct, outcome_length,
                               outcome_label = "Outcome", remove_zero_day_events = TRUE,
                               risk_times = c(0, 30, 60, 90, 120, 150, 182)) {
  df <- analytic %>%
    filter(enrolled) %>%
    transmute(type = .data[[type_construct]],
              days = as.numeric(.data[[days_construct]])) %>%
    mutate(outcome = case_when(type == "event" ~ 1, type == "check" ~ 0, TRUE ~ NA_real_)) %>%
    filter(!is.na(outcome), !is.na(days))
  if (remove_zero_day_events) {
    df <- df %>% filter(!(outcome == 1 & days == 0))
  }
  df <- df %>%
    mutate(outcome = ifelse(days > outcome_length, 0, outcome),
           days = pmin(days, outcome_length))
  if (nrow(df) == 0) {
    stop("no enrolled participants have both the type and days constructs")
  }

  fit <- survival::survfit(survival::Surv(days, outcome) ~ 1, data = df, conf.type = "log-log")
  s <- summary(fit, censored = TRUE)
  # Before the first event the interval has no width
  curve <- bind_rows(tibble(time = 0, surv = 1, lower = 1, upper = 1),
                     tibble(time = s$time, surv = s$surv, lower = s$lower, upper = s$upper)) %>%
    mutate(lower = ifelse(is.na(lower), surv, lower), upper = ifelse(is.na(upper), surv, upper))
  # Corners of each step, so that the shaded interval follows the curve
  band <- bind_rows(curve, curve %>% mutate(time = lead(time)) %>% filter(!is.na(time))) %>%
    arrange(time, desc(surv))

  risk_times <- risk_times[risk_times <= outcome_length]
  at_risk <- summary(fit, times = risk_times, extend = TRUE)
  risk <- tibble(time = at_risk$time, n = at_risk$n.risk, group = "All enrolled")

  color <- "#17365D"
  p_curve <- ggplot2::ggplot(curve, ggplot2::aes(x = time, y = 1 - surv)) +
    ggplot2::geom_ribbon(data = band, ggplot2::aes(ymin = 1 - upper, ymax = 1 - lower), fill = color, alpha = 0.15) +
    ggplot2::geom_step(linewidth = 1, color = color) +
    ggplot2::scale_x_continuous(limits = c(0, outcome_length), breaks = risk_times) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x, 1), "%")) +
    ggplot2::labs(x = "Days since definitive wound closure",
                  y = paste("Cumulative probability of", outcome_label)) +
    ggplot2::theme_minimal(base_family = "Helvetica", base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

  p_risk <- ggplot2::ggplot(risk, ggplot2::aes(x = time, y = group, label = n)) +
    ggplot2::geom_text(size = 3.6, color = color) +
    ggplot2::scale_x_continuous(limits = c(0, outcome_length), breaks = risk_times) +
    ggplot2::labs(x = NULL, y = NULL, title = "Number at risk") +
    ggplot2::theme_minimal(base_family = "Helvetica", base_size = 11) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(size = 11))

  fig_path <- tempfile(fileext = ".png")
  grDevices::png(fig_path, width = 9.5, height = 5.9, units = "in", res = 150, bg = "white")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1, heights = grid::unit(c(4.9, 1), "in"))))
  print(p_curve, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p_risk, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
  grDevices::dev.off()
  img_tag <- sprintf('<img src="data:image/png;base64,%s" style="max-width:100%%" alt="Kaplan-Meier curve, all enrolled participants"/>',
                     base64enc::base64encode(fig_path))
  file.remove(fig_path)
  return(img_tag)
}
