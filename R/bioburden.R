#' @title BioBurden monitoring and manuscript summary
#' @description Summarise one complete ADS export. Require exactly one scenario
#' and preserve unknown clinical results in the denominator accounting.
#' @param data A BioBurden ADS data frame with the scenario and common constructs.
#' @return A named list of display tables and plot data.
#' @export
bioburden_report <- function(data) {
  columns <- c(A="bb_verified",B="bb_best_guess",C="bb_historical")
  choice <- names(columns)[columns %in% names(data)]
  if (length(choice)!=1L) stop("Enable exactly one BioBurden scenario in AFS.")
  common <- c("study_id","enrolled","screened","eligible","consented","refused","facilitycode",
    "consent_date","ineligible","ineligibility_reasons","completed","not_completed","not_expected",
    "followup_data","outcome_ascertainment_12mo","dwc_date","dwc_specimen_received_date",
    "dwc_specimen_tissue_received","dwc_specimen_adequate","dwc_culture_result","abx_long_file",
    "dwc_antibiotic_regimen","late_deep_infection_status","late_infection_organism_data",
    "sae_count","protocol_deviation_screen_consent","protocol_deviation_procedural",
    "protocol_deviation_administrative","complication_data","bb_demographics","bb_review_inputs",
    "bb_prescription_review","bb_outcome_review","sex","race","ethnicity","tobacco_use",
    "injury_gustilo","injury_classification_ao_ota","injury_amputation","soft_tissue_closure")
  missing <- setdiff(common,names(data))
  if (length(missing)) stop("Missing ADS columns: ",paste(missing,collapse=", "))
  if (anyNA(data$study_id) || anyDuplicated(data$study_id)) stop("Expected unique, complete study IDs")
  flag <- function(x) {
    x <- toupper(as.character(x))
    if (!all(is.na(x) | x %in% c("1","0","TRUE","FALSE"))) stop("Invalid Boolean in ADS export")
    x %in% c("1","TRUE")
  }
  named <- function(x) !is.na(x) & nzchar(x)
  label <- function(x) ifelse(named(x),as.character(x),"Unknown")
  freq <- function(x) {
    z <- sort(base::table(label(x)),decreasing=TRUE)
    data.frame(Value=names(z),Participants=as.integer(z))
  }
  pct <- .bb_share
  read <- function(x) lapply(x,function(y) if (named(y)) jsonlite::fromJSON(y))
  field <- function(records,key) vapply(records,function(x) {
    z <- x[[key]]
    if (is.null(z)) NA_character_ else as.character(z)
  },character(1),USE.NAMES=FALSE)
  en <- data[flag(data$enrolled),,drop=FALSE]
  n <- nrow(en)
  if (!n || anyNA(en$dwc_date)) stop("Expected enrolled participants with index collection dates")
  all_records <- read(data[[columns[choice]]])
  if (!all(field(all_records,"mode") %in% choice)) stop("Mixed or incomplete BioBurden scenarios")
  records <- all_records[flag(data$enrolled)]
  extract <- function(key) field(records,key)
  culture <- extract("culture")
  known <- culture %in% c("Positive","Negative")
  positive <- culture=="Positive"
  negative <- culture=="Negative"
  outcome <- extract("infection")
  available <- outcome!="Unknown"
  event <- outcome=="Late infection"
  tibia <- flag(extract("tibia"))
  regimen <- extract("regimen")
  days <- as.numeric(extract("days"))
  vote <- extract("vote")
  rated <- named(vote)
  identified <- named(regimen)
  linked <- extract("vote_source") %in% "ID-linked ballot"
  proposed <- flag(extract("proposal"))
  stopifnot(all(culture %in% c("Positive","Negative","Unknown")),
    all(outcome %in% c("Late infection","No late infection","Unknown")),
    all(!rated | positive),all(!identified | positive),all(!proposed | en$dwc_culture_result=="Unknown"),
    all(culture[!proposed]==en$dwc_culture_result[!proposed]))
  if (choice=="A" && any(proposed)) stop("Proposals found in the verified analysis")
  vote_levels <- c("300","210","120","201","030","111","021","102","012","003")
  regimens <- c("Ancef only","Ancef + gentamicin","Ancef + vancomycin",
                "Ancef + vancomycin + gentamicin","Ancef + vancomycin + tobramycin","Other")
  stopifnot(all(vote[rated] %in% vote_levels),all(regimen[identified] %in% regimens))
  compare <- function(measure,ours,paper) data.frame(Measure=measure,Observed=ours,
    Manuscript=paper,Difference=ours-paper,check.names=FALSE)
  key <- compare(c("Known closure culture","Growth","No growth","Classified regimen",
    "Rated","Rated with outcome","Late infections among rated","Table 6 cohort"),
    c(sum(known),sum(positive),sum(negative),sum(identified),sum(rated),
      sum(rated & available),sum(rated & event),sum(tibia)),c(646,206,440,195,195,195,45,601))
  gaps <- data.frame(Measure=c("No closure classification","Provisional culture used",
    "No regimen","No duration","No rating","Missing both regimen and rating",
    "Rated without regimen","Regimen without rating","Rated without outcome",
    "Regimen, rating and outcome all known","Table 6 without outcome"),
    Participants=c(sum(!known),sum(proposed),sum(positive & !identified),
      sum(positive & is.na(days)),sum(positive & !rated),sum(positive & !rated & !identified),
      sum(rated & !identified),sum(identified & !rated),sum(rated & !available),
      sum(identified & rated & available),sum(tibia & !available)),
    Denominator=c(n,n,rep(sum(positive),4),sum(rated),sum(identified),sum(rated),sum(positive),sum(tibia)))
  gaps$Share <- pct(gaps$Participants,gaps$Denominator)
  flow <- c("Screened"="screened","Eligible"="eligible","Consented"="consented","Refused"="refused",
            "Enrolled"="enrolled","Completed"="completed","Not completed"="not_completed","Not expected"="not_expected")
  totals <- function(x,cols) vapply(cols,function(k) sum(flag(x[[k]])),integer(1))
  disposition <- totals(data,flow)
  disposition[6:8] <- totals(en,flow[6:8])
  out <- !flag(data$enrolled)
  failed <- flag(data$ineligible)
  reason <- named(data$ineligibility_reasons)
  disposition <- c(disposition,"Completed outside enrollment"=sum(out & flag(data$completed)),
    "Discontinued and not expected"=sum(flag(en$not_completed) & flag(en$not_expected)),
    "Ineligible"=sum(failed),"Ineligible with displayed reason"=sum(failed & reason),
    "Ineligible without displayed reason"=sum(failed & !reason),
    "Unknown eligibility"=sum(!failed & !flag(data$eligible)))
  sites <- split(data,label(data$facilitycode))
  by_site <- as.data.frame(do.call(rbind,lapply(sites,totals,cols=flow[c(1,2,3,5)])))
  by_site <- data.frame(Site=names(sites),by_site,row.names=NULL)
  enrollment <- sort(as.Date(en$consent_date))
  time <- data.frame(Date=enrollment,Enrolled=seq_along(enrollment))
  categories <- function(x,cols) dplyr::bind_rows(lapply(names(cols),function(k)
    data.frame(Measure=k,freq(x[[cols[[k]]]]),check.names=FALSE)))
  demographics <- categories(en,c(Sex="sex",Race="race",Ethnicity="ethnicity",
    Tobacco="tobacco_use",Gustilo="injury_gustilo",Classification="injury_classification_ao_ota",
    Amputation="injury_amputation",Closure="soft_tissue_closure"))
  specimen <- c("Index collection"=sum(named(en$dwc_date)),"Recorded receipt"=sum(named(en$dwc_specimen_received_date)),
    "Tissue received"=sum(flag(en$dwc_specimen_tissue_received)),"Adequate"=sum(flag(en$dwc_specimen_adequate)),
    "Recorded course"=sum(named(en$abx_long_file)),"Closure window"=sum(named(en$dwc_antibiotic_regimen)),
    "Known result without receipt date"=sum(known & !named(en$dwc_specimen_received_date)))
  visit <- vapply(strsplit(as.character(en$followup_data),";",fixed=TRUE),function(x) {
    rows <- strsplit(x,",",fixed=TRUE)
    hits <- Filter(function(y) length(y)>=4 && identical(y[2:3],c("12 Month","Overall")),rows)
    if (length(hits)>1L) stop("Repeated overall follow-up")
    if (length(hits)) hits[[1]][4] else "Unknown"
  },character(1))
  follow <- dplyr::count(data.frame(Visit=visit,Source=label(en$outcome_ascertainment_12mo),
     Outcome=outcome),Visit,Source,Outcome,name="Participants")
  consent <- data[flag(data$consented),,drop=FALSE]
  safety <- c("At least one SAE"=sum(as.numeric(en$sae_count)>0,na.rm=TRUE),
    "SAE count missing"=sum(is.na(en$sae_count)),"CRF09 readmission complication"=sum(named(en$complication_data)),
    "Screening or consent deviation"=sum(named(consent$protocol_deviation_screen_consent)),
    "Procedural deviation"=sum(named(consent$protocol_deviation_procedural)),
    "Administrative deviation"=sum(named(consent$protocol_deviation_administrative)))
  values <- read(en$bb_demographics)
  groups <- names(values[[1]])
  if (!length(groups) || !all(vapply(values,function(x) identical(names(x),groups),logical(1)))) stop("Missing Table 2 strata")
  strata <- dplyr::bind_rows(lapply(groups,function(k) {
    x <- label(field(values,k))
    levels <- sort(unique(x[known]))
    data.frame(Characteristic=rep(k,length(levels)),Value=levels,Total=tabulate(match(x[known],levels),length(levels)),
               Negative=tabulate(match(x[negative],levels),length(levels)),Positive=tabulate(match(x[positive],levels),length(levels)))
  }))
  strata <- .bb_manuscript_strata(strata)
  paper <- c(Staphylococcus=64,Enterobacter=39,Enterococcus=26,Pseudomonas=21,Serratia=16,
    Stenotrophomonas=16,Bacillus=15,Acinetobacter=13,Diphtheroids=11,Streptococcus=8,
    Achromobacter=4,Aeromonas=4,Citrobacter=4,Clostridium=2,Flavimonas=2,Klebsiella=2,
    Propionibacterium=2,Escherichia=1,Gemella=1,Micrococcus=1,Myroides=1,Nocardia=1,
    Nonfermenter=1,Prevotella=1,Proteus=1,Providencia=1,"Other anaerobes/fungi"=27)
  organisms <- lapply(records,function(x) unique(x$genera))
  genera <- union(names(paper),unlist(organisms,use.names=FALSE))
  classes <- extract("genus_category")
  by_genus <- function(keep) vapply(genera,function(g) sum(vapply(organisms[keep],
    function(x) g %in% x,logical(1))),integer(1))
  microbes <- compare(genera,by_genus(positive),unname(paper[genera]))
  microbes$Single <- by_genus(classes %in% "Single")
  microbes$Multiple <- by_genus(classes %in% "Multiple")
  classification <- compare(c("Single","Multiple","Unresolved"),
    tabulate(match(classes,c("Single","Multiple","Unresolved")),3),c(154,52,NA))
  drugs <- compare(regimens,tabulate(match(regimen,regimens),6),c(84,13,6,1,8,83))
  drugs$Rated <- tabulate(match(regimen[rated],regimens),6)
  drugs$DaysKnown <- tabulate(match(regimen[!is.na(days)],regimens),6)
  drugs$TwoOrMoreDays <- tabulate(match(regimen[which(days>=2)],regimens),6)
  votes <- compare(vote_levels,tabulate(match(vote,vote_levels),10),c(9,7,10,20,31,23,13,14,24,44))
  names(votes)[1] <- "Votes"
  votes$Linked <- tabulate(match(vote[linked],vote_levels),10)
  votes$Known <- tabulate(match(vote[available],vote_levels),10)
  votes$Infections <- tabulate(match(vote[event],vote_levels),10)
  votes$PaperInfections <- c(2,1,2,10,5,0,4,2,9,10)
  outcomes <- function(mask) {
    total <- sum(mask)
    known <- sum(mask & available)
    cases <- sum(mask & event)
    data.frame(N=total,Known=known,Unknown=total-known,Infections=cases,Rate=pct(cases,known))
  }
  measures <- list("All enrolled"=rep(TRUE,n),"Growth"=positive,"Rated"=rated,
    "ID-linked rating"=linked,"Inferred or proposed rating"=rated & !linked,
    "Effective or likely effective"=extract("rating") %in% c("Effective","Likely effective"),
    "Not likely effective"=extract("rating") %in% "Not likely effective",
    "Growth without rating"=positive & !rated,"Table 6 cohort"=tibia)
  rates <- dplyr::bind_rows(lapply(measures,outcomes),.id="Group")
  taxa <- unlist(lapply(read(en$late_infection_organism_data[tibia & event]),function(x) unique(x$group)),use.names=FALSE)
  causes <- if (length(taxa)) freq(taxa) else data.frame(Value="No linked organisms",Participants=0L)
  list(scenario=choice, title=switch(choice,A="Clinical evidence",B="Best guess",C="Historical sensitivity"),
    n=n, key=key,gaps=gaps,flow=data.frame(Stage=names(disposition),Participants=unname(disposition)),
    sites=by_site,time=time,demographics=demographics,
    ineligible=freq(unlist(strsplit(as.character(stats::na.omit(data$ineligibility_reasons[failed])),";\\s*"))),
    specimens=data.frame(Measure=names(specimen),Participants=unname(specimen),Share=pct(specimen,n)),
    followup=follow,safety=data.frame(Measure=names(safety),Participants=unname(safety),Denominator=rep(c(n,nrow(consent)),each=3)),
    examples=.bb_ballots(),strata=strata,classification=classification,microbes=microbes,drugs=drugs,
    medications=freq(extract("drug_source")[positive]),votes=votes,sources=freq(extract("vote_source")[positive]),
    rates=rates,fractures=rates[rates$Group=="Table 6 cohort",],causes=causes,outcome_evidence=freq(extract("outcome_source")))
}

#' @title Format an aggregate BioBurden table
#' @param x A report summary data frame.
#' @return An HTML table with escaped cells.
#' @export
bioburden_table <- function(x) {
  kableExtra::kbl(x,format="html",escape=TRUE,row.names=FALSE) |>
    kableExtra::kable_styling(bootstrap_options=c("striped","condensed"),full_width=FALSE,position="left")
}

#' @title BioBurden enrollment figures
#' @param report A summary returned by bioburden_report.
#' @param kind Either sites or time.
#' @return An enrollment plot.
#' @export
bioburden_enrollment <- function(report,kind=c("sites","time")) {
  kind <- match.arg(kind)
  p <- if (kind=="sites") {
    ggplot2::ggplot(report$sites,ggplot2::aes(x=stats::reorder(Site,Enrolled),y=Enrolled)) +
      ggplot2::geom_col(fill="#116960") + ggplot2::coord_flip() + ggplot2::labs(x="Site",y="Enrolled")
  } else {
    ggplot2::ggplot(report$time,ggplot2::aes(x=Date,y=Enrolled)) +
      ggplot2::geom_step(colour="#116960",linewidth=1) + ggplot2::labs(x="Consent date",y="Cumulative enrollment")
  }
  p + ggplot2::theme_minimal() + ggplot2::labs(subtitle=paste(report$title,"·",report$n,"enrolled"))
}

# Printed values from the December 2023 manuscript. Preserve the printed 12.
.bb_manuscript_strata <- function(observed) {
  paper <- utils::read.delim(text = "Characteristic|Value|PaperTotal|PaperNegative|PaperPositive
Age|18–34|265|187|78
Age|35–64|381|253|12
Gender|Female|136|89|47
Gender|Male|510|351|159
BMI|<25|192|138|54
BMI|25–<30|210|139|71
BMI|30–<35|139|96|43
BMI|≥35|104|66|38
Diabetes|No|603|413|190
Diabetes|Yes|43|27|16
Smoking|Never/former|343|237|106
Smoking|Current|297|200|97
Time to WC (days)|1–7|363|269|94
Time to WC (days)|>7–11|143|91|52
Time to WC (days)|>11|138|78|60
Closure type|DPC|244|169|75
Closure type|Flap|307|212|95
Closure type|STSG|81|48|33
Closure type|VAC only/missing|14|11|3
Bone segment|Shaft (OTA 42)|384|271|113
Bone segment|Proximal (OTA 41)|60|42|18
Bone segment|Distal (OTA 43)|136|94|42
Bone segment|N/A – traumatic amputation|66|33|33
OFC muscle|Minimal damage|123|97|26
OFC muscle|Damage, functional|338|242|96
OFC muscle|Damage, non-functional|119|68|51
OFC muscle|N/A – traumatic amputation|66|33|33
OFC bone loss|None|137|101|36
OFC bone loss|Contact|253|188|65
OFC bone loss|Segmental|190|118|72
OFC bone loss|N/A – traumatic amputation|66|33|33
OFC contamination|None/minimal|151|119|32
OFC contamination|Surface contamination|266|185|81
OFC contamination|Embedded|163|103|60
OFC contamination|N/A – traumatic amputation|66|33|33", sep="|", quote="", stringsAsFactors=FALSE)
  out <- dplyr::full_join(paper,observed,by=c("Characteristic","Value"),relationship="one-to-one")
  for (key in c("Total","Negative","Positive")) out[[key]][is.na(out[[key]])] <- 0L
  out[c("Characteristic","Value","Total","PaperTotal","Negative","PaperNegative","Positive","PaperPositive")]
}

.bb_ballots <- function() {
  data.frame(
    Ballot=c("Example 1","","","","Example 2","","Example 3","","Example 4","","","","Example 5"),
    Microbiology=c("MSSA","","","","Serratia marcescens","","Enterobacter cloacae","",
      "Enterococcus species, not VRE","Bacillus species","Stenotrophomonas maltophilia","Alternaria species","Citrobacter braakii"),
    Antibiotic=c("Ampicillin/Sulbactam","Ancef","Clindamycin","Vancomycin","Ancef","Gentamicin","Ancef",
      "Piperacillin/Tazobactam","Ampicillin","","","","Ancef"),
    Start=c("WC−1","WC","WC","WC","WC−6","WC","WC","WC−7","WC−7","","","","WC−3"),
    Duration=c("7 days","1 day (redosed Rx)","1 day","6 days","8 days","3 days","1 day","14 days","10 days","","","","7 days"),
    Vote=c("All effective","","","","2 effective, 1 not effective","","2 effective, 1 not effective","",
      "2 effective, 1 not effective","","","","All not effective"))
}

.bb_share <- function(n,d) {
  if (length(d)==1L) d <- rep(d,length(n))
  if (length(n)!=length(d)) stop("Expected one denominator or one for each count")
  ifelse(is.na(d) | d<=0,"No denominator",ifelse(is.na(n),"Unknown",sprintf("%d/%d (%.1f%%)",n,d,100*n/d)))
}
