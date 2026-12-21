#' @title BioBurden clinical evidence and reconstruction checks
#' @description Summarise clinical associations, missing observations, sensitivity analyses and the overlap of cultures, prescriptions and initial ballots.
#' @param data The original ADS export containing the primary result and evidence columns.
#' @return Named aggregate tables for the combined report.
#' @export
bioburden_review <- function(data) {
  yes <- function(x) toupper(as.character(x)) %in% c("TRUE","1")
  decode <- function(x) lapply(x,function(s) if(!is.na(s)) jsonlite::fromJSON(s))
  field <- function(x,k) vapply(x,function(v) {
    z <- v[[k]]
    if(length(z)) as.character(z) else NA_character_
  },character(1),USE.NAMES=FALSE)
  nested <- function(x,k) lapply(x,function(v) v[[k]])
  counts <- function(x) {
    t <- sort(table(x),decreasing=TRUE)
    data.frame(Reason=names(t),People=as.integer(t))
  }
  if (anyDuplicated(data$study_id) || anyNA(data$study_id)) stop("Expected one row per participant")
  d <- data[yes(data$enrolled),,drop=FALSE]
  a <- decode(d$manuscript_results)
  lab <- decode(d$panel_review_evidence)
  scan <- nested(lab,"review")
  if(length(a)!=nrow(d) || !all(field(a,"definition") %in% "clinical-2") ||
     !all(field(lab,"schema") %in% "bb-review-2")) stop("Use the current ADS constructs and second release of the lab worksheet.")
  rx <- nested(decode(d$prescription_evidence),"checked")
  ep <- decode(d$late_deep_infection_evidence)
  prev <- nested(a,"previous")
  expanded <- nested(a,"expanded")
  culture <- field(a,"culture")
  status <- field(a,"infection")
  known <- status!="Unknown"
  event <- status=="Late infection"
  pos <- culture=="Positive"
  early <- field(ep,"first_deep_day") %in% c("1","2")
  binary <- yes(field(scan,"binary_only"))
  vote <- field(a,"vote")
  linked <- !is.na(vote)
  checked <- field(rx,"group")
  classified <- !is.na(checked)
  named <- yes(field(rx,"fully_named"))
  concordant <- linked & yes(field(a,"exact_organisms")) & yes(field(a,"group_agreement"))
  tissue <- field(scan,"tissue")
  week <- yes(field(scan,"week"))
  clear <- yes(field(scan,"clear"))
  assumed <- rep(FALSE,nrow(d))
  strict <- yes(field(a,"tibia"))
  n <- nrow(d)
  stopifnot(all(!binary | culture=="Unknown"),all(!linked | pos),
            all(!linked | field(a,"vote_source")=="ID-linked ballot"),
            all(status==d$late_deep_infection_status))
  clinical <- data.frame(age=as.numeric(d$age),year=as.numeric(substr(d$dwc_date,1,4)),
    sex=d$sex,smoking=d$current_smoking_status,diabetes=d$diabetes,site=d$facilitycode,
    injury=ifelse(yes(d$injury_amputation),"Amputation",as.character(d$injury_gustilo)),
    contamination=d$ota_ofc_contamination)
  estimate <- function(label,exposure=culture,endpoint=status,keep=rep(TRUE,n),model=1L) {
    ok <- keep & exposure!="Unknown"
    y <- endpoint=="Late infection"
    observed <- endpoint!="Unknown"
    g <- ok & exposure=="Positive"
    h <- ok & exposure=="Negative"
    cases <- c(sum(y & g),sum(y & h))
    denominator <- c(sum(observed & g),sum(observed & h))
    total <- c(sum(g),sum(h))
    clinical$growth <- as.integer(exposure=="Positive")
    clinical$case <- as.integer(y)
    f <- list(case~growth,case~growth+injury,case~growth+injury+factor(site),
      case~growth+injury+age+sex+smoking+diabetes+year+factor(site),
      case~growth+injury+age+sex+smoking+diabetes+year+contamination+factor(site))[[model]]
    z <- clinical[ok & observed & stats::complete.cases(clinical[all.vars(f)]),,drop=FALSE]
    fit <- function(x) tryCatch(unname(stats::coef(stats::lm(f,data=x,na.action=stats::na.fail))["growth"])*100,
                                error=function(e) NA_real_)
    point <- fit(z)
    sites <- unique(z$site)
    m <- length(sites)
    leave <- vapply(sites,function(k) fit(z[z$site!=k,,drop=FALSE]),numeric(1))
    margin <- if(m>1L) stats::qt(.975,m-1)*sqrt((m-1)/m*sum((leave-mean(leave))^2)) else NA_real_
    data.frame(Analysis=label,Eligible=sum(ok),Analyzed=nrow(z),Centers=m,
      Growth=.bb_share(cases[1],denominator[1]),Negative=.bb_share(cases[2],denominator[2]),
      Difference=round(point,2),Low=round(point-margin,2),High=round(point+margin,2),
      LeaveMin=if(m) round(min(leave),2) else NA_real_,LeaveMax=if(m) round(max(leave),2) else NA_real_)
  }
  estimates <- rbind(estimate("Observed"),estimate("Injury",model=2),
    estimate("Injury and center",model=3),estimate("Expanded adjustment",model=4),
    estimate("No amputation",keep=!yes(d$injury_amputation)),
    estimate("No amputation, adjusted",keep=!yes(d$injury_amputation),model=5),
    estimate("Omit days 1 and 2 events",keep=!early),estimate("Concordant held negatives",ifelse(binary,"Negative",culture)),
    estimate("Tissue alone",tissue),estimate("Lab within seven days",ifelse(week,culture,"Unknown")),
    estimate("Clear scan support",ifelse(clear,culture,"Unknown")),
    estimate("Through day 335",endpoint=field(ep,"day335")),estimate("Paired follow-up",endpoint=field(ep,"paired")),
    estimate("Hold discordant negatives",endpoint=ifelse(!event & yes(field(ep,"discordant_deep_fields")),"Unknown",status)))
  tally <- function(label,k,endpoint=status) {
    observed <- endpoint!="Unknown"
    cases <- endpoint=="Late infection"
    data.frame(Group=label,N=sum(k),Known=sum(k & observed),Missing=sum(k & !observed),
      Infections=sum(k & cases),Rate=.bb_share(sum(k & cases),sum(k & observed)))
  }
  bridge <- rbind(tally("Accepted growth",pos),tally("Checked prescription",pos & classified),
    tally("ID-linked ballot",linked),tally("Checked and linked",linked & classified),
    tally("Exact organisms and same group",concordant),tally("Also fully named",concordant & named),
    tally("Previous primary prescription",!is.na(field(prev,"regimen"))),
    tally("Previous primary rating",!is.na(field(prev,"vote"))),
    tally("Both under previous rules",!is.na(field(prev,"regimen")) & !is.na(field(prev,"vote"))),
    tally("Expanded inference on accepted growth",!is.na(field(expanded,"vote"))),
    tally("Strict fractures",strict))
  if ("historical_manuscript_results" %in% names(d)) {
    cview <- decode(d$historical_manuscript_results)
    assumed <- field(cview,"outcome_source") %in% "Assumed negative from simplified follow-up"
    cy <- field(cview,"infection")
    cr <- !is.na(field(cview,"vote"))
    ct <- yes(field(cview,"tibia"))
    bridge <- rbind(bridge,tally("C rated",cr,cy),tally("C rated without assumed negatives",cr & !assumed,cy),
      tally("C fractures",ct,cy),tally("C fractures without assumed negatives",ct & !assumed,cy))
  }
  # Independent Wilson score intervals combined with Newcombe's method.
  comparison <- function(label,keep=linked,code=vote,endpoint=status) {
    arm <- function(m) {
      use <- keep & m
      total <- sum(use)
      observed <- sum(use & endpoint!="Unknown")
      cases <- sum(use & endpoint=="Late infection")
      p <- cases/observed
      z <- stats::qnorm(.975)
      center <- (p+z^2/(2*observed))/(1+z^2/observed)
      half <- z*sqrt(p*(1-p)/observed+z^2/(4*observed^2))/(1+z^2/observed)
      list(rate=.bb_share(cases,observed),p=p,lo=center-half,hi=center+half,
           min=cases/total,max=(cases+total-observed)/total)
    }
    high <- arm(code %in% c("300","210","120","201","030","111"))
    low <- arm(code %in% c("021","102","012","003"))
    delta <- low$p-high$p
    data.frame(Comparison=label,Higher=high$rate,Lower=low$rate,Difference=round(100*delta,2),
      Low=round(100*(delta-sqrt((low$p-low$lo)^2+(high$hi-high$p)^2)),2),
      High=round(100*(delta+sqrt((low$hi-low$p)^2+(high$p-high$lo)^2)),2),
      Worst=round(100*(low$min-high$max),2),Best=round(100*(low$max-high$min),2))
  }
  contrasts <- rbind(comparison("Linked"),comparison("Omit three-way split",linked & !vote %in% "111"),
    comparison("Checked and linked",linked & classified),comparison("Concordant",concordant),
    comparison("Also fully named",concordant & named),comparison("Omit early events",linked & !early),
    comparison("Through day 335",endpoint=field(ep,"day335")),comparison("Paired follow-up",endpoint=field(ep,"paired")),
    comparison("Previous reconstruction",pos,field(prev,"vote")),comparison("Expanded inference",pos,field(expanded,"vote")))
  prescriptions <- dplyr::bind_rows(lapply(c(Checked="group",Prophylaxis="prophylaxis",Systemic="systemic",
    Elapsed="elapsed",Day0="day0",Day1="day1"),function(k) {
      alt <- field(rx,k)
      data.frame(All=sum(!is.na(alt)),Growth=sum(pos & !is.na(alt)),Lost=sum(pos & classified & is.na(alt)),
        Gained=sum(pos & !classified & !is.na(alt)),Changed=sum(pos & checked!=alt,na.rm=TRUE))
    }),.id="Definition")
  selected <- pos & classified
  two <- field(rx,"two_dates")
  duration <- c("Two or more recorded dates"=sum(selected & two=="yes"),
    "One recorded date with complete timing"=sum(selected & two=="no"),"Uncertain"=sum(selected & two=="unknown"),
    "Two dates using shorter span"=sum(selected & as.integer(field(rx,"shorter_dates"))>=2,na.rm=TRUE),
    "Two start or repeat dates"=sum(selected & as.integer(field(rx,"start_dates"))>=2,na.rm=TRUE),
    "Fully named agents"=sum(selected & named),"Wound treatment indicated"=sum(selected & yes(field(rx,"wound_treatment"))),
    "Deep infection during days 1 or 2"=sum(selected & early))
  linkage <- decode(d$late_infection_organism_data)
  exact <- vapply(linkage,function(z) any(yes(z$exact)),logical(1))
  time <- as.integer(as.Date(d$lab_collection_date)-as.Date(d$dwc_date))
  index <- yes(field(ep,"index_codes"))
  both <- d$outcome_ascertainment_12mo %in% "Both sources"
  measures <- c("Index surgical complication code"=sum(index),
    "Index code without CRF09 complication"=sum(index & is.na(d$complication_data)),
    "Both follow-up sources"=sum(both),"Both sources, strict outcome unknown"=sum(both & !known),
    "Lab collection date linked"=sum(!is.na(time)),"Lab date differs from draw"=sum(time!=0,na.rm=TRUE),
    "Growth attributable to fungal result only"=sum(pos & tissue=="Negative"),
    "Known culture with held growth lead"=sum(culture!="Unknown" & lengths(nested(scan,"held_growth"))>0),
    "Weak accepted tests"=sum(lengths(nested(scan,"weak_tests"))),
    "Held agreeing negatives"=sum(binary),"Enrolled with historical ballot but no accepted growth"=sum(!pos & yes(field(lab,"history"))),
    "Prior strict inferences"=sum(field(prev,"vote_source") %in% "Inferred strict"),
    "Prior calendar inferences"=sum(field(prev,"vote_source") %in% "Inferred calendar"),
    "Prior duration from history"=sum(field(prev,"duration_source") %in% "Historical"),
    "Split votes with observed outcome"=sum(vote %in% "111" & known),
    "C assumed negatives"=sum(assumed),"C assumed negatives with interview signal"=sum(assumed & yes(field(ep,"interview_signal"))),
    "All without traumatic amputation"=sum(!yes(d$injury_amputation)),
    "Strict fracture infections with organism links"=sum(strict & event & lengths(linkage)>0),
    "Exact date links"=sum(strict & event & exact))
  missing <- function(x) {
    keys <- sort(unique(x))
    dplyr::bind_rows(lapply(keys,function(k) {
      group <- x %in% k
      data.frame(Stratum=k,Enrolled=sum(group),UnknownCulture=sum(group & culture=="Unknown"),
        UnknownOutcome=sum(group & !known),BothKnown=sum(group & known & culture!="Unknown"))
    }))
  }
  bounds <- function(k) {
    cases <- sum(event & k)
    c(cases,cases+sum(!known & k))/sum(k)
  }
  lo <- bounds(pos)
  hi <- bounds(culture=="Negative")
  list(models=estimates,bridge=bridge,contrasts=contrasts,prescriptions=prescriptions,
    duration=data.frame(Measure=names(duration),Share=.bb_share(duration,sum(selected))),
    surveillance=data.frame(Measure=names(measures),Count=unname(measures)),
    culture_gaps=counts(field(scan,"reason")[culture=="Unknown"]),
    endpoint_gaps=counts(field(ep,"reason")[!known]),injury=missing(clinical$injury),sites=missing(clinical$site),
    bounds=round(100*c(lo[1]-hi[2],lo[2]-hi[1]),2),
    risks=rbind(tally("Growth",pos),tally("No growth",culture=="Negative"),tally("Unknown culture",culture=="Unknown")))
}

#' @title Expand BioBurden prescriptions for export
#' @param data An ADS export containing the four CRF07 segment columns.
#' @return One row per participant, copy and segment. Empty placeholders are omitted.
#' @export
bioburden_segments <- function(data) {
  batches <- grep("^dwc_abx_segments_",names(data),value=TRUE)
  if(length(batches)!=4L) stop("Expected all four segment batches")
  rows <- dplyr::bind_rows(lapply(data[batches],function(x) {
    dplyr::bind_rows(lapply(which(!is.na(x) & nzchar(x)),function(i) {
      v <- as.data.frame(jsonlite::fromJSON(x[i]),stringsAsFactors=FALSE)
      if(nrow(v)) data.frame(study_id=data$study_id[i],v)
    }))
  }))
  if(anyDuplicated(rows[c("study_id","copy","segment")])) stop("Duplicate medication segment")
  rows
}
