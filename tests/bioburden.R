share <- getFromNamespace(".bb_share","VisualizationLibrary")
stopifnot(identical(share(c(655,580,573,557,652,614,61),655),
  c("655/655 (100.0%)","580/655 (88.5%)","573/655 (87.5%)","557/655 (85.0%)",
    "652/655 (99.5%)","614/655 (93.7%)","61/655 (9.3%)")),
  identical(share(c(63,72),655),c("63/655 (9.6%)","72/655 (11.0%)")),
  identical(share(c(1,0,NA),c(0,NA,2)),c("No denominator","No denominator","Unknown")),
  inherits(try(share(1:3,1:2),silent=TRUE),"try-error"))
df <- data.frame(study_id=c("one","two"),
  dwc_abx_segments_01_20=c('{"copy":["01","01"],"segment":[0,1]}',NA_character_),
  dwc_abx_segments_21_40=NA_character_,dwc_abx_segments_41_60=NA_character_,dwc_abx_segments_61_80=NA_character_)
stopifnot(nrow(VisualizationLibrary::bioburden_segments(df))==2L)
