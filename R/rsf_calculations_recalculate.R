# for_indicator_ids <- 448
# for_rsf_program_ids <- c(56)
# recalculation_start_date <- NA_character_
# DBPOOL %>% rsf_calculations_recalculate(for_indicator_ids=for_indicator_ids,
#                                        for_rsf_program_id=for_rsf_program_ids,
#                                        recalculation_start_date=NA)

rsf_calculations_recalculate <- function(pool,
                                         for_rsf_program_ids=NA,
                                         for_indicator_ids=NA,
                                         recalculation_start_date=NA,
                                         CALCULATIONS_ENVIRONMENT)
{
  
  if (all(is.na(for_rsf_program_ids))) {
    rsf_program_ids <- dbGetQuery(pool,"select rsf_program_id from p_rsf.rsf_programs")
    rsf_program_ids <- unlist(rsf_program_ids)
  }
  
  facilities <- dbGetQuery(pool,"
                        select 
                        rf.rsf_program_id,
                        rf.rsf_facility_id as rsf_pfcbl_id,
                        rf.rsf_facility_id as rsf_pf_id,
                        nids.rsf_name as facility_name
                        
                        from p_rsf.rsf_facilities rf
                        inner join p_rsf.view_current_entity_names_and_ids nids on nids.rsf_pfcbl_id = rf.rsf_facility_id
                        where rf.rsf_program_id = any($1::int[])",
                        params=list(dbMakeIntArray(rsf_program_ids)))
  
  if (empty(facilities)) return (NULL)
  
  facilities <- facilities[,.(rsf_program_id,
                              rsf_pfcbl_id,
                              rsf_pf_id,
                              facility_name)]
  
  rsf_indicators <- db_indicators_get_labels(pool=pool)
  
  if (SELECTED_PROGRAM_ID() != 0) {
    facilities <- rbindlist(list(data.table(rsf_program_id=0,
                                         rsf_pfcbl_id=0,
                                         rsf_pf_id=0,
                                         client_name="GLOBAL"),
                                 facilities))
  }
  
  for (i in 1:nrow(facilities)) {
    fac <- facilities[i]
    withProgress(value=((i-1)/nrow(facilities)),
                 message=paste0("Recalculating ",fac$facility_name,": "), 
                 {
                   progress_status_message <- function(class,...) {
                     dots <- list(...)
                     dots <- paste0(unlist(dots),collapse=" ")
                     incProgress(amount=0,
                                 message=paste0("Recalculating ",fac$facility_name,": ",dots))
                   }
                   
                   DBPOOL %>% rsf_program_calculate(rsf_indicators=rsf_indicators,
                                                    rsf_pf_id=fac$rsf_pf_id,
                                                    for_import_id=NA,
                                                    maximum_computation_date=(ceiling_date(today(),"quarter")-1),
                                                    status_message=progress_status_message,
                                                    CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT)
                 })
  }
}