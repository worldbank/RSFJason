rsf_program_check <- function(pool,
                              rsf_pf_id,
                              rsf_indicators,
                              for_import_id,
                              check_consolidation_threshold=NA,
                              maximum_computation_date=(ceiling_date(today(),"quarter")-1),
                              CALCULATIONS_ENVIRONMENT,
                              status_message) {
  
  t1 <- Sys.time()
  

  if (all(is.na(maximum_computation_date))) maximum_computation_date <- NULL
  
  if (!is.null(maximum_computation_date)) {
    
    maximum_computation_date <- pmin(ymd(maximum_computation_date),
                                     (ceiling_date(today(),"quarter")-1))
  }

  if (any(is.na(check_consolidation_threshold)) || 
      is.null(check_consolidation_threshold)    ||
      length(check_consolidation_threshold) > 1 ||
      any(check_consolidation_threshold <= 1)) check_consolidation_threshold <- NA
  
  stale_checks <- db_program_get_stale_checks(pool=pool,
                                              rsf_pf_id=rsf_pf_id,
                                              maximum_computation_date=maximum_computation_date)
  
  
  if (empty(stale_checks)) return (NULL) #nothing to check!
  
  #Locks 
  {
    lockconn <- poolCheckout(pool)
    on.exit({
      if (!is.null(lockconn))
        poolReturn(lockconn)
    },add = TRUE)
    
    rsf_pf_id_lock <- unlist(dbGetQuery(lockconn,
                                        "select pg_try_advisory_lock($1::int)::bool as lock",
                                        params=list(rsf_pf_id)))
    
    if (!isTRUE(rsf_pf_id_lock)) {
      stop(paste0("Please try again later: Someone else is running uploads/checks for this facility SYSID#",rsf_pf_id))
    }
  }
  
  tryCatch({
    
    withCallingHandlers({
      #In case it was NULL and defaulted to program-level
      
      check_groups <- sort(unique(stale_checks$check_group))
      
      
      
      
      #Errors generally result from changes in the check formula and residual calculations
      
      #group <- 1
      #group <- 2
      #group <- group+1
      check_results <- NULL
      computed_count <- 0
      for (group in check_groups) {
        
        perform_checks <- stale_checks[check_group==group,
                                       .(check_rsf_pfcbl_ids,
                                         check_asof_date,
                                         entity_local_currency_unit,
                                         current_evaluation_ids,
                                         check_formula_id)]
        
        #using_check_cohort_id <- using_reporting_cohort_id
        current_check_asof_date <- unique(as.character(perform_checks$check_asof_date))
        
        status_message(class="none",
                       paste0(group,"/",max(check_groups),
                              " Performing: ",format(length(unlist(perform_checks$check_rsf_pfcbl_ids,recursive = F)),big.mark = ","),
                              " checks for ",perform_checks$check_asof_date[[1]]," ...\n"))
        
        computed_checks <- rsf_program_perform_checks(pool=pool,
                                                      rsf_pf_id=rsf_pf_id,
                                                      rsf_indicators=rsf_indicators,
                                                      perform_checks=perform_checks,
                                                      perform.test = FALSE,
                                                      CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT,
                                                      status_message=status_message)
       
        #perform checks will return NULL if no valid checks are passed to it
        #eg, perform check for these IDs but none of those IDs exist (yet) in the current timeline.  This can happen if system is prompted to recheck historic data, for example
        #where initially those IDs didn't exit yet and therefore didn't prompt the check.  But retrospectively they do exist and prompt the check, but don't exist in the timeline
        #and are filtered out here and result in a NULL result.
        if (empty(computed_checks)) next;
        
        computed_count <- computed_count + nrow(computed_checks)
        
        {
          obsolete_evaluations <- computed_checks[flag_status==FALSE]  
          
          eids <- na.omit(as.numeric(unique(unlist(perform_checks$current_evaluation_ids))))
          if (length(eids) && !empty(obsolete_evaluations)) {
            
            existing_checks <- dbGetQuery(pool,
                                          "select 
                                          rdc.rsf_pfcbl_id,
                                          rdc.check_asof_date,
                                          rdc.check_formula_id,
                                          rdc.evaluation_id
                                        from p_rsf.rsf_data_checks rdc
                                        where rdc.evaluation_id = any($1::int[])
                                          and rdc.check_status = 'active'
                                       ",params=list(dbMakeIntArray(eids)))
            setDT(existing_checks)
            obsolete_evaluations <- obsolete_evaluations[existing_checks,
                                                         on=.(rsf_pfcbl_id,
                                                              check_asof_date,
                                                              check_formula_id),
                                                         nomatch=NULL]
            if (!empty(obsolete_evaluations)) {
              dbExecute(pool,"
                     update p_rsf.rsf_data_checks rdc
                     set check_status = 'resolved',
                         check_status_comment = concat('Resolved by System: flag no longer exists following data correction'),
                         check_status_user_id = (select account_id from p_rsf.view_account_info where is_system_account = true and users_name = 'RSF SYS Calculator'),
                         status_time = TIMEOFDAY()::timestamptz
                     where rdc.check_status = 'active'
                       and rdc.evaluation_id = any($1::int[])",
                        params=list(dbMakeIntArray(obsolete_evaluations$evaluation_id)))
            }
          }
        }
        
        #This was previously done as an efficiency gain -- basically to avoid uploading rsf_pfcbl_id,check_asof_date,formula_id ... does save some IO but
        #more so increases loops on the DB.  Not sure it's really a gain?  Maybe for mega clients with mega flags?
        # for (chk in 1:nrow(perform_checks)) {
        #   check <- perform_checks[chk,
        #                           .(current_evaluation_ids,
        #                             check_formula_id,
        #                             check_asof_date)]
        #   
        #   eids <- na.omit(unlist(check$current_evaluation_ids,recursive = F))
        #   
        #   if (length(eids)==0) next;
        #   
        #   existing_checks <- dbGetQuery(pool,
        #                                "select 
        #                                   rdc.rsf_pfcbl_id,
        #                                   rdc.evaluation_id
        #                                 from p_rsf.rsf_data_checks rdc
        #                                 where rdc.evaluation_id = any($1::int[])
        #                                   and rdc.check_status = 'active'
        #                                ",params=list(dbMakeIntArray(eids)))
        #   setDT(existing_checks)
        #   obsolete_evaluations <- computed_checks[check_asof_date == check$check_asof_date &
        #                                           check_formula_id == check$check_formula_id &
        #                                           flag_status == FALSE, #Computed to be FALSE but existing check exists
        #                                           .(rsf_pfcbl_id)
        #                                           ][existing_checks,
        #                                             on=.(rsf_pfcbl_id),
        #                                             evaluation_id,
        #                                             nomatch=NULL]
        #   if (length(obsolete_evaluations) > 0) {
        #     dbExecute(pool,"
        #              update p_rsf.rsf_data_checks rdc
        #              set check_status = 'resolved',
        #                  check_status_comment = concat('Resolved by System: flag no longer exists following data correction'),
        #                  check_status_user_id = (select account_id from p_rsf.view_account_info where is_system_account = true and users_name = 'RSF SYS Calculator'),
        #                  status_time = TIMEOFDAY()::timestamptz
        #              where rdc.check_status = 'active'
        #                and rdc.evaluation_id = any($1::int[])",
        #               params=list(dbMakeIntArray(obsolete_evaluations)))
        #   }
        #   
        #   existing_checks <- NULL
        #   check <- NULL
        # 
        # }
    
        #Keep everything that was done    
        # computed_checks <- computed_checks[is.na(flag_status) | #so it can be flagged later
        #                                    flag_status == TRUE]
        perform_checks <- NULL
        
        check_results <- rbindlist(list(check_results,
                                        computed_checks))
        computed_checks <- NULL
      }
      
      debugtime("rsf_program_check","Check Groups performed in ",format(Sys.time()-t1))
      
      #check_results[flag_status==TRUE]
      #lobstr::obj_size(stale_checks);lobstr::obj_size(check_results)
      #saveRDS(check_results,file="check_results.RDS")
      #saveRDS(stale_checks,file="stale_checks.RDS")
      #check_results <- readRDS("check_results.RDS")
      #stale_checks <- readRDS("stale_checks.RDS")
      
      errors <- fsetdiff(stale_checks[,
                                      .(rsf_pfcbl_id=unlist(check_rsf_pfcbl_ids,recursive=F)),
                                      by=.(check_asof_date,check_formula_id)],
                         check_results[,.(check_asof_date,check_formula_id,rsf_pfcbl_id)])
      
      #pulled-in later
      check_results[,
                    indicator_check_id:=as.numeric(NA)]
      
      completed_check_formula_ids <- unique(check_results$check_formula_id)
      
      if (anyNA(check_results$flag_status)) {
        #print(checks[is.na(flag_status)])
    
        failed_check_id <- dbGetQuery(pool,
                                      "select indicator_check_id
                                        from p_rsf.indicator_checks
                                        where check_name = 'sys_checker_failed'")
        
        failed_check_id <- as.numeric(unlist(failed_check_id))
        if (length(failed_check_id)==0) stop("Failed to lookup indicator_check_id named 'sys_checker_failed' -- verify name exists in database")
        
        
        failed_checks <- check_results[is.na(flag_status)==TRUE]
        
        #consolidate all failed checks to the calling entity, otherwise it's just very spammy and really not meaningful to assign at the entity level
        failed_checks[,rsf_pfcbl_id:=NULL]
        failed_checks[,rsf_pfcbl_id:=as.numeric(rsf_pf_id)]
        failed_checks <- unique(failed_checks)
        
        failed_checks[,
                      `:=`(flag_status=TRUE,
                           check_formula_id=as.numeric(NA), #turning into a sys flag
                           indicator_check_id=failed_check_id)]
    
        setcolorder(failed_checks,
                    neworder = names(check_results))
        
        check_results <- rbindlist(list(check_results,
                                 failed_checks))
          
      }
      
      check_results <- check_results[is.na(flag_status)==FALSE]
      
      #If there are any TRUE checks that have flagged a data point... Upload it!
      #And condolidate at the consolidation threshold.
      t2 <- Sys.time()
      if (any(check_results$flag_status==TRUE,na.rm=T)) {
    
        db_add_update_checks(pool=pool,
                                 data_checks=check_results[flag_status==TRUE,
                                                           .(rsf_pfcbl_id,
                                                             for_indicator_id=as.numeric(NA),
                                                             indicator_check_id,
                                                             check_formula_id,
                                                             check_asof_date,
                                                             check_message,
                                                             variance=check_variance)],
                                 for_import_id=for_import_id, #AUG2026: modified to always include and now db_add_update_checks will decide to include or not
                                 #for_import_id=NA, #this is for sys checks related to the specific reporting template; 
                                                   #not to the checks triggered by the data itself (which are being computed here) 
                                                   #ie, data checks vs reporting checks, like data formatting errors or indicator not found, computed elsewhere.
                                 consolidation_threshold=check_consolidation_threshold)
        
      }
      
      debugtime("rsf_program_check","Verified done!",nrow(stale_checks)," in ",format(Sys.time()-t2))
      
      if (!empty(check_results)) {
        
    
        #There's a small chance some other process has inserted new flags in-between the time of getting stale checks (using these parameters)
        #and now the request to delete/validate them. But it seems very, very low that multiple people are uploading client data at the same time 
        #and generating new checks.  And this is the most efficient way to clear out pending evaluations.
        
  
        dbExecute(pool,"
          delete from p_rsf.rsf_data_check_evaluations dce
          where dce.rsf_pf_id = $1::int
            and dce.check_formula_id = any($2::int[])
            and dce.check_asof_date = any($3::date[])",
                  params=list(rsf_pf_id,
                              dbMakeIntArray(check_results$check_formula_id),
                              dbMakeDateArray(check_results$check_asof_date)))
      }
    },
    
    message=function(m) {
      cat(paste0("[MSG] rsf_program_check(rsf_pf_id:",rsf_pf_id,") >> ",conditionMessage(m),"\n"));
      tryInvokeRestart("muffleMessage")
    },
    warning=function(w) {
      cat(paste0("[WARNING] rsf_program_check(rsf_pf_id:",rsf_pf_id,") >> ",conditionMessage(w),"\n"));
      tryInvokeRestart("muffleWarning")
    })
  },
  finally = {
    rsf_pf_id_unlock <- unlist(dbGetQuery(lockconn,
                                          "select pg_advisory_unlock($1::int)::bool as lock",
                                          params=list(rsf_pf_id)))
    poolReturn(lockconn)
    lockconn <- NULL
  })
  
  if (!is.null(lockconn)) {
    poolReturn(lockconn)
    lockconn <- NULL
  }
  
  debugtime("rsf_program_check","Done!",format(Sys.time()-t1))
}
