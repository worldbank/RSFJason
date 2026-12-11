rsf_program_calculate <- function(pool,
                                  rsf_indicators,
                                  rsf_pf_id,
                                  for_import_id=NA,
                                  maximum_computation_date=(ceiling_date(today(),"quarter")-1),
                                  status_message=function(...) {},
                                  CALCULATIONS_ENVIRONMENT) { 
  
  if (is.null(pool) || !pool::dbIsValid(pool)) {
    stop("Database connection is invalid")
  }
  
  if (is.null(CALCULATIONS_ENVIRONMENT) || !CALCULATIONS_ENVIRONMENT$validConnection()) {
    stop("Dremio connection is invalid")
  }
  
  #Setups
  {
    if (length(rsf_pf_id) != 1) stop(paste0("Invalid rsf_pf_id {",paste0(rsf_pf_id,collapse=","),"}"))
    if (is.na(suppressWarnings(as.numeric(rsf_pf_id)))) stop(paste0("Invalid rsf_pf_id ",rsf_pf_id))
    
    t1 <- Sys.time()
    #created_calculations_cohorts <- list()
    status_message(class="none",paste0("Performing calculations...\n"))
    #We need a new reporting_cohort_id because everything user uploads should be in its own separate cohort
    #where as calculations are system and user should be able to view these separately.
    #unique constraint on database will deny recycling cohort_ids and enforce new cohorts on upload
    


    processed_calculations <- data.table(calculate_rsf_pfcbl_id=numeric(0),
                                         calculate_indicator_id=numeric(0),
                                         calculate_asof_date=as.Date(numeric(0)),
                                         processed_iteration=as.numeric(0),
                                         processed_times=numeric(0))

    if (all(is.na(maximum_computation_date))) maximum_computation_date <- NULL
    
    if (!is.null(maximum_computation_date)) {
      
      maximum_computation_date <- pmin(as.Date(maximum_computation_date),
                                       (ceiling_date(today(),"quarter")-1))
      
    }

    rsf_calculator_checks <- dbGetQuery(pool,
                                        "select 
                                            ic.check_name,
                                            ic.indicator_check_id,
                                            ic.variance_tolerance_allowed
                                          from p_rsf.indicator_checks ic
                                          where ic.is_calculator_check = true
                                          or ic.check_name = 'sys_fx_conversion'")
    
    setDT(rsf_calculator_checks)
    #aggregate_calculation_flags <- NULL
  } 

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
      stop(paste0("Please try again later: Someone else is running uploads/calculations for this facility SYSID#",rsf_pf_id))
    }
  }
  
  #current_calculations <- NULL
  tryCatch({
    withCallingHandlers({
      repeat { 
        #Grouped by:
        #dce.rsf_pfcbl_id = 0 desc,
        #dce.calculation_asof_date asc,
        #ids.rsf_client_id,
        #indf.formula_calculation_rank asc
        #
          
        if (is.null(pool) || !pool::dbIsValid(pool)) {
          stop("Database connection is invalid")
        }
        
        if (is.null(CALCULATIONS_ENVIRONMENT) || !CALCULATIONS_ENVIRONMENT$validConnection()) {
          stop("Dremio connection is invalid")
        }
        
        required_calculations <- db_program_get_stale_calculations(pool=pool,
                                                                   rsf_pf_id = rsf_pf_id,
                                                                   maximum_computation_date=maximum_computation_date)
        
        {
          #current_calculations <<- required_calculations
          #db_program_get_stale_calculations will ALWAYS return global indicators as priority
          #so if we've requested to calculated a non-global entity and receive a global entity
          #it means these must be calculated a-priori before continuing.
          #even though continuing as normal will function as expected, generating a new call with an explicit
          #rsf_pf_id will ensure this completes cleanly.
          #and it will first generate a database lock on rsf_pf_id=0
          #and then once global completes, it will continue with the requested rsf_pf_Id
          #this will also avoid returning non-requested completed calculations to the calling function,
          #which may be confused by results it didn't ask for.
          if (rsf_pf_id != 0 &&
              any(required_calculations$calculate_rsf_pfcbl_id==0,na.rm=T)) {
            
            invisible(rsf_program_calculate(pool=pool, #new lockconn will be generated by this call
                                            rsf_pf_id = 0,
                                            for_import_id=NA, #let global set its own import_id
                                            rsf_indicators=rsf_indicators,
                                            maximum_computation_date=maximum_computation_date,
                                            status_message=status_message,
                                            CALCULATIONS_ENVIRONMENT = CALCULATIONS_ENVIRONMENT))
            
            #Now referesh required calculations (that should no longer contain any global formulas??)
            required_calculations <- db_program_get_stale_calculations(pool=pool,
                                                                       rsf_pf_id = rsf_pf_id,
                                                                       maximum_computation_date=maximum_computation_date)
          }
          
          if (length(fcr<-unique(required_calculations$formula_calculation_rank))>1) {
            status_message(class="error",
                           paste0("Multiple calculation ranks received: possibly due to formula definition changes. ",
                                  "If this message persists, report to sysadmin"))
            required_calculations <- required_calculations[formula_calculation_rank==min(fcr)]
          }
          #Global program does not define a global-local currency unit and therefore is excluded from this check.
          
          
          #using_calculations_cohort_id <- using_reporting_cohort_id
          #if (any(required_calculations$calculate_rsf_pfcbl_id  %in% c(163502))) { stop("found") }
          
          #if(any(required_calculations$calculate_indicator_id %in% c(6588))) { stop("Found!") }
          #if (any(required_calculations$calculate_asof_date > ymd('2025-06-30'))) { stop(">2025-06-30")}
          #required_calculations[rsf_indicators,on=.(calculate_indicator_id=indicator_id),nomatch=NULL][,.(indicator_name=sort(unique(indicator_name)))][indicator_name=="client_risk_sharing_fee_billing_period_DAYS"]
          current_calculate_asof_date <- unique(as.character(required_calculations$calculate_asof_date))
    
          #if (current_calculate_asof_date != ymd('2025-06-30')) stop("Future date")
          if (empty(required_calculations)) break;
         
          ##TESTING
          #if (any(required_calculations$calculate_indicator_id==43435)) { stop("Testing: IFC Risk Amount Calculation") }
            
          {
            debugtime("rsf_program_calculate","performing ",format(nrow(required_calculations),big.mark=",")," calculations") 
            
            if (!all(required_calculations[calculate_rsf_pfcbl_id != 0]$entity_local_currency_unit %in% CALCULATIONS_ENVIRONMENT$VALID_CURRENCIES)) {
              bad_currencies <- required_calculations[!entity_local_currency_unit %in% CALCULATIONS_ENVIRONMENT$VALID_CURRENCIES]
              print(head(bad_currencies))
              stop(paste0("System calculator asked to calculate for entities with invalid currency units: ",
                          paste0(unique(bad_currencies$entity_local_currency_unit)),collapse=" and "))
            }
            
            #This can occur if we've had to CREATE a NEW Global FX ratio indicator and are now being prompted to calculated it: it will not be in the
            #cashed rsf_indicators data table and therefore the various joins used for parameters, etc will yield NA and cause problems.
            #So if an indicator isn't there--refresh it.
            if (any(!required_calculations$calculate_indicator_id %in% rsf_indicators$indicator_id)) {
              rsf_indicators <- db_indicators_get_labels(pool=pool)
            }
          }    
          
          #Create processing entry to avoid any infinite loops or excessive calculations due to errors that could come up.
          {
            iteration <- suppressWarnings(max(processed_calculations$processed_iteration,na.rm = T))
            if (is.infinite(iteration)) iteration <- 0
            
            required_calculations[,processed_times:=1]
            required_calculations[,processed_iteration:=iteration+1]
            processed_calculations <- rbindlist(list(processed_calculations,
                                                     required_calculations[,.(calculate_rsf_pfcbl_id,
                                                                              calculate_indicator_id,
                                                                              calculate_asof_date,
                                                                              processed_iteration,
                                                                              processed_times)]))
            
            processed_calculations[,
                                   processed_times:=.N,
                                   by=.(calculate_rsf_pfcbl_id,
                                        calculate_indicator_id,
                                        calculate_asof_date)]
            
    
            #Having calculations calculate x2 is uncommon but valid when:
            # (1) Metrics are already pending calculation ex ante before the upload (ie, something else triggered them, such as a delete request) and
            #the delete left stale data to be recalculated into the "future" such as for fx rate flucations into known future timelines.
            # (2) Historic corrections that result in a recalculation, which can occur if a system flag is automatically "restored" by this upload
            #and then triggers an historic overwrite into the timeline and prompts re-calculating from that historic date into the current timeline of this upload.
            if (any(processed_calculations$processed_times > 1)) {
              
              #Testing
              #stop("stop")
              # repeat_calcs <- fsetdiff(required_calculations[,.(calculate_rsf_pfcbl_id,calculate_indicator_id,calculate_asof_date)],
              #                          processed_calculations[processed_times > 1,.(calculate_rsf_pfcbl_id,calculate_indicator_id,calculate_asof_date)])
              # 
              
              repeat_calcs <- processed_calculations[processed_times > 1,.(calculate_rsf_pfcbl_id,calculate_indicator_id,calculate_asof_date)
                                     ][required_calculations[,.(calculate_rsf_pfcbl_id,calculate_indicator_id,calculate_asof_date)],
                                       on=.(calculate_rsf_pfcbl_id,
                                            calculate_indicator_id,
                                            calculate_asof_date),
                                       nomatch=NULL]
              repeat_calcs[rsf_indicators,
                           `:=`(indicator_name=i.indicator_name),
                           on=.(calculate_indicator_id=indicator_id)]
              
              repeat_calcs[processed_calculations,
                           processed_times:=i.processed_times,
                           on=.(calculate_rsf_pfcbl_id,calculate_indicator_id,calculate_asof_date)]
              
    
              if (!empty(repeat_calcs[processed_times > 2])) {
                repeat_calcs <- unique(repeat_calcs[processed_times > 2,.(indicator_name,calculate_asof_date,processed_times)])
                for (rc in 1:nrow(repeat_calcs)) {
                  
                  status_message(class=ifelse(all(processed_calculations$processed_times <= 2),"warning","error"),
                                 paste0(repeat_calcs[rc,indicator_name],
                                        " has been re-calculated multiple times (x",repeat_calcs[rc,processed_times],")",
                                        " in ",
                                        as.character(repeat_calcs[rc,calculate_asof_date]),
                                        " rsf_pf_id=",rsf_pf_id,"\n"))              
                }
              }
              
              if (!empty(repeat_calcs[processed_times > 3])) {
                print(repeat_calcs)
                status_message(class="error",
                               "rsf_program_calculate appears to be in an infinite loop with re-calculations > 3.  Check if calculation verifications are occuring. ",
                               "Sometimes, this error may be temporarily result from some updates (such as changes to formula definitions). Re-try this upload one more time. ",
                               "If the error persits after re-try, contact your Jason system admin")
                status_message(class="warning","This erorr requires a system fix.  Try complete re-fresh for this client")
               
              }
              
              if (!empty(repeat_calcs[processed_times > 3])) {
                stop("Calculator is in infinite loop.  See logs")
              }
            }
          }
        }
        #perform calculations
        {
          #Note: if there's an indicator filter, then we might have more than the needed parmeters -- meaning more than necessary data may be pulled.
          #parameter_rsf_pfcbl_ids <- attr(required_calculations,"calculation_parameter_requirements")
          #flags <- 
          
          
          
          
            rsf_program_perform_calculations(pool=pool,
                                             current_data=required_calculations,
                                             rsf_indicators=rsf_indicators,
                                             rsf_calculator_checks=rsf_calculator_checks,
                                             for_import_id=for_import_id,
                                             perform.test = FALSE,
                                             status_message=status_message,
                                             CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT)
          
        }
        
      }
    },
    
    message=function(m) {
      cat(paste0("[MSG] rsf_program_calculate(rsf_pf_id:",rsf_pf_id,") >> ",conditionMessage(m),""));
      tryInvokeRestart("muffleMessage")
    },
    warning=function(w) {
      cat(paste0("[WARNING] rsf_program_calculate(rsf_pf_id:",rsf_pf_id,") >> ",conditionMessage(w),"\n"));
      tryInvokeRestart("muffleWarning")
    })
    
  },
  # warning=function(w) {
  #   current_calculations <- db_program_get_stale_calculations(pool=pool,
  #                                                             rsf_pf_id = rsf_pf_id,
  #                                                             maximum_computation_date=maximum_computation_date)
  #   
  #   warning(paste0("Calculations encountered warnings processing rsf_pf_id=",
  #               rsf_pf_id,
  #               " asof: ",current_calculations$calculate_asof_date[1],
  #               " indicator IDs: ",paste0(sort(unique(current_calculations$calculate_indicator_id)),collapse=", "),
  #               ": ",conditionMessage(w)))
  # },
  error=function(e) {
    
    current_calculations <- db_program_get_stale_calculations(pool=pool,
                                                              rsf_pf_id = rsf_pf_id,
                                                              maximum_computation_date=maximum_computation_date)
    
    stop(paste0("Calculations encountered errors processing rsf_pf_id=",
                rsf_pf_id,
                " asof: ",current_calculations$calculate_asof_date[1],
                " indicator IDs: ",paste0(sort(unique(current_calculations$calculate_indicator_id)),collapse=", "),
                ": ",conditionMessage(e)))
  },
  finally = {
    rsf_pf_id_unlock <- unlist(dbGetQuery(lockconn,
                                          "select pg_advisory_unlock($1::int)::bool as lock",
                                          params=list(rsf_pf_id)))
    poolReturn(lockconn)
    lockconn <- NULL
  })
  
  #current_calculations <- NULL

  debugtime("rsf_program_calculate","Done!",format(Sys.time()-t1))
  return (processed_calculations)
}
