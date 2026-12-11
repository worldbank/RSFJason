db_add_update_data_system <- function(pool,
                                      for_import_id,
                                      for_formula_calculation_rank,
                                      system_upload_data)
{
  expected_cols <- c("current_data_id",
                     "rsf_pfcbl_id",
                     "indicator_id",
                     "reporting_asof_date",
                     "data_unit",
                     "data_value",
                     "flagged")

  if(!all(expected_cols %in% names(system_upload_data))) {
    stop(paste0("db_add_update_data_system expects system_upload_data to define: ",paste0(expected_cols,collapse=",")))
  }
  
  #One calculation_asof_date at a time to ensure timeseries pre-requisite effects
  
  redundants <- system_upload_data[,.(n=.N),by=.(rsf_pfcbl_id,indicator_id)][n>1]
  if (!empty(redundants) > 0) {
    print(redundants)
    stop("System Data upload has redundant data")
  }

  t1<-Sys.time()
  
  #system_upload_data <<- as.data.frame(system_upload_data)
  #setDT(system_upload_data)
  system_upload_data <- system_upload_data[,
                                           .(current_data_id,
                                             rsf_pfcbl_id,
                                             indicator_id,
                                             reporting_asof_date,
                                             data_unit,
                                             data_value,
                                             flagged)]
  
  #browser()
  #conn <- poolCheckout(pool)
  #dbBegin(conn)
  #dbRollback(conn)
  
  
  results_added <- poolWithTransaction(pool,function(conn) {
    
      
      #format(object.size(cohort_upload_data),units="KB")
      #format(object.size(cohort_upload_data[,..upload_cols]),units="KB") -- on testing cuts IO size nearly in half to filter uploaded
      #format(object.size(cohort_upload_data[,.(rsf_pfcbl_id,indicator_id,reporting_asof_date,reporting_rsf_pfcbl_id,data_flags,data_value,data_type,data_unit,data_submitted)]),units="KB")
      #format(object.size(cohort_upload_data[,.(rsf_pfcbl_id,indicator_id,reporting_asof_date,reporting_rsf_pfcbl_id,data_flags,data_value,data_type,data_unit,indicator_name,data_submitted)]),units="KB")
      t2 <- Sys.time()
      {
        
        #print(paste0("- - - - Uploading ",nrow(system_upload_data)," data points"))
        
        calculator_user_id <- unlist(dbGetQuery(conn,"
          select vai.account_id 
          from p_rsf.view_account_info vai
          where is_system_account is true 
            and login_name = 'rsfsyscalculator'"))
        
        if (!length(calculator_user_id) || nchar(calculator_user_id)==0) {
          stop("Failed to identify SYSTEM CALCULATOR ACCOCUNT user account ID under users.accounts for login_name=rsfsyscalculator")
        }
        
        dbExecute(conn,"create TEMP TABLE _temp_upload_system_data(current_data_id int,
                                                                   rsf_pfcbl_id int,
                                                                   indicator_id int,
                                                                   reporting_asof_date date,
                                                                   data_unit text,
                                                                   data_value text,
                                                                   flagged bool default false,
                                                                   reporting_rsf_pfcbl_id int,
                                                                   for_import_id int,
                                                                   calculated_cohort_id int)
                        ON COMMIT DROP;")
        
        
        dbAppendTable(conn=conn,
                      name="_temp_upload_system_data",
                      value=system_upload_data)
        
        # dbExecute(conn,"alter table _temp_upload_system_data add primary key(rsf_pfcbl_id,
        #                                                                        indicator_id,
        #                                                                        reporting_asof_date)")
        
        #Has meanwhile been overwritten since validation calculation or something else amiss.  So reset it to be revalidated.
        dbExecute(conn,"update _temp_upload_system_data usd
                        set current_data_id = NULL
                        where usd.current_data_id is not NULL
                          and not exists(select *
                                         from p_rsf.rsf_data_current rdc
                                         where rdc.data_id = usd.current_data_id)")
        
        
      
      }
      
      
      {
        #x <- as.data.table(dbGetQuery(conn,"select * from _temp_upload_system_data"))
        # x <- as.data.table(dbGetQuery(conn,"
        #                               select * from _temp_upload_system_data usd
        #                               where p_rsf.data_value_is_meaningfully_different(usd.rsf_pfcbl_id,
        #                                                                    usd.indicator_id,
        #                                                                    usd.reporting_asof_date,
        #                                                                    usd.data_value,
        #                                                                    usd.data_unit) = false"))
        #print(system_upload_data)
        
        
        #somehow non-changed data got into the upload... so don't upload it, but do update its validation, ie, report that it's been calculated (with the result equal to the current value)
        #possibly a re-calculation for a flow data type?
        nx <- dbExecute(conn,"
                        with redundancies as  (
                          delete from _temp_upload_system_data usd
                          where p_rsf.data_value_is_meaningfully_different(input_rsf_pfcbl_id => usd.rsf_pfcbl_id,
                                                      											input_indicator_id => usd.indicator_id,
                                                      											input_reporting_asof_date => usd.reporting_asof_date,
                                                      											input_data_value => usd.data_value,
                                                                            input_data_unit => usd.data_unit,
                                                                            is_user_reporting => false) = false
                          returning current_data_id,
                                    rsf_pfcbl_id,
                                    indicator_id,
                                    reporting_asof_date
                        )
                        delete from p_rsf.rsf_data_calculation_evaluations dce
                        where exists(select true from redundancies red
                                    where red.rsf_pfcbl_id = dce.rsf_pfcbl_id
                                      and red.indicator_id = dce.indicator_id
                                      and red.reporting_asof_date = dce.calculation_asof_date)")
        
        
        something <- unlist(dbGetQuery(conn,"select exists(select true from _temp_upload_system_data)::bool as something"))
        if (!something) {
          return (nx)
        }
        
        dbExecute(conn,"update _temp_upload_system_data usd
                        set reporting_rsf_pfcbl_id = coalesce(ids.rsf_facility_id,ids.rsf_program_id)
                        from p_rsf.rsf_pfcbl_ids ids
                        where ids.rsf_pfcbl_id = usd.rsf_pfcbl_id;")
        
        # if (is.na(for_import_id)==FALSE) {
        #   #The "and exists..." is primarily to ensure that the Global program maintains relationships to Global import IDs and do not become tied to program-level imports.
        #   #As the Global rsf_pfcbl_id=0 will only be equal to the import_rsf_pfcbl_id=0 (in other words, regular uploads won't assign global calculations here; those will
        #   #is the generic process below)
        #   #Update: we only want to assign the import_id to the date(s) where that import has created entries.  Else it's very confusing why a non-timeseries import could have
        #   #results over time (and the answer to that, most comonly, is that a "future" dataset has introduced a new indicator for whatever reason and that hits rsf_setup_indicators
        #   #that auto-subscribe to relevant calcualtions and parameters that then back-date the requisite calculations over time and assign it confusingly to the dataset that triggered it)
        #   dbExecute(conn,"
        #     update _temp_upload_system_data usd
        #     set for_import_id = ri.import_id
        #     from p_rsf.reporting_imports ri
        #     where ri.import_id = $1::int
        #       and (
        #         usd.reporting_asof_date = ri.reporting_asof_date 
        #         or exists(select * from p_rsf.reporting_cohorts rc
        #                   where rc.import_id = ri.import_id
        #                     and rc.reporting_asof_date = usd.reporting_asof_date)
        #       )
        #       and exists(select * from p_rsf.rsf_pfcbl_ids ids
        #                  where ids.rsf_pfcbl_id = usd.reporting_rsf_pfcbl_id
        #                    and ri.import_rsf_pfcbl_id in (ids.rsf_client_id,rsf_facility_id,rsf_program_id))",
        #     params=list(for_import_id))
        # }
        
        
        #x <- dbGetQuery(conn,"Select * from _temp_upload_system_data");x
        #Find the most recent reporting cohort's import_id that reported an entry for this rsf_pfcbl_id:
        #Either this entity reported directly something for this timeline OR 
        #it didn't report anything and it has an entry in rsf_pfcbl_reporting because a child entity reported something.
        #(And if it doesn't have an entry in rsf_pfcbl_reporting then it can't insert calculated results anyway.)
      
        #this replaces the above query to assign then for_import_id is not NA as a single approach that orders by the same import_id as priority.
        dbExecute(conn,"
            with cohort_imports as (
              select distinct
                calc.reporting_asof_date,
                calc.reporting_rsf_pfcbl_id,
                imp.import_id
              from (select distinct 
                    usd.reporting_asof_date,
                    usd.reporting_rsf_pfcbl_id 
                    from _temp_upload_system_data usd
                    where usd.for_import_id is NULL
              ) calc
              inner join p_rsf.rsf_pfcbl_ids ids on ids.rsf_pfcbl_id = calc.reporting_rsf_pfcbl_id
             inner join lateral (select ri.import_id
                                from p_rsf.reporting_imports ri
                                inner join p_rsf.reporting_templates rt on rt.template_id = ri.template_id
                                where ri.import_rsf_pfcbl_id in (ids.rsf_client_id,rsf_facility_id,rsf_program_id)
                                  and ri.reporting_asof_date <= calc.reporting_asof_date -- LESS THAN means that import its calculating its FUTURE
                                order by
                                  ri.import_id is not distinct from (NULLIF($1::text,'NA')::int) desc,  -- same date and same import first
                                  ri.import_rsf_pfcbl_id is not distinct from ids.rsf_facility_id desc, -- matches facility
                                  ri.import_rsf_pfcbl_id is not distinct from ids.rsf_program_id desc,  -- matches program
                                  rt.is_client_reporting_template desc, -- if multiple imports uploaded, assign to a reporting template
                                  ri.reporting_asof_date desc  -- same OR most recent date first

                                limit 1) as imp on true
            )
            update _temp_upload_system_data usd
            set for_import_id = ci.import_id
            from cohort_imports ci
            where usd.for_import_id is NULL
              and ci.reporting_rsf_pfcbl_id = usd.reporting_rsf_pfcbl_id
              and ci.reporting_asof_date = usd.reporting_asof_date",
            params=list(for_import_id))
        
          # dbExecute(conn,"
          #   with cohort_imports as (
          #     select distinct
          #       calc.reporting_asof_date,
          #       calc.reporting_rsf_pfcbl_id,
          #       cohort.import_id
          #     from (select distinct 
          #           usd.reporting_asof_date,
          #           usd.reporting_rsf_pfcbl_id 
          #           from _temp_upload_system_data usd
          #           where usd.for_import_id is NULL) calc
          #     inner join lateral (select rc.import_id
          #                         from p_rsf.reporting_cohorts rc
          #                         where rc.reporting_rsf_pfcbl_id = calc.reporting_rsf_pfcbl_id
          #                           and rc.reporting_asof_date <= calc.reporting_asof_date -- LESS THAN means that import its calculating its FUTURE
          #                         order by
          #                           rc.reporting_asof_date desc
          #                         limit 1) as cohort on true
          #   )
          #   update _temp_upload_system_data usd
          #   set for_import_id = ci.import_id
          #   from cohort_imports ci
          #   where usd.for_import_id is NULL
          #     and ci.reporting_rsf_pfcbl_id = usd.reporting_rsf_pfcbl_id
          #     and ci.reporting_asof_date = usd.reporting_asof_date")
            
          #This probably shouldn't happen?  Implies that a calculation was triggered by an entity that cannot itself house this result?
          x <- dbGetQuery(conn,"select exists(select * from _temp_upload_system_data where for_import_id is NULL)::bool as blank");
          if (any(unlist(x),na.rm=T)) {
            
            dbExecute(conn,"
                            with new_imports as (
                              insert into p_rsf.reporting_imports(import_rsf_pfcbl_id,
                                                                  import_pfcbl_category,
                                                                  import_user_id,
                                                                  import_time,
                                                                  import_completed,
                                                                  reporting_asof_date,
                                                                  template_id,
                                                                  file_name,
                                                                  file_data,
                                                                  is_finalized,
                                                                  import_comments,
                                                                  pfcbl_name)
                              select distinct
                              ids.rsf_program_id as import_rsf_pfcbl_id,
                              ids.pfcbl_category as import_pfcbl_category,
                              $1::text as import_user_id,
                              timeofday()::timestamptz as import_time,
                              true as import_completed,
                              calcs.reporting_asof_date,
                              (select rt.template_id from p_rsf.reporting_templates rt where template_name='PFCBL-EDITOR-TEMPLATE') as template_id,
                              'SYSTEM CALCULATOR' as file_name,
                              ''::bytea as file_data,
                              true as is_finalized,
                              'System auto-generated entry for calculator due to lack of import present on current calculation timeline' as import_comments,
                              sn.pfcbl_name as pfcbl_name
                              from (select distinct usd.rsf_pfcbl_id,usd.reporting_asof_date from _temp_upload_system_data usd where usd.for_import_id is NULL) as calcs
                              inner join p_rsf.rsf_pfcbl_ids ids on ids.rsf_pfcbl_id = calcs.rsf_pfcbl_id
                              inner join p_rsf.view_rsf_pfcbl_id_current_sys_names sn on sn.rsf_pfcbl_id = ids.rsf_program_id
                              returning import_id,reporting_asof_date,import_rsf_pfcbl_id
                            )
                            update _temp_upload_system_data usd
                            set for_import_id = ni.import_id
                            from new_imports ni
                            inner join p_rsf.rsf_pfcbl_ids ids on ids.rsf_program_id = ni.import_rsf_pfcbl_id
                            where usd.for_import_id IS NULL
                              and usd.rsf_pfcbl_id = ids.rsf_pfcbl_id
                              and usd.reporting_asof_date = ni.reporting_asof_date
                            ",params=list(calculator_user_id));
            
          }
          
          dbExecute(conn,"
            with cohorts as (
              insert into p_rsf.reporting_cohorts(import_id,
                                                  reporting_rsf_pfcbl_id,
                                                  reporting_asof_date,                                    
                                                  reporting_user_id,
                                                  reporting_time,
                                                  reporting_type,
                                                  is_reported_cohort,
                                                  is_calculated_cohort,
                                                  data_asof_date,
                                                  reporting_calculation_rank)
                select 
                ci.for_import_id,
                ci.reporting_rsf_pfcbl_id,
                ci.reporting_asof_date,
                $1::text as reporting_user_id,
                TIMEOFDAY()::timestamptz as reporting_time,
                2 as reporting_type, -- 2=Calculated data
                false as is_reported_cohort,
                true as is_calculated_cohort,
                NULL::date, --USE default, set by trigger ci.reporting_asof_date as data_asof_date,
                $2::int2 as reporting_calculation_rank
                from (select distinct
                      usd.for_import_id,
                      usd.reporting_rsf_pfcbl_id,
                      usd.reporting_asof_date
                      from _temp_upload_system_data usd) ci
                returning 
                  reporting_cohorts.reporting_cohort_id,
                  reporting_cohorts.import_id,
                  reporting_cohorts.reporting_rsf_pfcbl_id,
                  reporting_cohorts.reporting_asof_date
            )
            update _temp_upload_system_data usd
            set calculated_cohort_id = cohorts.reporting_cohort_id
            from cohorts
            where usd.for_import_id = cohorts.import_id
              and usd.reporting_rsf_pfcbl_id = cohorts.reporting_rsf_pfcbl_id
              and usd.reporting_asof_date = cohorts.reporting_asof_date
              and usd.calculated_cohort_id is null",
          params=list(calculator_user_id,
                      for_formula_calculation_rank))
      }
    
      {
        nx <- dbExecute(conn,"insert into p_rsf.rsf_data(rsf_pfcbl_id,
                                                         reporting_asof_date,
                                                         reporting_cohort_id,
                                                         indicator_id,
                                                         data_value,
                                                         data_unit)
                                select ud.rsf_pfcbl_id,
                                       ud.reporting_asof_date,
                                       ud.calculated_cohort_id,
                                       ud.indicator_id,
                                       ud.data_value,
                                       ud.data_unit
                                from _temp_upload_system_data ud")
      
                       
      }    
      
      t3 <- Sys.time()
      debugtime("db_add_update_data_system","poolWithTransaction",format(t3-t2))
      
      return (nx)
  })
  
  debugtime("db_add_update_data_system","Done!",format(Sys.time()-t1))
  #setDT(results_data)
  return (results_added)
}
