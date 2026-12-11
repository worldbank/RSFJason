rsf_program_ensure_reporting_calculations <- function(pool,
                                                      rsf_pf_ids, 
                                                      indicator_ids,
                                                      reporting_current_date,
                                                      auto_subscribe=TRUE,
                                                      status_message=function(...) {}) {
  pf_family <- dbGetQuery(pool,"
    select 
      pf.rsf_pfcbl_id,
      pf.rsf_pf_id,
      pf.is_collection,
      pf.pfcbl_rank
    from (
      select distinct gpf.rsf_pf_id,gpf.is_collection,gpf.pfcbl_rank,ids.rsf_pfcbl_id
      from p_rsf.rsf_pfcbl_ids ids 
      cross join lateral (values (ids.rsf_gpfcbl_family[1],false,0),
                                 (ids.rsf_gpfcbl_family[2],false,1),
                                 (ids.rsf_gpfcbl_family[3],false,2)
                                 
                          union all
                          
                          select rf.rsf_program_id,true,1
                          from p_rsf.rsf_facilities rf
                          where rf.rsf_facility_id = ids.rsf_facility_id
                            and rf.rsf_program_id <> ids.rsf_program_id
                          
                          union all 
                          
                          select rf.rsf_facility_id,false,2
                          from p_rsf.rsf_facilities rf
                          where rf.rsf_program_id = ids.rsf_pfcbl_id
                          
                         ) gpf(rsf_pf_id,is_collection,pfcbl_rank)
      where ids.rsf_pfcbl_id = any($1::int[])
        and ids.pfcbl_category_rank <= 2
        and gpf.rsf_pf_id is not null
    ) as pf
    order by pf.pfcbl_rank,is_collection desc",
                          params=list(dbMakeIntArray(rsf_pf_ids)))
  
  setDT(pf_family)
  
  if (isTRUE(auto_subscribe)) {
    
    dbExecute(pool,"
      with metrics as (
        select 
          ids.rsf_pfcbl_id,
          ids.rsf_program_id,
          ids.rsf_facility_id,
          ind.indicator_id,
          indf.formula_id
        from p_rsf.rsf_pfcbl_ids ids
        inner join p_rsf.indicators ind on least(ind.pfcbl_rank,2) = ids.pfcbl_category_rank
        left join p_rsf.indicator_formulas indf on indf.indicator_id = ind.indicator_id
                                               and indf.is_primary_default is true
        where ids.rsf_pfcbl_id = any($1::int[]) 
          and ind.indicator_id = any($2::int[])
          and not exists(select true
                         from p_rsf.rsf_setup_indicators rsi
                         where rsi.indicator_id = ind.indicator_id
                           and rsi.rsf_pfcbl_id = ids.rsf_pfcbl_id)
      )
      insert into p_rsf.rsf_setup_indicators(rsf_pfcbl_id,
                                             indicator_id,
                                             formula_id,
                                             rsf_program_id,
                                             rsf_facility_id,
                                             is_subscribed,
                                             is_auto_subscribed,
                                             subscription_comments)
                                             
      select
        met.rsf_pfcbl_id,
        met.indicator_id,
        met.formula_id,
        met.rsf_program_id,
        met.rsf_facility_id,
        true as is_subscribed,
        true as is_auto_subscribed,
        'SYSTEM: Auto-subscribed in response to a reporting request for data as-of ' || $3::text || ' on ' || now()::date
      from metrics met
      on conflict do nothing;",
              params=list(dbMakeIntArray(pf_family$rsf_pf_id),
                          dbMakeIntArray(indicator_ids),
                          reporting_current_date))
    
  }
  
  
  stale_calcs <- dbGetQuery(pool,"
    select 
      dce.rsf_pf_id,
      min(dce.calculation_asof_date) as calculation_asof_date,
      count(*) as calculations
    from p_rsf.rsf_data_calculation_evaluations dce 
    where dce.rsf_pf_id = any($1::int[])
      and dce.calculation_asof_date <= $2::date
    group by 
    dce.rsf_pf_id",
    params=list(dbMakeIntArray(pf_family$rsf_pf_id),
                reporting_current_date))
  
  if (!empty(stale_calcs)) {
    
    status_message(type="warning","Data extract encountered pending calculations.  Calculating...")
    
    rsf_indicators <- db_indicators_get_labels(pool=pool)
    #setDT(stale)
    #stale <- data.table()
    for (sid in stale_calcs$rsf_pf_id) {
      
        rsf_program_calculate(pool=pool,
                              rsf_indicators=rsf_indicators,
                              rsf_pf_id=sid,
                              for_import_id=NA,
                              maximum_computation_date=reporting_current_date,
                              CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT,
                              status_message=status_message)
        
        #rsf program calculation should clean-up after itself quite nicely.
        #this is here because sometimes, rarely, a calculation can "get stuck" for evaluation such as if a user changes an indicator from a previously
        #defined calculation formula to decide it should be manually reported data with no calculation -- and then the calculator will pick-up the evaluation
        #and find there's no formula and not be able to compute it and leave it hanging.  This too should clean up after itself; but just in case as there's 
        #little overhead.
        dbExecute(pool,"
          delete from p_rsf.rsf_data_calculation_evaluations dce
          where dce.rsf_pf_id = $1
            and dce.calculation_asof_date <= $2::date",
        params=list(sid,
                    reporting_current_date))
    }
  }  
  
}