db_program_get_stale_checks <- function(pool,
                                        rsf_pf_id,
                                        maximum_computation_date=(ceiling_date(today(),"quarter")-1)) {
  
  if (length(rsf_pf_id)==0) stop("Invalid request")
  if (length(maximum_computation_date)==0) maximum_computation_date <- NA
  t1 <- Sys.time()
  
  #For OBA the stale checks being grouped here reduced download size from 1.5BG to 5.6Mb!!!  And massively reduced download time
  #at the modest expense of increasing the query time 
  #Disassociating the evaluation IDs from the entity they're evaluating is a big efficiency loss.
  #But also assumes that re-evaluating a check is not common and most entities are NOT flagged even when they're triggered to be evaluated
  #So the IO to re-query is low (to be tested?)
  
  #Update: 2025-08-06
  #As multi-currency RSFs are increasing, there was an inherent bug that the check LCU must be at the parent grouping level as well,
  #else the portfolio is segmented by currency and may not compute the check appropriately.  Eg, when client-grouped checks
  #the entire portfolio, it was missing duplicated loan ranks because those loans were reported in different currencies.
  
  checks <- dbGetQuery(pool,"
                         
    select 
      array_to_string(array_agg(distinct dce.rsf_pfcbl_id),',')::text as check_rsf_pfcbl_ids,
      array_to_string(array_agg(rdc.evaluation_id) filter(where rdc.evaluation_id is not NULL),',')::text as current_evaluation_ids,

      --rdc.check_status as current_check_status,
      req.to_rsf_pf_id as rsf_pf_id,
      dce.check_asof_date,
      req.check_formula_id,
      req.computation_group,
      lcu.data_unit_value as entity_local_currency_unit
    from p_rsf.view_rsf_pf_check_requirements req
    
    inner join p_rsf.rsf_data_check_evaluations dce on dce.rsf_pf_id = req.to_rsf_pf_id
                                                   and dce.check_formula_id = req.check_formula_id
    inner join p_rsf.rsf_pfcbl_ids cids on cids.rsf_pfcbl_id = dce.rsf_pfcbl_id
    -- if the check is grouped at a parent-level, then calculate at that group's LCU value.
    -- otherwise, downstream, the formulas will be segmented based on currency of calculation and input data will be partitioned 
    -- and aggregates will be wrong (based on LCU partitions instead of the full group unified by that group's LCU)
    cross join lateral (values (cids.rsf_gpfcbl_family[1+req.formula_calculate_from_pfcbl_rank])) as baselcu(rsf_pfcbl_id) 
    left join lateral (select lcu.data_unit_value
                       from p_rsf.rsf_data_current_lcu lcu
                       where lcu.for_rsf_pfcbl_id = baselcu.rsf_pfcbl_id
                         and lcu.reporting_asof_date <= dce.check_asof_date
                        order by lcu.reporting_asof_date desc
                        limit 1) lcu on true
    left join p_rsf.rsf_data_checks rdc on rdc.rsf_pfcbl_id = dce.rsf_pfcbl_id
                                       and rdc.check_asof_date = dce.check_asof_date
                                       and rdc.check_formula_id = dce.check_formula_id
                                       and rdc.check_data_id_is_current	= true   
                                       and rdc.check_status = 'active' -- this is only to auto-resovle active checks that, being re-checked, are false.
    where true
    and req.from_rsf_pf_id = $1::int
    and coalesce(dce.check_asof_date <= NULLIF($2::text,'NA')::date,true)
    group by 
      req.to_rsf_pf_id,
      dce.check_asof_date,
      req.check_formula_id,
      req.computation_group,
      lcu.data_unit_value",
     params=list(rsf_pf_id,
                 as.character(maximum_computation_date)))
  
  
  
  
#   #For OBA the stale checks being grouped here reduced download size from 1.5BG to 5.6Mb!!!  And massively reduced download time
#   #at the modest expense of increasing the query time 
#   #Disassociating the evaluation IDs from the entity they're evaluating is a big efficiency loss.
#   #But also assumes that re-evaluating a check is not common and most entities are NOT flagged even when they're triggered to be evaluated
#   #So the IO to re-query is low (to be tested?)
# 
#   #Update: 2025-08-06
#   #As multi-currency RSFs are increasing, there was an inherent bug that the check LCU must be at the parent grouping level as well,
#   #else the portfolio is segmented by currency and may not compute the check appropriately.  Eg, when client-grouped checks
#   #the entire portfolio, it was missing duplicated loan ranks because those loans were reported in different currencies.
#   checks <- dbGetQuery(pool,"
#                        select
#                       	array_to_string(array_agg(distinct dce.rsf_pfcbl_id),',')::text as check_rsf_pfcbl_ids,
#                       	array_to_string(array_agg(rdc.evaluation_id) filter(where rdc.evaluation_id is not NULL),',')::text as current_evaluation_ids,
#                       	dce.check_asof_date,
#                       	dce.check_formula_id,
#                         icf.computation_group,
#                       	coalesce(pglcu.data_unit_value,lcu.data_unit_value) as entity_local_currency_unit
#                       	from p_rsf.view_rsf_pfcbl_id_family_tree ft
#                       	inner join p_rsf.rsf_data_check_evaluations dce on dce.rsf_pfcbl_id = ft.to_family_rsf_pfcbl_id
#                       	inner join p_rsf.indicator_check_formulas icf on icf.check_formula_id = dce.check_formula_id
#                         left join lateral (select lcu.data_unit_value
#                       	                   from p_rsf.rsf_data_current_lcu lcu
#                       										 where lcu.for_rsf_pfcbl_id = dce.rsf_pfcbl_id
#                       										   and lcu.reporting_asof_date <= dce.check_asof_date
#                       											order by lcu.reporting_asof_date desc
#                       											limit 1) lcu on true
#                       											
#     left join p_rsf.view_rsf_pfcbl_id_family_tree pgft on icf.parent_grouping_pfcbl_category is not null
#                                                     and pgft.from_rsf_pfcbl_id = dce.rsf_pfcbl_id
#                                                     and pgft.to_pfcbl_category = icf.parent_grouping_pfcbl_category
#                                                     and pgft.pfcbl_hierarchy = 'parent'
#     left join lateral (select * from p_rsf.rsf_data_current_lcu pglcu
#                        where pglcu.for_rsf_pfcbl_id = pgft.to_family_rsf_pfcbl_id
#                          and pglcu.reporting_asof_date <= dce.check_asof_date
#                        order by pglcu.reporting_asof_date desc
#                        limit 1) as pglcu on true       
#                        
#                         left join p_rsf.rsf_data_checks rdc on rdc.rsf_pfcbl_id = dce.rsf_pfcbl_id
# 																													 and rdc.check_asof_date = dce.check_asof_date
# 																													 and rdc.check_formula_id = dce.check_formula_id
# 																													 and rdc.check_data_id_is_current	= true
# 
#                       	where ft.from_rsf_pfcbl_id = $1::int
#                       	  and coalesce(dce.check_asof_date <= $2::date,true)
#                       group by
#                       	dce.check_formula_id,
#                       	dce.check_asof_date,
#                         icf.computation_group,
#                         icf.check_formula_id,
#                       	coalesce(pglcu.data_unit_value,lcu.data_unit_value)",
#                        params=list(rsf_pf_id,
#                                    maximum_computation_date))
  
  checks[["check_rsf_pfcbl_ids"]] <- lapply(checks[["check_rsf_pfcbl_ids"]],function(x) as.numeric(strsplit(x,split=',',fixed=T)[[1]]))
  checks[["current_evaluation_ids"]] <- lapply(checks[["current_evaluation_ids"]],function(x) as.numeric(strsplit(x,split=',',fixed=T)[[1]]))
  
  setDT(checks)
  
  setorder(checks,
           check_asof_date,
           computation_group)
  checks[,
         check_group:=.GRP,
         by=.(check_asof_date,
              computation_group)]
  
  
  debugtime("db_program_get_stale_checks","Done! Downloaded:",nrow(checks),format(Sys.time()-t1))
  
  return(checks)
}