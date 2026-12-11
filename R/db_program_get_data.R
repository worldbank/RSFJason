db_program_get_data  <- function(pool,
                                 reporting_current_date,  #When - current asof date
                                 indicator_variables,     #What - a named vector of indicator_id values; names, a csv concatenated string of variable attribute requirements
                                 for_rsf_pfcbl_ids,       #Who  - who do we want the data for?
                                 for_pfcbl_categories=NULL,    #query rsf_x_id when NULL will query only what is reqeusted from indicator_variables' data_category.  This is needed for grouping formulas
                                 rsf_indicators,
                                 CALCULATIONS_ENVIRONMENT)
{

  #checks
  {
    # if (length(rsf_program_id) != 1) {
    #   stop("rsf_program_id must be a single value")
    #   return (NULL)
    # }
  
    if (is.null(CALCULATIONS_ENVIRONMENT)) {
      stop("CALCULATIONS_ENVIRONMENT is NULL: check your calling environment")
    }
    if (length(reporting_current_date) != 1 || is.Date(as.Date(reporting_current_date))==FALSE) {
      stop("reporting_current_date must be a single date value")
      return (NULL)
    }
    
    if (length(for_rsf_pfcbl_ids)==0) {
      warning("No rsf_pfcbl_ids requested. Returning NULL")
      return (NULL)
    }
    
    #length(0) or NULL is useful because indicator formulas might extract non-existent indicators from poorly defined formulas and then filter those out
    #when feeding the request. So the intention is to request indicators (but they don't exist).  Let the data return basic system indicators instead
    #and let the system calculator discover that expected columns don't exist.
    if (length(indicator_variables)==0 || is.null(indicator_variables)) {
      indicator_variables <- NULL
    } else {
      if (anyNA(indicator_variables)) stop(paste0("Argument indicator_variables cannot be or include NA Request=",paste0(indicator_variables,collapse=",")," Attributes=",unique(names(indicator_variables),collapse=",")))
      if (is.null(names(indicator_variables)) || all(names(indicator_variables)=="")) stop("Argument indicator_variables expects a named vector, whose names request data attributes for respected indicator.  Valid names are: ",paste0(CALCULATIONS_ENVIRONMENT$indicator_ATTRIBUTES,collapse=","))
    }
    
    duplicated_indicators <- which(duplicated(indicator_variables) & duplicated(names(indicator_variables)))
    if (length(duplicated_indicators) > 0) indicator_variables <- indicator_variables[-duplicated_indicators]
    
    for_rsf_pfcbl_ids <- unique(for_rsf_pfcbl_ids)
    if (anyNA(for_rsf_pfcbl_ids)) for_rsf_pfcbl_ids <- for_rsf_pfcbl_ids[-which(is.na(for_rsf_pfcbl_ids))]
    reporting_current_date <- as.Date(reporting_current_date)
  }  
  
  t1<-Sys.time()
  
  #MAIN GET INDICATORS, FAMILY, DATA
  {
    
    #Valid input parameters, ensure unique, etc
    {
      # valid_date <- dbGetQuery(pool,
      #                          "select exists(select *
      #                                                  from p_rsf.rsf_program_reporting_dates prd
      #                                                  where prd.rsf_program_id = $1::int
      #                                                    and prd.valid_reporting_date = $2::date)::bool as valid_date;",
      #                          params=list(rsf_program_id,
      #                                      reporting_current_date))
      # 
      # valid_date <- valid_date$valid_date
      # if (valid_date==FALSE) stop(paste0("Program ID",rsf_program_id," does not have a reporting entry asof ",reporting_current_date))
      
      #indicator_ids.keepfor <- NULL #Will be defined based on rsf_data query: if indicator_ids is specified (not NA) then filter-out to keep only requested indicators
      #this has the primary effect of filtering out the sys_rsf_X_reporting indicators that are always pulled in to ensure joins.
      

      requested_vars <- NULL
      #requested_status_vars <- NULL
      
      if (!is.null(indicator_variables)) requested_vars <- unique(trimws(unlist(strsplit(names(indicator_variables),
                                                                                         split=',',
                                                                                         fixed=T))))
     
    }

    #get indicators
    {
      indicators_requested <- unique(as.numeric(indicator_variables))
      if (length(indicator_variables)==0 || all(is.na(indicator_variables))) indicators_requested <- NA
      
      pfcbl_indicators <- rsf_indicators[indicator_id %in% indicators_requested,
                                          .(indicator_id,
                                            indicator_name,
                                            indicator_pfcbl_rank,
                                            data_category,
                                            data_type,
                                            indicator_sys_category,
                                            default_value,
                                            data_unit,
                                            is_periodic_or_flow_reporting)]
      
      pfcbl_indicators[is.na(is_periodic_or_flow_reporting),is_periodic_or_flow_reporting:=FALSE]
      
      if (any(!indicators_requested %in% pfcbl_indicators$indicator_id) & all(is.na(indicators_requested))==FALSE) {
        
        stop(paste0("Invalid indicator IDs requested for: ",
                    paste0(indicators_requested[which(!indicators_requested %in% pfcbl_indicators$indicator_id)])))
      }
      
      # if (length(indicators_requested)==0) {
      #   indicator_ids.keepfor <- unique(pfcbl_indicators$indicator_id)
      # } else {
      #   indicator_ids.keepfor <- indicators_requested
      # }
      
      #Request a non-existent indicator_id
      if (any(!indicator_variables %in% pfcbl_indicators$indicator_id)) indicator_variables <- indicator_variables[-which(!indicator_variables %in% pfcbl_indicators$indicator_id)]
      if (is.null(indicator_variables)) indicator_variables <- numeric(0)
      
      
      query_indicators <- data.table(indicator_id=as.numeric(indicator_variables),
                                     indicator_variable=names(indicator_variables))
      
      if (empty(query_indicators)) {
        query_indicators <- data.table(indicator_id=numeric(0),
                                       indicator_variable=character(0))
      } else  {
        query_indicators <- query_indicators[,.(indicator_variable=unlist(strsplit(indicator_variable,
                                                                                   split=',',
                                                                                   fixed=T),recursive = F)),
                                         by=.(indicator_id)]
      }
      
      query_indicators[,
                       indicator_variable_class:=gsub("^([a-z]+).*","\\1",indicator_variable)]

      #ensure .current or .previous are part of the variable class
      query_indicators[indicator_variable_class %in% c("min","max","sum"),
                       indicator_variable_class:=gsub("^([a-z]+\\.[a-z]+).*","\\1",indicator_variable)]      
      #Issuances:
      # #.current and .previous have different query structures and "issuances" isn't a proper class
      query_indicators[indicator_variable_class=="issuances",
                       indicator_variable_class:=indicator_variable]
      
      query_indicators <- unique(query_indicators)
      query_indicators <- query_indicators[indicator_variable %in% CALCULATIONS_ENVIRONMENT$indicator_ATTRIBUTES]
      

      query_indicators <- unique(query_indicators)
      query_indicators[rsf_indicators,
                       `:=`(indicator_name=i.indicator_name,
                            indicator_name_variable=paste0(i.indicator_name,".",indicator_variable),
                            pfcbl_category=i.data_category,
                            data_type=i.data_type,
                            default_value=i.default_value,
                            data_unit=i.data_unit),
                       on=.(indicator_id)]
    }
    
    
    # pfcbl_ids_old <- as.data.frame(pfcbl_ids);setDT(pfcbl_ids_old)
    # pfcbl_family_old <- as.data.frame(pfcbl_family);setDT(pfcbl_family_old)
    # pfcbl_family_long_old <- as.data.frame(pfcbl_family_old); setDT(pfcbl_family_long_old)
    
    #get pfcbl_ids
    {

      pfcbl_categories <- na.omit(c(for_pfcbl_categories,
                                    pfcbl_indicators[order(indicator_pfcbl_rank),data_category]))

      pfcbl_categories <- unique(pfcbl_categories)
      #passed a null/empty indicator request in.  So just request all pfcbl categories

      if (length(pfcbl_categories)==0) {
        pfcbl_categories <- c("program","facility","client","borrower","loan")
      }
      
      
      #If we request a global indicator, add-in the global rsf_pfcbl_id
      if (any(pfcbl_categories=="global")) {
        
        if (!any(for_rsf_pfcbl_ids==0)) {
          for_rsf_pfcbl_ids <- c(0,for_rsf_pfcbl_ids)
        }
        if (!any(pfcbl_categories=="program")) {
          pfcbl_categories <- c("program",pfcbl_categories)
        }
      
        #because there is no rsf_global_id column to request.
        pfcbl_categories <- pfcbl_categories[-which(pfcbl_categories=="global")]
      }

      #ordering by indicator_pfcbl_ranks ensures program>facility>client>borrower>loan ordering; which is important for filtering NA values below
      #very important for removing extra NA values!!  Since only a child category can have NA but never a parent category
      pfcbl_categories <- pfcbl_categories[order(match(pfcbl_categories,c("global","program","facility","client","borrower","loan")))]
      
      
      
      
      
      pfcbl_categories <- paste0("ids.rsf_",pfcbl_categories,"_id",collapse=",")
      
      pfcbl_sql <- paste0("select ",paste0(c("ids.rsf_pfcbl_id","ids.pfcbl_category",pfcbl_categories),collapse=","))
      
      if (any(query_indicators$indicator_variable == "info.createddate")) {
        pfcbl_sql <- paste0(pfcbl_sql,", ids.created_in_reporting_asof_date")
      }
      
      pfcbl_sql <- paste0(pfcbl_sql," from p_rsf.rsf_pfcbl_ids ids ")
      
      if (grepl("ids.rsf_program_id",pfcbl_sql)) {
        pfcbl_sql <- gsub("ids\\.rsf_program_id","coalesce(rf.rsf_program_id,ids.rsf_program_id) as rsf_program_id",pfcbl_sql)
        pfcbl_sql <- paste0(pfcbl_sql," 
                            left join p_rsf.rsf_facilities rf on rf.rsf_facility_id = ids.rsf_facility_id ")
      }
      
      

      pfcbl_ids <- dbGetQuery(pool,glue(
                              "{pfcbl_sql}
                              where ids.created_in_reporting_asof_date <= $1::date
                               and ids.rsf_pfcbl_id = any($2::int[])"),
                              params=list(reporting_current_date,
                                          dbMakeIntArray(for_rsf_pfcbl_ids)))
      
      setDT(pfcbl_ids)
      
      
      if (any(pfcbl_indicators$data_category=="global")) {
        pfcbl_ids[,rsf_global_id:=as.integer(0)]
        setcolorder(pfcbl_ids,
                    neworder="rsf_global_id")
      }
      
      if (any(names(pfcbl_ids)=="rsf_program_id")) {
        pfcbl_ids[rsf_program_id==0,
                  rsf_program_id:=as.integer(NA)]
      }

      pfcbl_family <- pfcbl_ids[,
                                .SD,
                                .SDcols=c(grep("^rsf_global_id|rsf_program_id|rsf_facility_id|rsf_client_id|rsf_borrower_id|rsf_loan_id$",names(pfcbl_ids),value=T))]
      
      pfcbl_ids <- pfcbl_ids[,
                             .SD,
                             .SDcols=setdiff(names(pfcbl_ids),names(pfcbl_family))]
      
      pfcbl_ids <- unique(pfcbl_ids)
      
      if (any(sapply(pfcbl_family,anyNA))) {
        
        #For example: we request a client ID and a bunch of loan IDs and we request for a date where no loans have been created (say it's the date of creation, before effectiveness)
        #rsf_loan_id column will be NA.  But rightly so, since client has no loans.
        #And so the result sent will include only rsf_client_id (with a value), and rsf_loan_id (with nothing).  We can't remove the NA rsf_loan ID row because then there would be no
        #rsf_client_id and just an empty result set.
        
        #to ensure that row i and i+1 will have the same parents, if possible.
        setorderv(pfcbl_family,
                  cols=names(pfcbl_family))
        
        na_rows <- which(is.na(pfcbl_family[[ncol(pfcbl_family)]]))
        na_rows <- na_rows[length(na_rows):1] #reverse order
        
        for (i in na_rows) {
          
          if (i >= nrow(pfcbl_family)) next;
          
          pfcbl_row <- pfcbl_family[i]
          
          na_cols <- sum(is.na(pfcbl_row)) #Any entity with an ID must have a parent with an ID, so NAs sum-up from last to first
          #Seems unlikely we could generate a query with all NAs, but maybe...
          
          if (na_cols==ncol(pfcbl_family)) {
            pfcbl_family <- pfcbl_family[-i]
            
            
            #says that for the current row with NA values, the non-NA values can be found in the next row
            #and therefore, we can remove this NA row since it will not result in loss of any parent rsf_pfcbl_ids
          } else if (empty(fsetdiff(pfcbl_row[,1:(ncol(pfcbl_family)-na_cols)],pfcbl_family[i+1,1:(ncol(pfcbl_family)-na_cols)]))) {
            pfcbl_family <- pfcbl_family[-i]
            
            
          }
        }
        
      }
      
      #only for missing entities and just generates noise
      #pfcbl_family[is.na(pfcbl_family)] <- -(1:sum(is.na(pfcbl_family))) #pseudo IDs for requested entities that don't exist
      
      #Because if we request for_rsf_pfcbl_ids, those may or may not explicitly include parents.  So this dcast will unnest parent entities without the need to explicitly query them.
      missing_pfcbl_parent_ids <- melt.data.table(pfcbl_family,
                                           id.vars=.I,
                                           measure.vars=names(pfcbl_family),
                                           variable.name="pfcbl_category",
                                           value.name="rsf_pfcbl_id",
                                           value.factor = F,
                                           variable.factor = F)
      missing_pfcbl_parent_ids <- unique(missing_pfcbl_parent_ids[!rsf_pfcbl_id %in% pfcbl_ids$rsf_pfcbl_id])
      missing_pfcbl_parent_ids <- missing_pfcbl_parent_ids[!is.na(rsf_pfcbl_id)]
      
      if (!empty(missing_pfcbl_parent_ids)) {
        missing_pfcbl_parent_ids[,pfcbl_category:=gsub("^rsf_([a-z]+)_id$","\\1",pfcbl_category)] 
        
        pfcbl_names <- setdiff(names(pfcbl_ids),names(missing_pfcbl_parent_ids))
        if (length(pfcbl_names) > 0) {
          missing_pfcbl_parent_ids[,
                            (pfcbl_names):=NA]
        }
        
        setcolorder(missing_pfcbl_parent_ids,
                    neworder = names(pfcbl_ids))
        
        pfcbl_ids <- rbindlist(list(pfcbl_ids,
                                    missing_pfcbl_parent_ids))
      }

      query_rsf_pfcbl_pfcbl_family_ids <- pfcbl_ids[pfcbl_category %in% pfcbl_indicators[,unique(data_category)],
                                                    rsf_pfcbl_id]
      
     
      
      if (empty(pfcbl_ids)) {
        stop("Empty pfcbl IDs")
      }
      
      pfcbl_family[,
                   reporting_current_date:=reporting_current_date]
    }
    
    #get the data
    {
      rsf_data <- data.table(reporting_asof_date=as.Date(numeric(0)),
                             rsf_pfcbl_id=numeric(0),
                             data_id=numeric(0),
                             indicator_id=numeric(0),
                             data_value=character(0),
                             data_unit=character(0),
                             data_class=character(0),
                             data_value_changed=logical(0),
                             data_value_updated=logical(0),
                             data_asof_date=as.Date(numeric(0)),
                             reportnumber=numeric(0))
      
      #issuances.previous aren't date-based so exclude 
      quarter_previous_date <- lubridate::floor_date(ymd(reporting_current_date),unit="quarter")-1
      
      # if (any(grepl("previous",query_indicators$indicator_variable)==TRUE &
      #         grepl("issuances\\.previous",query_indicators$indicator_variable)==FALSE)) {
      #   
      #   quarter_previous_date <- 
      #   # 
      #   # pId <- pfcbl_ids[pfcbl_category=="program",unique(rsf_pfcbl_id)]
      #   # if (length(pId) !=1) {
      #   #   stop("Multiple program IDs requested and not allowed")
      #   # }
      #   # 
      #   # query_previous_date <- dbGetQuery(pool,"
      #   #                                     select 
      #   #                                       prd.valid_reporting_date 
      #   #                                     from p_rsf.rsf_program_reporting_dates prd
      #   #                                     where prd.rsf_program_id = $1::int
      #   #                                       and prd.valid_reporting_date < $2::date
      #   #                                     order by prd.valid_reporting_date desc
      #   #                                     limit 1",
      #   #                                   params=list(pId,
      #   #                                               reporting_current_date))
      #   # 
      #   # if (!empty(query_previous_date)) {
      #   #   program_previous_date <- query_previous_date$valid_reporting_date
      #   # } 
      # } 
      
      if (any(query_indicators$indicator_variable_class=="current")) {
        
        query_indicator_ids <- query_indicators[indicator_variable_class=="current",unique(indicator_id)]
        query_rsf_data <- dbGetQuery(pool,"
                                      select 
                                      	end_period.reporting_asof_date as data_asof_date,
                                      	ids.rsf_pfcbl_id,
                                      	end_period.data_id,
                                      	ind.indicator_id,
                                      	end_period.data_value,
                                      	coalesce(end_period.data_unit,ind.data_unit) as data_unit,
                                        end_period.reportnumber,
                                        end_period.data_value_changed::bool AND end_period.reporting_asof_date = $3::date as data_value_changed,
                                        end_period.reporting_asof_date = $3::date as data_value_updated
                                      from p_rsf.rsf_pfcbl_ids ids
                                      inner join p_rsf.indicators ind on ind.data_category = ids.pfcbl_category
                                      inner join lateral (select
                                                            rdc.data_id,
                                      											rdc.reporting_asof_date,
                                      											rdc.data_value,
                                      											rdc.data_unit,
                                                            count(*) over() as reportnumber,
                                                            case 
                                                              when lag(rdc.data_id,1) over(order by reporting_asof_date) is NULL 
                                                              then false
                                                              
                                                              -- Any unit change is an unambiguous change
                                                              when rdc.data_unit is distinct from lag(rdc.data_unit,1) over(order by reporting_asof_date)
                                                              then true
                                                            
                                                              -- An update from zero to blank (or blank to zero) will count as an update, but not a change
                                                              -- as numerically these are nothing before and still nothing now.
                                                              when ind.data_type in ('number','percent','currency')
                                                                   AND NULLIF(lag(rdc.data_value,1) over(order by reporting_asof_date),'0') 
                                                                       IS NOT DISTINCT FROM
                                                                       NULLIF(rdc.data_value,'0')
                                                              then false
                                     
                                                              else rdc.data_value is distinct from lag(rdc.data_value,1) over(order by reporting_asof_date)
                                                                   
                                                            end::bool as data_value_changed
                                      										from p_rsf.rsf_data_current rdc
                                      										where rdc.rsf_pfcbl_id = ids.rsf_pfcbl_id
                                      										  and rdc.indicator_id = ind.indicator_id
                                      											and rdc.reporting_asof_date <= $3::date
                                      										order by 
                                      										  rdc.reporting_asof_date desc
                                      										limit 1) end_period on true
                                      where ids.rsf_pfcbl_id = any($1::int[])
                                      	and ind.indicator_id = any($2::int[])",
                               params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                           dbMakeIntArray(query_indicator_ids),
                                           reporting_current_date))
  
        setDT(query_rsf_data)

        query_rsf_data[,data_class:="current"]

        query_rsf_data[,
                       reporting_asof_date:=reporting_current_date]

        # if (!empty(query_rsf_data)) {
        #   query_rsf_data[,
        #                  `:=`(reporting_asof_date=reporting_current_date,
        #                       data_value_changed=(fcase(reportnumber==1 & 
        #                                                 reporting_current_date <= data_asof_date,NA, #First reporting isn't a "change" it's a first entry, an NA.
        #                                                 is.same_text()
        #                                                 reporting_current_date == data_asof_date,TRUE,
        #                                                 default=FALSE)),
        #                       data_value_updated=(data_asof_date==reporting_current_date))]
        # }        
        setcolorder(query_rsf_data,
                    neworder=names(rsf_data))
        
        rsf_data <- rbindlist(list(rsf_data,
                                   query_rsf_data))
        
        query_rsf_data <- NULL
      }
      
    
      if (any(query_indicators$indicator_variable_class=="previous")) {
        
        query_indicator_ids <- query_indicators[indicator_variable_class=="previous",unique(indicator_id)]
        
        
        query_rsf_data <- dbGetQuery(pool,"
                                      select 
                                      	end_period.reporting_asof_date as data_asof_date,
                                      	ids.rsf_pfcbl_id,
                                      	end_period.data_id,
                                      	ind.indicator_id,
                                      	end_period.data_value,
                                      	coalesce(end_period.data_unit,ind.data_unit) as data_unit
                                      from p_rsf.rsf_pfcbl_ids ids
                                      inner join p_rsf.indicators ind on ind.data_category = ids.pfcbl_category
                                      inner join lateral (select
                                                            rdc.data_id,
                                      											rdc.reporting_asof_date,
                                      											rdc.data_value,
                                      											rdc.data_unit
                                      										from p_rsf.rsf_data_current rdc
                                      										where rdc.rsf_pfcbl_id = ids.rsf_pfcbl_id
                                      										  and rdc.indicator_id = ind.indicator_id
                                      											and rdc.reporting_asof_date <= $3::date
                                      										order by 
                                      										  rdc.reporting_asof_date desc
                                      										limit 1) end_period on true
                                      where ids.rsf_pfcbl_id = any($1::int[])
                                      	and ind.indicator_id = any($2::int[])",
                                     params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                 dbMakeIntArray(query_indicator_ids),
                                                 quarter_previous_date))
        
        setDT(query_rsf_data)
        query_rsf_data[,data_class:="previous"]
        
        query_rsf_data[,
                       `:=`(reporting_asof_date=reporting_current_date,
                            data_value_changed=as.logical(NA),
                            data_value_updated=(data_asof_date==quarter_previous_date), #update meaningful for zero-out flow data
                            reportnumber=as.numeric(NA))]
        
        setcolorder(query_rsf_data,neworder=names(rsf_data))
        rsf_data <- rbindlist(list(rsf_data,
                                   query_rsf_data))
        
        query_rsf_data <- NULL
      }

      if (any(grepl("^issuances",query_indicators$indicator_variable_class))) {
        
        query_issuances_indicators <- query_indicators[grepl("^issuances",indicator_variable_class)]
        query_issuances_indicators_prior <- query_issuances_indicators[grepl("\\.prior",indicator_variable)]
        query_issuances_indicators_primary <- query_issuances_indicators[grepl("\\.primary",indicator_variable)]
        issuances_rsf_data <- data.table(data_asof_date=as.Date(numeric(0)),
                                   rsf_pfcbl_id=numeric(0),
                                   data_id=numeric(0),
                                   indicator_id=numeric(0),
                                   data_value=character(0),
                                   data_unit=character(0),
                                   data_class=character(0))
        
        if (!empty(query_issuances_indicators_prior)) {
          
        
          query_rsf_data <- dbGetQuery(pool,"
            select 
            	current.reporting_asof_date as data_asof_date,
            	ids.rsf_pfcbl_id,
            	current.data_id,
            	ind.indicator_id,
            	current.data_value,
            	current.data_unit
            from p_rsf.rsf_pfcbl_ids ids
            inner join p_rsf.indicators ind on ind.data_category = ids.pfcbl_category
            inner join lateral (select id,reporting_asof_date 
                                from p_rsf.rsf_data_current_names_and_ids nids
                                where nids.rsf_pfcbl_id = ids.rsf_pfcbl_id
                                  and nids.reporting_asof_date <= $3::date
                                order by nids.reporting_asof_date desc
                                limit 1) as series on true
            inner join lateral (select nids.rsf_pfcbl_id
                                from p_rsf.rsf_pfcbl_ids bids
                                inner join p_rsf.rsf_data_current_names_and_ids nids on nids.rsf_pfcbl_id = bids.rsf_loan_id
                                where bids.rsf_borrower_id = ids.rsf_borrower_id
                                  and nids.id = series.id
                                  and nids.reporting_asof_date <= series.reporting_asof_date
                                  and nids.rsf_pfcbl_id < ids.rsf_pfcbl_id
                                order by nids.rsf_pfcbl_id desc
                                limit 1) as prior on true
            inner join lateral (select 
                                rdc.data_id,
          											rdc.reporting_asof_date,
          											rdc.data_value,
          											rdc.data_unit
          											from p_rsf.rsf_data_current rdc
          											where rdc.rsf_pfcbl_id = prior.rsf_pfcbl_id
          											  and rdc.indicator_id = ind.indicator_id
          											  and rdc.reporting_asof_date <= $3::date
          											order by rdc.reporting_asof_date desc
          											limit 1) as current on true
            where ids.rsf_pfcbl_id = any($1::int[])
              and ids.pfcbl_category = 'loan'
              and ids.created_in_reporting_asof_date <= $3::date
            	and ind.indicator_id = any($2::int[])",
             params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                         dbMakeIntArray(query_issuances_indicators_prior[indicator_variable_class=="issuances.prior",
                                                                         unique(indicator_id)]),
                         reporting_current_date))
          
          setDT(query_rsf_data)
          query_rsf_data[,
                         data_class:="issuances.prior"]
          
          issuances_rsf_data <- rbindlist(list(issuances_rsf_data,
                                         query_rsf_data))
          query_rsf_data <- NULL
          
          
        }
        
        if (!empty(query_issuances_indicators_primary)) {
          
          query_rsf_data <- dbGetQuery(pool,"
            select 
            	current.reporting_asof_date as data_asof_date,
            	ids.rsf_pfcbl_id,
            	current.data_id,
            	ind.indicator_id,
            	current.data_value,
            	current.data_unit
            from p_rsf.rsf_pfcbl_ids ids
            inner join p_rsf.indicators ind on ind.data_category = ids.pfcbl_category
            inner join lateral (select id,reporting_asof_date 
                                from p_rsf.rsf_data_current_names_and_ids nids
                                where nids.rsf_pfcbl_id = ids.rsf_pfcbl_id
                                  and nids.reporting_asof_date <= $3::date
                                order by nids.reporting_asof_date desc
                                limit 1) as series on true
            inner join lateral (select nids.rsf_pfcbl_id
                                from p_rsf.rsf_pfcbl_ids bids
                                inner join p_rsf.rsf_data_current_names_and_ids nids on nids.rsf_pfcbl_id = bids.rsf_loan_id
                                where bids.rsf_borrower_id = ids.rsf_borrower_id
                                  and nids.id = series.id
                                  and nids.reporting_asof_date <= series.reporting_asof_date
                                  and nids.rsf_pfcbl_id < ids.rsf_pfcbl_id
                                order by nids.rsf_pfcbl_id asc
                                limit 1) as prior on true
            inner join lateral (select 
                                rdc.data_id,
          											rdc.reporting_asof_date,
          											rdc.data_value,
          											rdc.data_unit
          											from p_rsf.rsf_data_current rdc
          											where rdc.rsf_pfcbl_id = prior.rsf_pfcbl_id
          											  and rdc.indicator_id = ind.indicator_id
          											  and rdc.reporting_asof_date <= $3::date
          											order by rdc.reporting_asof_date desc
          											limit 1) as current on true
            where ids.rsf_pfcbl_id = any($1::int[])
              and ids.pfcbl_category = 'loan'
              and ids.created_in_reporting_asof_date <= $3::date
            	and ind.indicator_id = any($2::int[])",
                                       params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                   dbMakeIntArray(query_issuances_indicators_primary[indicator_variable_class=="issuances.primary",
                                                                                                   unique(indicator_id)]),
                                                   reporting_current_date))
          
          setDT(query_rsf_data)
          query_rsf_data[,
                         data_class:="issuances.primary"]
          
          issuances_rsf_data <- rbindlist(list(issuances_rsf_data,
                                         query_rsf_data))
          query_rsf_data <- NULL
          
          
        }
        
        issuances_rsf_data[,
                     `:=`(reporting_asof_date=reporting_current_date,
                          data_value_changed=as.logical(NA),
                          data_value_updated=as.logical(NA),
                          reportnumber=as.logical(NA))]
        setcolorder(issuances_rsf_data,
                    neworder=names(rsf_data))
        rsf_data <- rbindlist(list(rsf_data,
                                   issuances_rsf_data))
        
        
      }
      
      if (any(grepl("^(min|max|sum)",query_indicators$indicator_variable_class))) {
        query_mms_indicators <- query_indicators[grepl("^(min|max|sum)",indicator_variable_class)]
        query_mms_indicators_current <- query_mms_indicators[grepl("\\.current$",indicator_variable)]
        query_mms_indicators_previous <- query_mms_indicators[grepl("\\.previous$",indicator_variable)]
        mms_rsf_data <- data.table(data_asof_date=as.Date(numeric(0)),
                                   rsf_pfcbl_id=numeric(0),
                                   data_id=numeric(0),
                                   indicator_id=numeric(0),
                                   data_value=character(0),
                                   data_unit=character(0),
                                   data_class=character(0))
        
        if (!empty(query_mms_indicators_current)) {
          
          if (any(query_mms_indicators_current$indicator_variable_class=="min.current")) {
            query_rsf_data <- dbGetQuery(pool,"
                                        select distinct on (min_period.rsf_pfcbl_id,min_period.indicator_id) 
                                        	min_period.reporting_asof_date as data_asof_date,
                                        	min_period.rsf_pfcbl_id,
                                        	min_period.data_id,
                                        	min_period.indicator_id,
                                        	min_period.data_value,
                                        	min_period.data_unit
                                        from p_rsf.rsf_data_current min_period
                                        where min_period.rsf_pfcbl_id = any($1::int[])
                                        	and min_period.indicator_id = any($2::int[])
                                          and min_period.reporting_asof_date <= $3::date
                                        order by 
                                          min_period.rsf_pfcbl_id,
                                          min_period.indicator_id,
                                          case when isnumeric(min_period.data_value) then (min_period.data_value::numeric) else NULL end asc nulls last,
                                          min_period.data_value asc nulls last,
                                          min_period.reporting_asof_date asc",
                                        params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                    dbMakeIntArray(query_mms_indicators_current[indicator_variable_class=="min.current",unique(indicator_id)]),
                                                    reporting_current_date))
          
            setDT(query_rsf_data)
            query_rsf_data[,
                           data_class:="min.current"]
            
            mms_rsf_data <- rbindlist(list(mms_rsf_data,
                                           query_rsf_data))
            query_rsf_data <- NULL
          }
          if (any(query_mms_indicators_current$indicator_variable_class=="max.current")) {
            query_rsf_data <- dbGetQuery(pool,"
                                        select distinct on (max_period.rsf_pfcbl_id,max_period.indicator_id) 
                                        	max_period.reporting_asof_date as data_asof_date,
                                        	max_period.rsf_pfcbl_id,
                                        	max_period.data_id,
                                        	max_period.indicator_id,
                                        	max_period.data_value,
                                        	max_period.data_unit
                                        from p_rsf.rsf_data_current max_period
                                        where max_period.rsf_pfcbl_id = any($1::int[])
                                        	and max_period.indicator_id = any($2::int[])
                                          and max_period.reporting_asof_date <= $3::date
                                        order by 
                                          max_period.rsf_pfcbl_id,
                                          max_period.indicator_id,
                                          case when isnumeric(max_period.data_value) then (max_period.data_value::numeric) else NULL end desc nulls last,
                                          max_period.data_value desc nulls last,
                                          max_period.reporting_asof_date desc",
                                        params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                    dbMakeIntArray(query_mms_indicators_current[indicator_variable_class=="max.current",unique(indicator_id)]),
                                                    reporting_current_date))
            
            setDT(query_rsf_data)
            query_rsf_data[,
                           data_class:="max.current"]
            
            mms_rsf_data <- rbindlist(list(mms_rsf_data,
                                           query_rsf_data))
            query_rsf_data <- NULL
          }
          if (any(query_mms_indicators_current$indicator_variable_class=="sum.current")) {
            query_rsf_data <- dbGetQuery(pool,"
                                        select distinct on (sum_period.rsf_pfcbl_id,sum_period.indicator_id)
                                        	sum_period.reporting_asof_date as data_asof_date,
                                        	sum_period.rsf_pfcbl_id,
                                        	sum_period.data_id,
                                        	sum_period.indicator_id,	
                                        	sum(sum_period.data_value::numeric) over(partition by sum_period.rsf_pfcbl_id,sum_period.indicator_id) as data_value,
                                        	sum_period.data_unit
                                        from p_rsf.rsf_data_current sum_period
                                        where sum_period.rsf_pfcbl_id = any($1::int[])
                                        	and sum_period.indicator_id = any($2::int[])
                                          and sum_period.reporting_asof_date <= $3::date
                                          and public.isnumeric(sum_period.data_value) = true
                                        order by 
                                          sum_period.rsf_pfcbl_id,
                                          sum_period.indicator_id,
                                          sum_period.reporting_asof_date desc",
                                        params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                    dbMakeIntArray(query_mms_indicators_current[indicator_variable_class=="sum.current",unique(indicator_id)]),
                                                    reporting_current_date))
            
            setDT(query_rsf_data)
            query_rsf_data[,
                           data_class:="sum.current"]
            
            mms_rsf_data <- rbindlist(list(mms_rsf_data,
                                           query_rsf_data))
            query_rsf_data <- NULL
          }
        }
        
        if (!empty(query_mms_indicators_previous)) {
          
          if (any(query_mms_indicators_previous$indicator_variable_class=="min.previous")) {
            query_rsf_data <- dbGetQuery(pool,"
                                        select distinct on (min_period.rsf_pfcbl_id,min_period.indicator_id) 
                                        	min_period.reporting_asof_date as data_asof_date,
                                        	min_period.rsf_pfcbl_id,
                                        	min_period.data_id,
                                        	min_period.indicator_id,
                                        	min_period.data_value,
                                        	min_period.data_unit
                                        from p_rsf.rsf_data_current min_period
                                        where min_period.rsf_pfcbl_id = any($1::int[])
                                        	and min_period.indicator_id = any($2::int[])
                                          and min_period.reporting_asof_date <= $3::date
                                        order by 
                                          min_period.rsf_pfcbl_id,
                                          min_period.indicator_id,
                                          case when isnumeric(min_period.data_value) then (min_period.data_value::numeric) else NULL end asc nulls last,
                                          min_period.data_value asc nulls last,
                                          min_period.reporting_asof_date asc",
                                        params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                    dbMakeIntArray(query_mms_indicators_previous[indicator_variable_class=="min.previous",unique(indicator_id)]),
                                                    quarter_previous_date))
            
            setDT(query_rsf_data)
            query_rsf_data[,
                           data_class:="min.previous"]
            
            mms_rsf_data <- rbindlist(list(mms_rsf_data,
                                           query_rsf_data))
            query_rsf_data <- NULL
          }
          if (any(query_mms_indicators_previous$indicator_variable_class=="max.previous")) {
            query_rsf_data <- dbGetQuery(pool,"
                                        select distinct on (max_period.rsf_pfcbl_id,max_period.indicator_id) 
                                        	max_period.reporting_asof_date as data_asof_date,
                                        	max_period.rsf_pfcbl_id,
                                        	max_period.data_id,
                                        	max_period.indicator_id,
                                        	max_period.data_value,
                                        	max_period.data_unit
                                        from p_rsf.rsf_data_current max_period
                                        where max_period.rsf_pfcbl_id = any($1::int[])
                                        	and max_period.indicator_id = any($2::int[])
                                          and max_period.reporting_asof_date <= $3::date
                                        order by 
                                          max_period.rsf_pfcbl_id,
                                          max_period.indicator_id,
                                          case when isnumeric(max_period.data_value) then (max_period.data_value::numeric) else NULL end desc nulls last,
                                          max_period.data_value desc nulls last ,
                                          max_period.reporting_asof_date desc",
                                        params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                    dbMakeIntArray(query_mms_indicators_previous[indicator_variable_class=="max.previous",unique(indicator_id)]),
                                                    quarter_previous_date))
            
            setDT(query_rsf_data)
            query_rsf_data[,
                           data_class:="max.previous"]
            
            mms_rsf_data <- rbindlist(list(mms_rsf_data,
                                           query_rsf_data))
            query_rsf_data <- NULL
          }
          if (any(query_mms_indicators_previous$indicator_variable_class=="sum.previous")) {
            query_rsf_data <- dbGetQuery(pool,"
                                        select distinct on (sum_period.rsf_pfcbl_id,sum_period.indicator_id)
                                        	sum_period.reporting_asof_date as data_asof_date,
                                        	sum_period.rsf_pfcbl_id,
                                        	sum_period.data_id,
                                        	sum_period.indicator_id,	
                                        	sum(sum_period.data_value::numeric) over(partition by sum_period.rsf_pfcbl_id,sum_period.indicator_id) as data_value,
                                        	sum_period.data_unit
                                        from p_rsf.rsf_data_current sum_period
                                        where sum_period.rsf_pfcbl_id = any($1::int[])
                                        	and sum_period.indicator_id = any($2::int[])
                                          and sum_period.reporting_asof_date <= $3::date
                                          and public.isnumeric(sum_period.data_value) = true
                                        order by 
                                          sum_period.rsf_pfcbl_id,
                                          sum_period.indicator_id,
                                          sum_period.reporting_asof_date desc",
                                        params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                    dbMakeIntArray(query_mms_indicators_previous[indicator_variable_class=="sum.previous",unique(indicator_id)]),
                                                    quarter_previous_date))
            
            setDT(query_rsf_data)
            query_rsf_data[,
                           data_class:="sum.previous"]
            
            mms_rsf_data <- rbindlist(list(mms_rsf_data,
                                           query_rsf_data))
            query_rsf_data <- NULL
          }
        }
        
        mms_rsf_data[,
                     `:=`(reporting_asof_date=reporting_current_date,
                          data_value_changed=as.logical(NA),
                          data_value_updated=as.logical(NA),
                          reportnumber=as.logical(NA))]
        setcolorder(mms_rsf_data,
                    neworder=names(rsf_data))
        rsf_data <- rbindlist(list(rsf_data,
                                   mms_rsf_data))
      }
      
      
      #First should probably be obsoleted: is it really useful?
      # > lookup entity creation date with sys_entity_reporting.first.reporting_date ?
      if (any(query_indicators$indicator_variable_class=="first")) {
        
        query_indicator_ids <- query_indicators[indicator_variable_class=="first",unique(indicator_id)]
        
        #note: first reporting may be a default/blank entry entered on entity creation and may not strictly reflect the first value reported by the entity
        query_rsf_data <- dbGetQuery(pool,"
                                      select 
                                      	first_period.reporting_asof_date as data_asof_date,
                                      	ids.rsf_pfcbl_id,
                                      	first_period.data_id,
                                      	ind.indicator_id,
                                      	first_period.data_value,
                                      	first_period.data_unit
                                      from p_rsf.rsf_pfcbl_ids ids
                                      inner join p_rsf.indicators ind on ind.data_category = ids.pfcbl_category
                                      inner join lateral (select
                                                            rdc.data_id,
                                      											rdc.reporting_asof_date,
                                      											rdc.data_value,
                                      											rdc.data_unit
                                      										from p_rsf.rsf_data_current rdc
                                      										inner join p_rsf.rsf_data rd on rd.data_id = rdc.data_id
                                      										where rdc.rsf_pfcbl_id = ids.rsf_pfcbl_id
                                      										  and rdc.indicator_id = ind.indicator_id
                                      											and rdc.reporting_asof_date <= $3::date
                                      										order by 
                                                            rdc.data_value is not null desc,
                                      										  rdc.reporting_asof_date asc         -- order by asc instead of desc, because first
                                      										limit 1) first_period on true
                                      where ids.rsf_pfcbl_id = any($1::int[])
                                      	and ind.indicator_id = any($2::int[])",
                                     params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                 dbMakeIntArray(query_indicator_ids),
                                                 reporting_current_date))
        
        setDT(query_rsf_data)
        query_rsf_data[,data_class:="first"]
        
        query_rsf_data[,
                       `:=`(reporting_asof_date=reporting_current_date,
                            data_value_changed=as.logical(NA),
                            data_value_updated=as.logical(TRUE),
                            reportnumber=as.numeric(NA))]
        
        
        setcolorder(query_rsf_data,neworder=names(rsf_data))
        rsf_data <- rbindlist(list(rsf_data,
                                   query_rsf_data))
        
        query_rsf_data <- NULL
      }

      if (any(query_indicators$indicator_variable_class=="all")) {
        
        query_indicator_ids <- query_indicators[indicator_variable_class=="all",unique(indicator_id)]
        query_rsf_data <- dbGetQuery(pool,"
                                     select 
                                      	rdc.reporting_asof_date as data_asof_date,
                                      	rdc.rsf_pfcbl_id,
                                      	rdc.data_id,
                                      	rdc.indicator_id,
                                      	rdc.data_value,
                                      	coalesce(rdc.data_unit,ind.data_unit) as data_unit
                                      from p_rsf.rsf_pfcbl_ids ids
                                      inner join p_rsf.indicators ind on ind.data_category = ids.pfcbl_category
                                      inner join p_rsf.rsf_data_current rdc on rdc.rsf_pfcbl_id = ids.rsf_pfcbl_id
                                                                           and rdc.indicator_id = ind.indicator_id
                                                                           and rdc.reporting_asof_date <= $3::date
                                      where ids.rsf_pfcbl_id = any($1::int[])
                                      	and ind.indicator_id = any($2::int[])",
                                     params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                 dbMakeIntArray(query_indicator_ids),
                                                 reporting_current_date))
        
        setDT(query_rsf_data)
        query_rsf_data[,data_class:="all"]
        query_rsf_data[,
                       `:=`(reporting_asof_date=reporting_current_date,
                            data_value_changed=as.logical(NA),
                            data_value_updated=as.logical(TRUE),
                            reportnumber=as.numeric(NA))]
        
        setorder(query_rsf_data,
                 rsf_pfcbl_id,
                 indicator_id,
                 reporting_asof_date,
                 data_asof_date,
                 data_id)
        
        #There may not be any "all" if indicator was never reported.  So add a placeholder before calculating these values
        query_rsf_data[,`:=`(data_value_changed=as.logical(NA),
                             reportnumber=as.numeric(NA))]
        
        
        if (!empty(query_rsf_data)) {
          query_rsf_data[,
                         `:=`(data_value_changed=!(paste0(data_value,data_unit)==shift(paste0(data_value,data_unit),type="lag",n=1)),
                              reportnumber=1:.N),
                         by=.(rsf_pfcbl_id,indicator_id)]
        }        
        
        setcolorder(query_rsf_data,neworder=names(rsf_data))
        rsf_data <- rbindlist(list(rsf_data,
                                   query_rsf_data))
        
        query_rsf_data <- NULL
      }
      
      if (any(query_indicators$indicator_variable_class=="conflicts")) {
        
        query_indicator_ids <- query_indicators[indicator_variable_class=="conflicts",unique(indicator_id)]
        query_rsf_data <- dbGetQuery(pool,"
                                     select distinct on (chk.rsf_pfcbl_id,chk.indicator_id,chk.check_asof_date)
                                        chk.check_asof_date as data_asof_date,
                                        chk.rsf_pfcbl_id,
                                        chk.data_id,
                                        chk.indicator_id,
                                        chk.data_check_value as data_value,
                                      	chk.data_check_unit as data_unit,
                                      	chk.check_status
                                      from p_rsf.rsf_data_checks chk
                                      where chk.rsf_pfcbl_id = any($1::int[])
                                      	and chk.indicator_id = any($2::int[])
                                        and chk.check_asof_date <= $3::date
                                        and chk.check_has_data is true
                                      order by
                                        chk.rsf_pfcbl_id,
                                        chk.indicator_id,
                                        chk.check_asof_date,
                                        chk.evaluation_id desc",
                                     params=list(dbMakeIntArray(query_rsf_pfcbl_pfcbl_family_ids),
                                                 dbMakeIntArray(query_indicator_ids),
                                                 reporting_current_date))
        
        setDT(query_rsf_data)
        #conflicts only happen when overwrite equals DENY
        #Resolving will "reject" the calculation and use the reported one
        #Accepting will overwrite the data and eliminate the flag.
        #Therefore we only want "active" checks because if it's been resolved, it's been rejected
        #(so don't consider it!)
        query_rsf_data <- query_rsf_data[check_status=="active"]
        query_rsf_data[,check_status:=NULL]
        query_rsf_data[,data_class:="conflicts"]
        query_rsf_data[,
                       `:=`(reporting_asof_date=reporting_current_date,
                            data_value_changed=as.logical(NA),
                            data_value_updated=as.logical(TRUE),
                            reportnumber=as.numeric(NA))]
        
        setorder(query_rsf_data,
                 rsf_pfcbl_id,
                 indicator_id,
                 reporting_asof_date,
                 data_asof_date,
                 data_id)
        
        #There may not be any "conflicts" if indicator was never reported (or never had any conflicts!).  So add a placeholder before calculating these values
        query_rsf_data[,`:=`(data_value_changed=as.logical(NA),
                             reportnumber=as.numeric(NA))]
        
        
        if (!empty(query_rsf_data)) {
          query_rsf_data[,
                         `:=`(data_value_changed=!(paste0(data_value,data_unit,data_id)==shift(paste0(data_value,data_unit,data_id),type="lag",n=1)), #adds data_id to check_data_value
                              reportnumber=1:.N),
                         by=.(rsf_pfcbl_id,indicator_id)]
        }        
        
        setcolorder(query_rsf_data,neworder=names(rsf_data))
        rsf_data <- rbindlist(list(rsf_data,
                                   query_rsf_data))
        
        query_rsf_data <- NULL
      }
    }
    
    #info indicators
    {
      if (any(query_indicators$indicator_variable_class=="info")) {
        
        status_ids <- pfcbl_ids[pfcbl_indicators[query_indicators[indicator_variable_class=="info",
                                                                  .(indicator_id,indicator_variable)],
                                                 .(indicator_id,
                                                   indicator_sys_category,
                                                   data_unit,
                                                   data_class=indicator_variable,
                                                   pfcbl_category=data_category),
                                                 on=.(indicator_id),
                                                 nomatch=NULL],
                                .(rsf_pfcbl_id,
                                  indicator_id,
                                  data_unit,
                                  data_class),
                                on=.(pfcbl_category),
                                nomatch=NULL,
                                by=.EACHI
                                ][,
                                  .(rsf_pfcbl_id,
                                    indicator_id,
                                    data_unit,
                                    data_class)]
        
        if (!empty(status_ids)) {
          
          if (any(query_indicators$indicator_variable %in% c("info.name","info.id","info.rank","info.tranche"))) {
            
           
            
            status_data <- dbGetQuery(pool,"
               select 
                ids.rsf_pfcbl_id,
                nids.pfcbl_name,
                nids.id,
                nids.tranche_id,
                nids.rank_id
              from p_rsf.rsf_pfcbl_ids ids 
              left join lateral(select 
                                nids.pfcbl_name,
                                nids.id,
                                nids.tranche_id,
                                nids.rank_id
                                from p_rsf.rsf_data_current_names_and_ids nids 
                                where nids.rsf_pfcbl_id = ids.rsf_pfcbl_id
                                  and nids.reporting_asof_date <= $2::date
                                order by
                                reporting_asof_date desc
                                limit 1) as nids on true
              where ids.rsf_pfcbl_id = any($1::int[])
                and ids.created_in_reporting_asof_date <= $2::date",
                  params=list(dbMakeIntArray(status_ids[data_class %in% c("info.name","info.id","info.rank","info.tranche"),rsf_pfcbl_id]),
                              reporting_current_date))
            
            setDT(status_data)
            
            status_data <- rbindlist(list(
              status_data[status_ids[data_class=="info.name"],
                          .(rsf_pfcbl_id,
                            indicator_id,
                            data_class,
                            data_unit=pfcbl_name),
                          on=.(rsf_pfcbl_id),
                          nomatch=NULL],
              status_data[status_ids[data_class=="info.id"],
                          .(rsf_pfcbl_id,
                            indicator_id,
                            data_class,
                            data_unit=id),
                          on=.(rsf_pfcbl_id),
                          nomatch=NULL],
              status_data[status_ids[data_class=="info.tranche"],
                          .(rsf_pfcbl_id,
                            indicator_id,
                            data_class,
                            data_unit=tranche_id),
                          on=.(rsf_pfcbl_id),
                          nomatch=NULL],
              status_data[status_ids[data_class=="info.rank"],
                          .(rsf_pfcbl_id,
                            indicator_id,
                            data_class,
                            data_unit=rank_id),
                          on=.(rsf_pfcbl_id),
                          nomatch=NULL]))
            
            
            if (!empty(status_data)) {
              status_data <- status_data[,
                                         .(reporting_asof_date=reporting_current_date,
                                           rsf_pfcbl_id,
                                           data_id=as.numeric(NA),
                                           indicator_id,
                                           data_value=as.character(NA),
                                           data_unit, #using data_unit to carry the value as it's guaranteed character and wont throw NAs introduced by coercion warning
                                           data_class,
                                           data_value_changed=as.numeric(NA),
                                           data_value_updated=as.numeric(NA),
                                           data_asof_date=reporting_current_date,
                                           reportnumber=as.numeric(NA))]
            
              rsf_data <- rbindlist(list(rsf_data,
                                         status_data))
            }
          
            status_data <- NULL
          }
          
          if (any(query_indicators$indicator_variable == "info.computationdate")) {
            
            status_data <- status_ids[data_class=="info.computationdate"]
            
            status_data <- status_data[,
                                       .(reporting_asof_date=reporting_current_date,
                                         rsf_pfcbl_id,
                                         data_id=as.numeric(NA),
                                         indicator_id,
                                         data_value=as.character(NA), #because info.reportingdate takes reporting_asof_date as its value
                                         data_unit,
                                         data_class,
                                         data_value_changed=as.numeric(NA),
                                         data_value_updated=as.numeric(FALSE),
                                         data_asof_date=reporting_current_date,
                                         reportnumber=as.numeric(NA))]
            
            rsf_data <- rbindlist(list(rsf_data,
                                       status_data))
            status_data <- NULL
          }
          
          if (any(query_indicators$indicator_variable == "info.createddate")) {
            
            status_data <- status_ids[data_class=="info.createddate"]
            
            status_data[pfcbl_ids,
                        created_in_reporting_asof_date:=i.created_in_reporting_asof_date,
                        on=.(rsf_pfcbl_id)]
            
            status_data <- status_data[,
                                       .(reporting_asof_date=reporting_current_date,
                                         rsf_pfcbl_id,
                                         data_id=as.numeric(NA),
                                         indicator_id,
                                         data_value=as.character(NA), 
                                         data_unit,
                                         data_class,
                                         data_value_changed=as.numeric(NA),
                                         data_value_updated=as.numeric(FALSE),
                                         data_asof_date=created_in_reporting_asof_date,
                                         reportnumber=as.numeric(NA))]
            
            rsf_data <- rbindlist(list(rsf_data,
                                       status_data))
            status_data <- NULL
          }
        }
      }
    }
    
    
    #update reporting_current_date and indicator_names etc
    {
      #The very first data entry is neither a change nor non-change, just NA: cannot be changed or updated in reference to non-existent entry before
      #however it is an update
             
      #FLOW DATA
      #this the first data reported?
      rsf_data[
               data_value_updated==FALSE          & #and nothing submitted this reporting period
               indicator_id %in% pfcbl_indicators[is_periodic_or_flow_reporting==TRUE,
                                                  indicator_id], #and its a flow indicator
               data_value:=as.character(NA)] #then zero it out because last-reported value will not be a valid assumption. No change is valid assumption
      
      rsf_data[,reporting_current_date:=reporting_current_date]
      
      rsf_data[pfcbl_indicators,
               `:=`(indicator_name=i.indicator_name,
                    data_type=i.data_type,
                    data_category=i.data_category),
               on=.(indicator_id)]

    
      
      setcolorder(rsf_data,neworder=c("reporting_current_date",
                                      "reporting_asof_date",
                                      "rsf_pfcbl_id",
                                      "data_id",
                                      #"reporting_sequence_rank",
                                      "indicator_id",
                                      "indicator_name",
                                      "data_type",
                                      "data_category",
                                      "data_value",
                                      "data_unit",
                                      "data_class",
                                      "data_asof_date",
                                      "data_value_changed",
                                      "data_value_updated",
                                      "reportnumber"))
      
    }
    
    #finalize rsf_data
    {
      defaults <- unique(query_indicators[is.na(default_value) == FALSE,
                                          .(indicator_id,
                                            indicator_name,
                                            data_type,
                                            pfcbl_category,
                                            indicator_variable_class,
                                            data_unit,
                                            default_value)])
      
      if (!empty(defaults)) {
        defaults <- pfcbl_ids[defaults,
                              .(rsf_pfcbl_id,
                                indicator_id,
                                indicator_name,
                                data_type,
                                data_category=pfcbl_category,
                                data_class=indicator_variable_class,
                                default_unit=data_unit,
                                default_value),
                              on=.(pfcbl_category),
                              by=.EACHI] #multiple indicators with defaults possible per pfcbl_category
        
        
        defaults <- rsf_data[,.(rsf_pfcbl_id,
                               indicator_id,
                               data_class,
                               data_id)][defaults,
                             on=.(rsf_pfcbl_id,
                                  indicator_id,
                                  data_class)
                             ][is.na(data_id)]
      }
      
      if (!empty(defaults)) {
        
        defaults <- defaults[,
                 .(reporting_current_date,
                   reporting_asof_date=reporting_current_date,
                   rsf_pfcbl_id,
                   data_id,
                   indicator_id,
                   indicator_name,
                   data_type,
                   data_category,
                   data_value=default_value,
                   data_unit=default_unit,
                   data_class,
                   data_asof_date=reporting_current_date,
                   data_value_changed=FALSE,
                   data_value_updated=FALSE,
                   reportnumber=0)]
        
        defaults <- defaults[,.SD,
                             .SDcols=names(rsf_data)]
        
        rsf_data <- rbindlist(list(rsf_data,
                                   unique(defaults)))
      }
      
      #hmm...this doesn't work at all!  The defualt needs to be applied for non-existent data (ie, no data_id) not for NA data that can only exist if reported
      # rsf_data[pfcbl_indicators[is.na(default_value) == FALSE,
      #                           .(indicator_id,
      #                             default_value,
      #                             joincondition=as.character(NA))],
      #          `:=`(data_value=i.default_value,
      #               data_value_changed=FALSE), #a default value also counts as a non-change, like a first entry.
      #          on=.(indicator_id,
      #               data_value=joincondition)]
      
      setorder(rsf_data,
               reporting_current_date,
               rsf_pfcbl_id,
               indicator_id,
               #data_id,
               -reporting_asof_date,
               data_id)
    }
  }
  

  if (!empty(query_indicators)) {
    
    rsf_data_types <- list()
    rsf_data_types[[1]] <- c("number",
                             "percent",
                             "currency_ratio",
                             "currency")
    
    rsf_data_types[[2]] <- c("date")
    rsf_data_types[[3]] <- c("logical")
    
    rsf_data_types[[4]] <- c("text") #text because set to data_value,data_unit character concatenation
    
    #check_types <- which(sapply(rsf_data_types,function(x,dtypes) any(x %in% dtypes),dtypes=unique(pfcbl_indicators$data_type)))
    #rsf_data_types <- rsf_data_types[check_types]
    #i<-1
    #i<-4
    for (i in 1:length(rsf_data_types)) {
      
      current_data_type <- rsf_data_types[[i]]
      if (!any(current_data_type %in% pfcbl_indicators$data_type)) next;
      
      type_rsf_data <- rsf_data[data_type %in% current_data_type]
      if (empty(type_rsf_data)) next;
      
      #Set all the data to the current typed value
      {
        if (any(current_data_type %in% c("number",
                                         "percent",
                                         "currency_ratio",
                                         "currency"))) {

          set(type_rsf_data,i=NULL,j="data_value",value=as.numeric(type_rsf_data$data_value))
          
        } else if (any(current_data_type %in% "logical")) {
          set(type_rsf_data,i=NULL,j="data_value",value=as.logical(type_rsf_data$data_value))
          
        } else if (any(current_data_type %in% "date")) {
          set(type_rsf_data,i=NULL,j="data_value",value=as.Date(type_rsf_data$data_value)) #nope...as.Date to permit formula and check calculations
          
        } else if (any(current_data_type %in% c("text"))) {
          #text does not require anything
          #and currency,currency_ratio were set to text along with its currency unit in data query bloc
          NULL;

        } else {
          stop(paste0("Unrecognized data_type: ",current_data_type))
        }
      }
      
      type_rsf_data_indicator_ids <- type_rsf_data[,unique(indicator_id)]
      #current_indicator_variables <- query_indicators[indicator_id %in% type_rsf_data_indicator_ids]
      
      current_indicators <- query_indicators[indicator_id %in% type_rsf_data_indicator_ids]
      if (empty(current_indicators)) next;
      
      current_indicator_variables <- unique(current_indicators$indicator_variable)
      
      #current_type_data_classes <- type_rsf_data[,unique(data_class)]
      #current_indicator_variables <- data.table(indicator_id=current_indicator_variables,variable_group=names(current_indicator_variables))
      #current_indicator_variable_groups <- current_indicator_variables[,unique(variable_group)]
      #current_variable <- current_indicator_variables[[1]]
      #current_variable <- "sum.previous.unit"
      #current_variable <- "current.reporteddate"
      for (current_variable in current_indicator_variables) {
        
        
        # current_indicator_ids <- unique(current_indicator_variables[variable_group==current_variable_group])
        current_indicators_for_current_variable <- unique(current_indicators[indicator_variable==current_variable,.(indicator_id,pfcbl_category)])
        current_rsf_data <- type_rsf_data[current_indicators[indicator_variable==current_variable,.(indicator_id)],
                                          on=.(indicator_id),
                                          nomatch=NULL]
        
      
        
        #current_rsf_entities_and_indicators <- unique(current_rsf_data[,.(rsf_pfcbl_id,indicator_name,reporting_current_date)])
        
        atts_data <- NULL
        #create data attributes and join onto family
        {
          {
            if (current_variable=="current") {
              atts_data <- current_rsf_data[data_class=="current",
                                            .(current=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="current.changed") {
              atts_data <- current_rsf_data[data_class=="current",
                                            .(current.changed=data_value_changed),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="current.updated") {
              atts_data <- current_rsf_data[data_class=="current",
                                            .(current.updated=data_value_updated),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="current.reporteddate") { #reportEDdate
              atts_data <- current_rsf_data[data_class=="current",
                                            .(current.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="current.unit") {
              atts_data <- current_rsf_data[data_class=="current",
                                            .(current.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
    
            } else if (current_variable=="current.id") {  #obsolete
              atts_data <- current_rsf_data[data_class=="current",
                                            .(current.id=data_id),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="current.reportnumber") {
              #special data_class
              atts_data <- current_rsf_data[data_class=="current",
                                            .(current.reportnumber=reportnumber),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="previous") {
              atts_data <- current_rsf_data[data_class=="previous",
                                            .(previous=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="previous.unit") { 
             atts_data <- current_rsf_data[data_class=="previous",
                                           .(previous.unit=data_unit),
                                           by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="previous.reporteddate") {
              atts_data <- current_rsf_data[data_class=="previous",
                                            .(previous.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="min.current") {
              atts_data <- current_rsf_data[data_class=="min.current",
                                            .(min.current=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="issuances.prior") {
              atts_data <- current_rsf_data[data_class=="issuances.prior",
                                            .(issuances.prior=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="issuances.prior.unit") {
              atts_data <- current_rsf_data[data_class=="issuances.prior",
                                            .(issuances.prior.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="issuances.prior.reporteddate") {
              atts_data <- current_rsf_data[data_class=="issuances.prior",
                                            .(issuances.prior.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="issuances.primary") {
              atts_data <- current_rsf_data[data_class=="issuances.primary",
                                            .(issuances.primary=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="issuances.primary.unit") {
              atts_data <- current_rsf_data[data_class=="issuances.primary",
                                            .(issuances.primary.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="issuances.primary.reporteddate") {
              atts_data <- current_rsf_data[data_class=="issuances.primary",
                                            .(issuances.primary.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="min.current.unit") {
              atts_data <- current_rsf_data[data_class=="min.current",
                                            .(min.current.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="min.current.reporteddate") {
              atts_data <- current_rsf_data[data_class=="min.current",
                                            .(min.current.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            } else if (current_variable=="max.current") {
              atts_data <- current_rsf_data[data_class=="max.current",
                                            .(max.current=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="max.current.unit") {
              atts_data <- current_rsf_data[data_class=="max.current",
                                            .(max.current.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="max.current.reporteddate") {
              atts_data <- current_rsf_data[data_class=="max.current",
                                            .(max.current.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            } else if (current_variable=="sum.current") {
              atts_data <- current_rsf_data[data_class=="sum.current",
                                            .(sum.current=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="sum.current.unit") {
              atts_data <- current_rsf_data[data_class=="sum.current",
                                            .(sum.current.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="sum.current.reporteddate") {
              atts_data <- current_rsf_data[data_class=="sum.current",
                                            .(sum.current.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            } else if (current_variable=="min.previous") {
              atts_data <- current_rsf_data[data_class=="min.previous",
                                            .(min.previous=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="min.previous.unit") {
              atts_data <- current_rsf_data[data_class=="min.previous",
                                            .(min.previous.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="min.previous.reporteddate") {
              atts_data <- current_rsf_data[data_class=="min.previous",
                                            .(min.previous.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            } else if (current_variable=="max.previous") {
              atts_data <- current_rsf_data[data_class=="max.previous",
                                            .(max.previous=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="max.previous.unit") {
              atts_data <- current_rsf_data[data_class=="max.previous",
                                            .(max.previous.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="max.previous.reporteddate") {
              atts_data <- current_rsf_data[data_class=="max.previous",
                                            .(max.previous.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            } else if (current_variable=="sum.previous") {
              atts_data <- current_rsf_data[data_class=="sum.previous",
                                            .(sum.previous=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="sum.previous.unit") {
              atts_data <- current_rsf_data[data_class=="sum.previous",
                                            .(sum.previous.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="sum.previous.reporteddate") {
              atts_data <- current_rsf_data[data_class=="sum.previous",
                                            .(sum.previous.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            } else if (current_variable=="first") {
              atts_data <- current_rsf_data[data_class=="first",
                                            .(first=data_value),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="first.unit") { 
              atts_data <- current_rsf_data[data_class=="first",
                                            .(first.unit=data_unit),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="first.reporteddate") {
              atts_data <- current_rsf_data[data_class=="first",
                                            .(first.reporteddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            
           
            # } else if (current_variable=="issuances.current") {
            #   atts_data <- current_rsf_data[data_class=="issuances.current",
            #                                 .(issuances.current=data_value),
            #                                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            #   
            # } else if (current_variable=="issuances.current.unit") {
            #   atts_data <- current_rsf_data[data_class=="issuances.current",
            #                                 .(issuances.current.unit=data_unit),
            #                                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            #   
            # } else if (current_variable=="issuances.current.reporteddate") {
            #   atts_data <- current_rsf_data[data_class=="issuances.current",
            #                                 .(issuances.current.reporteddate=data_asof_date),
            #                                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            #   
            # } else if (current_variable=="issuances.previous") {
            #   atts_data <- current_rsf_data[data_class=="issuances.previous",
            #                                 .(issuances.previous=data_value),
            #                                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            #   
            # } else if (current_variable=="issuances.previous.unit") {
            #   atts_data <- current_rsf_data[data_class=="issuances.previous",
            #                                 .(issuances.previous.unit=data_unit),
            #                                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            #   
            # } else if (current_variable=="issuances.previous.reporteddate") {
            #   atts_data <- current_rsf_data[data_class=="issuances.previous",
            #                                 .(issuances.previous.reporteddate=data_asof_date),
            #                                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            #   
            } else if (current_variable=="all") {
              
              atts_data <- current_rsf_data[data_class=="all"]
              setnames(atts_data,
                       old=c("data_value",
                             "data_unit",
                             "data_asof_date",
                             "data_value_changed",
                             "data_value_updated",
                             "reportnumber"),
                       new=c("timeseries",
                             "timeseries.unit",
                             "timeseries.reporteddate",
                             "timeseries.changed",
                             "timeseries.updated",
                             "timeseries.reportnumber"))
              
              #atts_data[,currentdate:=reporting_current_date]
              atts_data <- atts_data[data_class=="all",
                                     .(all=list(.SD)),
                                     .SDcols=c("indicator_name",
                                               "reporting_current_date",
                                               "timeseries",
                                               "timeseries.unit",
                                               "timeseries.reporteddate",
                                               "timeseries.changed",
                                               "timeseries.updated",
                                               "timeseries.reportnumber"),
                                     by=.(reporting_current_date,
                                          rsf_pfcbl_id,
                                          indicator_name)]
              
            
            } else if (current_variable=="conflicts") {
              
              atts_data <- current_rsf_data[data_class=="conflicts"]
              setnames(atts_data,
                       old=c("data_value",
                             "data_unit",
                             "data_asof_date",
                             "data_value_changed",
                             "data_value_updated",
                             "reportnumber"),
                       new=c("timeseries",
                             "timeseries.unit",
                             "timeseries.reporteddate",
                             "timeseries.changed",
                             "timeseries.updated",
                             "timeseries.reportnumber"))
              
              atts_data <- atts_data[data_class=="conflicts",
                                     .(conflicts=list(.SD)),
                                     .SDcols=c("indicator_name",
                                               "reporting_current_date",
                                               "timeseries",
                                               "timeseries.unit",
                                               "timeseries.reporteddate",
                                               "timeseries.changed",
                                               "timeseries.updated",
                                               "timeseries.reportnumber"),
                                     by=.(reporting_current_date,
                                          rsf_pfcbl_id,
                                          indicator_name)]
              
            
            } else if (current_variable=="info.computationdate") {
              atts_data <- current_rsf_data[data_class=="info.computationdate",
                                            .(info.computationdate=reporting_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="info.createddate") {
              atts_data <- current_rsf_data[data_class=="info.createddate",
                                            .(info.createddate=data_asof_date),
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            # } else if (current_variable=="info.status") {
            #   atts_data <- current_rsf_data[data_class=="info.status",
            #                                 .(info.status=data_unit), #using data unit to carry value in query above, as if indicator data type is 
            #                                                            #numeric, date, etc then casting the text value will throw errors
            #                                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            #   
            } else if (current_variable=="info.name") {
              atts_data <- current_rsf_data[data_class=="info.name",
                                            .(info.name=data_unit), #using data unit to carry value in query above, as if indicator data type is 
                                                                    #numeric, date, etc then casting the text value will throw errors
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="info.id") {
              atts_data <- current_rsf_data[data_class=="info.id",
                                            .(info.id=data_unit), #using data unit to carry value in query above, as if indicator data type is 
                                            #numeric, date, etc then casting the text value will throw errors
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="info.tranche") {
              atts_data <- current_rsf_data[data_class=="info.tranche",
                                            .(info.tranche=data_unit), #using data unit to carry value in query above, as if indicator data type is 
                                            #numeric, date, etc then casting the text value will throw errors
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else if (current_variable=="info.rank") {
              atts_data <- current_rsf_data[data_class=="info.rank",
                                            .(info.rank=data_unit), #using data unit to carry value in query above, as if indicator data type is 
                                            #numeric, date, etc then casting the text value will throw errors
                                            by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
              
            } else {
              warning(paste0("Invalid variable attribute: ",current_variable))
              next;
            }
          }
          
          
          if (!all(nrow(atts_data)==nrow(unique(atts_data[,.(reporting_current_date,rsf_pfcbl_id,indicator_name)])))) {
            atts_data[,n:=.N,
                 by=.(reporting_current_date,rsf_pfcbl_id,indicator_name)]
            print(atts_data[n>1])
            stop(paste0("dim(atts_data) != dim(unique(atts_data)) for ",current_variable," for ",paste0(current_data_type,collapse=" & ")))
          }
          
          if (empty(atts_data)) next;
          
          # atts_data <- atts_data[pfcbl_family_long[current_rsf_entities_and_indicators,
          #                                          .(family_id,
          #                                            reporting_current_date,
          #                                            indicator_name),
          #                                          by=.EACHI,
          #                                          on=.(rsf_pfcbl_id)],
          #                        on=.(reporting_current_date,rsf_pfcbl_id,indicator_name)] #[,mget(atts_names)]
          
          atts_data <- tryCatch({
                        # dcast.data.table(atts_data,
                        #                 family_id + reporting_current_date ~ paste0(indicator_name,".",current_variable),
                        #                 value.var=c(current_variable),
                        #                 fun.aggregate = NULL) 
            
            dcast.data.table(atts_data,
                             rsf_pfcbl_id + reporting_current_date ~ paste0(indicator_name,".",current_variable),
                             value.var=c(current_variable),
                             fun.aggregate = NULL) 
            
            # dcast.data.table(atts_data,
            #                  family_id + reporting_current_date ~ paste0(indicator_name,".",current_variable),
            #                  value.var=c(current_variable),
            #                  fun.aggregate = list) 
                       },
                       warning = function(w) { 
                         stop(paste0("dcast.data.table failed match equal dimensions: ",conditionMessage(w))) 
                         NULL
                       },
                       error = function(e) { 
                         stop(paste0("dcast.data.table failed match equal dimensions: ",conditionMessage(e))) 
                         NULL
                       },
                       message = function(m) { 
                         
                         stop(paste0("db_program_get_data() dcast.data.table failed match equal dimensions: ",conditionMessage(m))) 
                       })
          
          #atts_names <- grep(paste0("^.*\\.",current_variable,"$"),names(atts_data),value = T)
          atts_names <- names(atts_data)[-which(names(atts_data) %in% c("rsf_pfcbl_id","reporting_current_date"))]
          atts_categories <- unique(current_indicators_for_current_variable$pfcbl_category)
          atts_categories <- atts_categories[order(match(atts_categories,c("global","program","facility","client","borrower","loan")))]
          
          for (category in atts_categories) {
            
            cat_atts_name <- atts_names[grepl(paste0("^sys_",category,"_|^",category,"_"),atts_names)]
            if (length(cat_atts_name)==0) next; #this means that the category is requesting parameters that aren't present in this loop iteration.
            setnames(pfcbl_family,
                     old=paste0("rsf_",category,"_id"),
                     new="rsf_pfcbl_id")
            
            pfcbl_family[atts_data,
                         (cat_atts_name):=mget(paste0("i.",cat_atts_name)),
                         on=.(rsf_pfcbl_id,
                              reporting_current_date)]
            
            setnames(pfcbl_family,
                     old="rsf_pfcbl_id",
                     new=paste0("rsf_",category,"_id"))
            cat_atts_name <- NULL
          }
          
          atts_data <- NULL
          atts_names <- NULL
        }
        
        current_indicators_for_current_variable <- NULL
        current_rsf_data <- NULL
      }  

      type_rsf_data_indicator_ids <- NULL
      current_indicators <- NULL
      current_indicator_variables <- NULL
      #current_rsf_entities_and_indicators <- NULL
      #current_indicator_variable_groups <- NULL
      type_rsf_data <- NULL
      
    }
    
  }

  missing_cols <- query_indicators[!indicator_name_variable %in% names(pfcbl_family)]
  if (!empty(missing_cols)) {
    missing_cols[,
                 variable_action:=gsub("^.*\\.([a-z]+)$","\\1",indicator_variable)]
    
    missing_cols[,
                 data_value:=fcase(variable_action=="unit",data_unit,
                                   variable_action %in% "computationdate",as.character(reporting_current_date),
                                   variable_action %in% c("updated","changed"),"FALSE",
                                   variable_action %in% "reportnumber","0",
                                   default=as.character(NA))]
    
    
    #done individually as a lot of nuance between data type and variable action.
    #and mostly missing cols are few to none.  So probably? not much efficiency in doing by group
    for (i in 1:nrow(missing_cols)) {
      
      missing <- missing_cols[i]

      #actualy data type actions
      if (missing$variable_action %in% c("current",
                                         "previous",
                                         "first",
                                         "all",
                                         "conflicts",
                                         "primary",
                                         "prior")) {
        if (missing$data_type %in% c("number","percent","currency_ratio","currency")) {
          missing[,data_value:=as.numeric(data_value)]
        } else if (missing$data_type %in% "logical") {
          missing[,data_value:=as.logical(data_value)]
        } else if (missing$data_type %in% "date") {
          missing[,data_value:=as.Date(data_value)]
        } else if (missing$data_type %in% "text") {
          NULL;
        }
        
        if (missing$variable_action %in% c("all","conflicts")) {
          missing[,data_value:=list(data.table(indicator_name=missing$indicator_name,
                                               reporting_current_date=reporting_current_date,
                                               timeseries=missing$data_value,
                                               timeseries.unit=missing$data_unit,
                                               timeseries.reporteddate=as.Date(NA),
                                               timeseries.changed=FALSE,
                                               timeseries.updated=FALSE,
                                               timeseries.reportnumber=0))]
        }
      
      } else if (missing$variable_action %in% c("computationdate","reporteddate","createddate")) {
        missing[,data_value:=as.Date(data_value)]
      } else if (missing$variable_action %in% c("updated","changed")) {
        missing[,data_value:=as.logical(data_value)]
      } else if (missing$variable_action %in% c("unit","name","status")) {
        missing[,data_value:=as.character(data_value)]
      } else if (missing$variable_action %in% "reportnumber") {
        missing[,data_value:=as.numeric(data_value)]
      } else {
        stop(paste0("Unrecognized action: ",missing$variable_action,": ",paste0(paste0(names(missing),"=",missing),collapse=", ")))
      }
      
      set(pfcbl_family,
          i=NULL,
          j=missing$indicator_name_variable,
          value=rep(missing$data_value,nrow(pfcbl_family)))
    }
  }

  rsf_data <- NULL
 
  #removed this -- nobody ever sees it -- why bother formatting its column order?
  # #Simplify columns and grab-back pfcbl_ids
  # {
  #   #todo: move to separate funcion
  #   rsf_colranks <- function(cols) {
  #     ranks <- rep(4,length(cols))
  #     ranks[grepl("^reporting",cols)]  <- 1
  #     ranks[grepl("^rsf",cols)]        <- 3
  #     ranks[grepl("^rsf_pfcbl",cols)]  <- 2
  #     ranks[grepl("^sys",cols)]        <- 4
  #     
  #     g <- grepl("^(rsf_|sys_|.*\\.)?global",cols) | grepl("^global\\..*$",cols)
  #     p <- grepl("^(rsf_|sys_|.*\\.)?program",cols) | grepl("^program\\..*$",cols)
  #     f <- grepl("^(rsf_|sys_|.*\\.)?facility",cols) | grepl("^facility\\..*$",cols)
  #     c <- grepl("^(rsf_|sys_|.*\\.)?client",cols) | grepl("^client\\..*$",cols)
  #     b <- grepl("^(rsf_|sys_|.*\\.)?borrower",cols) | grepl("^borrower\\..*$",cols)
  #     l <- grepl("^(rsf_|sys_|.*\\.)?loan",cols) | grepl("^loan\\..*$",cols)
  #     
  #     ranks[g] <- ranks[g] + 0.0
  #     ranks[p] <- ranks[p] + 0.1
  #     ranks[f] <- ranks[f] + 0.2
  #     ranks[c] <- ranks[c] + 0.3
  #     ranks[b] <- ranks[b] + 0.4
  #     ranks[l] <- ranks[l] + 0.5
  #     
  #     return (ranks)
  #   }
  #   
  #   cnames <- names(pfcbl_family)
  #   setcolorder(pfcbl_family,order(rsf_colranks(cnames),cnames))
  # }
  
  pfcbl_family[,
               CALCULATION_DATE:=reporting_current_date]
  
  debugtime("db_program_get_data","Done!",format(Sys.time()-t1))
  
  return (pfcbl_family)
}
