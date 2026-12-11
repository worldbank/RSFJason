do_pendingNotice_finalization <- function(schedulePool,
                                          scheduleCalcEnv) {
  
  dt_to_html <- function(dt) {
    
    header <- htmltools::tags$tr(
      lapply(names(dt), function(x) htmltools::tags$th(htmltools::HTML(x),
                                                       valign="top",
                                                       style="background-color:gainsboro;padding-left:5px;padding-right:5px;"))
    )
    
    rows <- lapply(seq_len(nrow(dt)), function(i) {
      htmltools::tags$tr(
        lapply(dt[i], function(x) {
          htmltools::tags$td(HTML(ifelse(is.na(x), "", as.character(x))),
                             valign="top")
        })
      )
    })
    
    table <- htmltools::tags$table(
      cellpadding="5",
      style = "border-collapse:collapse;font-family:Arial;font-size:12px;",
      header,
      rows
    )
    
    as.character(table)
  }
  
  notices <- dbGetQuery(schedulePool,"
    select 
      ric.import_rsf_pfcbl_id,
      rie.event_id,
      ric.file_name,
      ric.import_id,
      ric.reporting_asof_date,
      ric.finalized_by_user_id,
      vai.users_login as finalized_by_users_login,
      vai.users_name as finalized_by_users_name,
      array_to_string(array_remove(ric.contact_emails,vai.users_login),'; ') as copy_contact_emails,
      rie.event_metadata,
      rie.event_time,
      ric.finalized_time,
      ric.pfcbl_name
    from p_rsf.view_reporting_imports_contacts ric
    inner join p_rsf.reporting_import_events rie on rie.for_import_id = ric.import_id
    inner join p_rsf.reporting_event_types ret on ret.event_type_id = rie.event_type_id
    inner join p_rsf.view_account_info vai on vai.account_id = ric.finalized_by_user_id
    where rie.is_pending is true
      and ret.event_name = 'client_reporting_finalization_notification'
      and ric.is_finalized is true
    order by event_time desc")
  
  setDT(notices)
  for (n in seq_len(nrow(notices))) {
    notice <- notices[n]
    
    billing_indicators <- dbGetQuery(schedulePool,"
      select 
      rsi.indicator_id,
      rsi.formula_id,
      ind.indicator_name,
      vil.label,
      ind.classification,
      ind.indicator_sys_category,
      isc.class
      
      from p_rsf.rsf_setup_indicators rsi
      inner join p_rsf.indicators ind on ind.indicator_id = rsi.indicator_id
      inner join p_rsf.indicator_classifications indc on indc.classification = ind.classification
      inner join p_rsf.indicator_sys_categories isc on isc.indicator_sys_category = ind.indicator_sys_category
      inner join p_rsf.view_indicator_labels vil on vil.indicator_id = ind.indicator_id
                                                and vil.is_primary is true
                                                and vil.label_key = 'EN'
      where rsi.rsf_pfcbl_id = $1::int
        and rsi.is_subscribed is true
        and (ind.classification in ('billing') or isc.class in ('fees','losses'))
        and ind.data_category = 'client'  
        and ind.indicator_sys_category is not null
      order by 
      isc.class = 'fees' desc,
      isc.class = 'losses' desc,
      isc.indicator_sys_category ~ 'qtr' desc,
      isc.indicator_sys_category ~* 'ifc' asc,
      isc.indicator_sys_category ~ 'default' desc,
      isc.indicator_sys_category ~ 'recover' desc,
      isc.indicator_sys_category ~ 'net' desc,
      ind.indicator_sys_category ~ 'adj|total' asc,
      ind.indicator_sys_category ~ 'guarantee' desc,
      ind.indicator_sys_category ~ 'portfolio' desc,
      ind.indicator_sys_category ~ 'commitment' desc,
      ind.indicator_sys_category ~ 'front' desc,
      ind.indicator_sys_category ~ 'waiver' desc,
      
      ind.indicator_sys_category ~ 'adj' desc,
      ind.indicator_sys_category ~ 'guarantee' desc,
      
      ind.indicator_sys_category ~ 'total' desc",
                             params=list(notice$import_rsf_pfcbl_id))
    setDT(billing_indicators)
    
    billing_data <- NULL
    billing_date <- notice$reporting_asof_date
    reporting_flags <- NULL
    {
      #Last 4 quarters of data, if available
      for (i in 1:4) {
        data <- db_data_get_current(pool=schedulePool,
                                    for_program_id=NA,
                                    rsf_pf_ids=notice$import_rsf_pfcbl_id, 
                                    indicator_ids=billing_indicators$indicator_id,
                                    reporting_current_date=billing_date,
                                    include.sys_name=F,
                                    include.flags=c("active","resolved"),
                                    fx_currency=NA,
                                    #fx_force_global=FALSE,
                                    #fx_reported_date=FALSE,
                                    #fx_concatenate_LCU=TRUE, #Put date unit into same colummn (or not)
                                    #retry=0,
                                    CALCULATIONS_ENVIRONMENT=scheduleCalcEnv,
                                    notice=NULL)
        
        data_flags <- dbGetQuery(schedulePool,"
          select * 
          from p_rsf.view_reporting_imports_data_checks_current_active cca 
          where cca.import_rsf_pfcbl_id = $1::int
            and cca.check_asof_date = $2::date",
          params=list(notice$import_rsf_pfcbl_id,
                      billing_date))
        
        reporting_flags <- rbindlist(list(reporting_flags,
                                          data_flags))
        
        if (!empty(data)) {
          
          #data$data_asof_date returns LATEST reporting_asof_date(s) in this function
          #function pre-exists implementation of "data_asof_date" to track monthly snapshots
          #resulting in name confusion; does not return latest "data_asof_date"
          #and 
          #data$current_asof_date returns the parameter input value supplied to "reporting_current_date"
          #including if it is any arbitrary date.
          billing_date <- lubridate::floor_date(billing_date,"quarter")-1 #previous quarter
          billing_data <- rbindlist(list(billing_data,
                                         data))        
        } else {
          break;
        }
      }
      
      reporting_flags[,`:=`(import_id=NULL,
                            rsf_program_id=NULL)]
      
      reporting_flags <- melt.data.table(reporting_flags,
                                         id.vars=c("import_rsf_pfcbl_id","check_asof_date"),
                                         variable.name = "check_label",
                                         value.name="check_count")
      reporting_flags[,check_count:=suppressWarnings(as.numeric(check_count))]
      reporting_flags[is.na(check_count),check_count:=0]
      reporting_flags <- reporting_flags[check_count > 0]
      reporting_flags[,
                      status:=gsub("^.*_([a-z]+)$","\\1",check_label)]
      reporting_flags[,
                     class_rank:=fcase(grepl("critical",check_label),4,
                                       grepl("error",check_label),3,
                                       grepl("warning",check_label),2,
                                       grepl("info",check_label),1,
                                       default=0)]
      
      reporting_flags <- reporting_flags[class_rank > 0] #means it was grepped from the total/aggregate column
      #reporting_flags[,check_label:=NULL]
      reporting_flags <- reporting_flags[,
                      .(check_count=sum(check_count),
                        class_rank=max(class_rank)),
                      by=.(import_rsf_pfcbl_id,
                           check_asof_date,
                           status)][order(import_rsf_pfcbl_id,check_asof_date,status)]
      
      billing_data <- billing_data[,
                                   .(row_id=1:.N,
                                     rsf_pfcbl_id,
                                     pfcbl_category,
                                     pfcbl_rank,
                                     indicator_id,
                                     reporting_asof_date=current_asof_date,
  #                                   reporting_asof_date=data_asof_date, #last-updated reporting_asof_date relative to reporting_current_date
                                     data_value,
                                      data_unit,
  #data_value=current_value, #data_value, #we want actual not FX, despite that FX isn't requested, just query actual
                                     #data_unit=current_unit, #data_unit,
                                     data_value_updated,
                                     is_reported=TRUE,
                                     flags)]
    
      billing_flags <- billing_data[,
                                    unlist(flags,recursive=F),
                                    by=.(row_id)]
      
      billing_data[,flags:=NULL]
      
      billing_flags[,check_class_rank:=fcase(check_class=="critical",4,
                                             check_class=="error",3,
                                             check_class=="warning",2,
                                             check_class=="info",1,
                                             default=0)]
      
      billing_flags_data <- billing_flags[!is.na(data_check_value) | !is.na(data_check_unit),
                                          .(row_id,
                                            data_check_value,
                                            data_check_unit)]
      
      #billing_flags <- billing_flags[is.na(data_check_value) & is.na(data_check_unit)]
      
      billing_data <- rbindlist(list(billing_data,
                                     billing_data[billing_flags_data,
                   .(row_id=as.numeric(NA),
                     rsf_pfcbl_id,
                     pfcbl_category,
                     pfcbl_rank,
                     indicator_id,
                     reporting_asof_date,
                     #data_asof_date,
                     data_value=i.data_check_value, 
                     data_unit=i.data_check_unit,
                     data_value_updated,
                     is_reported=FALSE),
                   on=.(row_id),
                   nomatch=NULL]))
      
      billing_data[,data_value:=suppressWarnings(as.numeric(data_value))]
      billing_data[is.na(data_value),
                   data_value:=0]
      billing_data[,
                   data_value:=format(round(data_value,2),big.mark=",")]
      
      billing_flags <- billing_flags[,
        .(check_total=.N * (all(check_status=="resolved")*-1),
          total_rank = max(check_class_rank),
          check_discussion=paste0(na.omit(c(check_status_comment,check_reporting_comment)),collapse=" \n")),
        by=.(row_id)]
      
      billing_data[,
                   `:=`(check_total=0,
                        total_rank=0,
                        check_discussion="")]
      
      billing_data[billing_flags,
                   `:=`(check_total=i.check_total,
                        total_rank=i.total_rank,
                        check_discussion=fifelse(is.na(i.check_discussion),"",i.check_discussion)),
                   on=.(row_id)]
    }
    
    html_data <- billing_data[,
       .(rsf_pfcbl_id,
         indicator_id,
         reporting_asof_date,
         data_value_unit=paste0(data_value," ",data_unit),
         view_rank=as.numeric(!is_reported),
         is_updated=data_value_updated,
         check_total,
         total_rank,
         check_discussion)]
    
    
    
    html_data[is_updated==TRUE & view_rank==0,
              data_value_unit:=paste0("<b>",data_value_unit,"</b>")]

    html_data[view_rank==1,
              data_value_unit:=paste0("<span style='color:firebrick;'>",data_value_unit,"</span>")]
    
    html_data[,
              data_value_unit:=paste0("<div style='text-align:right;'>",data_value_unit,"</div>")]

    html_data[,data_value_unit:=paste0("<span style='white-space:nowrap;'>",
                                       data_value_unit,
                                       "</span>")]
    
    html_data <- rbindlist(list(html_data[,.(rsf_pfcbl_id,
                                             indicator_id,
                                             reporting_asof_date,
                                             data_value_unit,
                                             view_rank)],
                                html_data[!is.na(check_discussion) & nchar(check_discussion)>0,
                                          .(rsf_pfcbl_id,
                                            indicator_id,
                                            reporting_asof_date,
                                            data_value_unit=check_discussion,
                                            view_rank=2)],
                                reporting_flags[,
                                                .(rsf_pfcbl_id=import_rsf_pfcbl_id,
                                                  indicator_id=as.numeric(NA),
                                                  reporting_asof_date=check_asof_date,
                                                  data_value_unit=fcase(class_rank>=4,paste0("[<span style='color:firebrick;'>",check_count,"</span>]"),
                                                                        class_rank==3,paste0("[<span style='color:red;'>",check_count,"</span>]"),
                                                                        class_rank==2,paste0("[<span style='color:orange;'>",check_count,"</span>]"),
                                                                        class_rank==1,paste0("[<span style='color:blue;'>",check_count,"</span>]")),
                                                  view_rank=fifelse(status=="active",4,5))]))
    

    html_data[,reporting_asof_date:=paste0("<span style='white-space:nowrap;font-weight:bold;'>",
                                          format_asof_date_label(reporting_asof_date,add_month = T),
                                           "</span>")]
    
    html_data[view_rank==2,
              data_value_unit:=paste0("<span style='font-size:9px;'>",data_value_unit,"</span>")]
    
    html_data[view_rank %in% c(4,5),
              data_value_unit:=paste0("<div style='text-align:center;'>",data_value_unit,"</div>")]
    
    html_data <- dcast.data.table(html_data,
       rsf_pfcbl_id + indicator_id + view_rank ~ reporting_asof_date,
       value.var="data_value_unit")

    for(col in setdiff(names(html_data),c("rsf_pfcbl_id","indicator_id","view_rank"))) {
      blanks <- which(html_data$view_rank %in% c(4,5) & is.na(html_data[[col]]))
      if (length(blanks)) {
        set(html_data,
            i=blanks,
            j=col,
            value=paste0("<div style='text-align:center;'> - </div>"))
      }
    }
      
    html_data <- html_data[order(match(indicator_id,billing_indicators$indicator_id),view_rank)]
    
    insert_at <- which.min(match(html_data$indicator_id,billing_indicators[class=="losses",indicator_id]))
    if (length(insert_at)) {
      html_data <- rbindlist(list(html_data[seq_len(insert_at-1)],
                                  html_data[0][1],
                                  html_data[seq.int(insert_at,nrow(html_data))]))
      html_data[insert_at,
                view_rank:=3]
    }
    
    insert_at <- which.min(match(html_data$view_rank,c(4,5)))
    if (length(insert_at)) {
      html_data <- rbindlist(list(html_data[seq_len(insert_at-1)],
                                  html_data[0][1],
                                  html_data[seq.int(insert_at,nrow(html_data))]))
      html_data[insert_at,
                view_rank:=6]
    }
        
    html_data[billing_indicators,
              label:=i.label,
              on=.(indicator_id)]
    
    html_data[view_rank==3,
              label:="Defaults & Losses"]

    html_data[view_rank==6,
              label:="Template & Reporting Flags"]
    
    id_cols <- c("rsf_pfcbl_id", "label", "view_rank")
    setcolorder(html_data, 
                neworder=c(id_cols,
                           sort(setdiff(names(html_data), id_cols), decreasing = T)))
    html_data[,
              `:=`(rsf_pfcbl_id=NULL,
                   indicator_id=NULL)]
    
    html_data[,
              `:=`(label=fifelse((1:.N)>1,"",label),
                   `#`=fifelse((1:.N)>1,"",as.character(.GRP))),
              by=.(label)]

    html_data[,label:=paste0("<span style='white-space:nowrap;font-weight:bold;'>",label,"</span>")]
    
    html_data[view_rank %in% c(3,6),
              `:=`(label=paste0("<div style='text-align:center;color:gray;padding-top:10px;'>",label,"</div>"),
                   `#`="")]

    html_data[view_rank==4,
              `:=`(label="Acknowledged",
                   `#`="")]
    html_data[view_rank==5,
              `:=`(label="Unacknowledged",
                   `#`="")]
                        
    html_data[,view_rank:=fcase(view_rank==0,"Actual",
                                view_rank==1,"[Expected]",
                                view_rank==2,"Comments",
                                view_rank==4,"Issues",
                                view_rank==5,"Problems",
                                default="")]
    setcolorder(html_data,
                neworder="#")
    
    setnames(html_data,
             old=c("label","view_rank"),
             new=c(" ","  "))
    
    
    
    
    #x<-dt_to_html(html_data)
    htmltools::html_print(HTML(dt_to_html(html_data)))
    
    View(x)
    message(paste0("Finalization notice: ",notice$finalized_by_users_name," ",notice$pfcbl_name))
  }
}