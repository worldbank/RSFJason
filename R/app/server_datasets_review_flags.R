

INDICATOR_FLAGS_SELECTED_EVALUATION_IDS <- reactiveVal(c())
INDICATOR_FLAGS_SELECTED_SYS_FLAG_STATUS_VIEW <- reactiveVal("regular")


SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS <- eventReactive(c(IMPORT_FLAGS_SELECTED_SUMMARY(),
                                                                          input$action_indicator_flags_review), {

 selected_indicator_flag_id <- as.character(input$action_indicator_flags_review)
 indicator_flags <- IMPORT_FLAGS_SELECTED_SUMMARY()
 
 if (!isTruthy(selected_indicator_flag_id)) return (NULL)
 if (!isTruthy(indicator_flags)) return (NULL)
 if (!selected_indicator_flag_id %in% indicator_flags$indicator_flag_id) return(NULL)
 
 #IMPORT_FLAGS_SELECTED has all the underlying flag data.  Whereas IMPORT_FLAGS_SELECTED_SUMMARY has reflects what remains after menu selections to focus on indicator names, titles, summary info
 indicator_flags <- IMPORT_FLAGS_SELECTED()[indicator_flag_id==selected_indicator_flag_id]
 
 #this should be in order of rank
 setorder(indicator_flags,
          rsf_pfcbl_id)
 
 return (indicator_flags)

},ignoreNULL=FALSE)

#This is to avoid downloading potentially a lot of text data for entity names, check comments and status messages in IMPORT_FLAGS_SELECTED()
SERVER_DATASETS_REVIEW_FLAGS_db_EVALUATION_DETAILS <- function(evaluation_ids) {
  
  t1 <- Sys.time()
  
  #evaluation_ids <- paste0(unique(evaluation_ids),collapse=",")
  flag_evaluations <- DBPOOL %>% dbGetQuery("select 
    rdc.evaluation_id,
    rdc.rsf_pfcbl_id,
    rdc.indicator_id,
    rdc.indicator_check_id,
    rdc.check_asof_date,
    rdc.check_formula_id,
    rdc.check_status,
    nullif(rdc.check_status_comment,'') as check_status_comment,
    nullif(rdc.check_reporting_comment,'') as check_reporting_comment,
    rdc.check_message,
    rdc.check_status_user_id,
    vai.users_name as check_status_users_name,
    nids.rsf_full_name as entity_name,
    nids.pfcbl_name,
    
    rdc.check_status is not distinct from 'active' AND
    (rdc.check_status_comment is NULL 
     or 
     scc.config_time is not distinct from rdc.status_time
    )::bool as is_new_status,
    comments.last_loan_comment
        
    from p_rsf.rsf_data_checks rdc
    inner join p_rsf.view_current_entity_names_and_ids nids on nids.rsf_pfcbl_id = rdc.rsf_pfcbl_id
    left join p_rsf.rsf_setup_checks_config scc on scc.config_id = rdc.config_id
    left join p_rsf.view_account_info vai on vai.account_id = rdc.check_status_user_id
    left join p_rsf.indicators ind on ind.data_category = nids.pfcbl_category
                                  and ind.indicator_sys_category = 'entity_comments'
    left join lateral (select
                       '[' || UPPER(TO_CHAR(cd.reporting_asof_date, 'MonYYYY')) || ' QR \"other comments\"] ' || cd.data_value as last_loan_comment
                       from p_rsf.rsf_data_current cd
                       where cd.rsf_pfcbl_id = rdc.rsf_pfcbl_id
                         and cd.indicator_id = ind.indicator_id
                         and cd.reporting_asof_date <= rdc.check_asof_date
                       order by 
                         cd.reporting_asof_date desc
                       limit 1) as comments on comments.last_loan_comment is not null
    where rdc.evaluation_id = any($1::int[])",
    params=list(dbMakeIntArray(evaluation_ids)))
  
  setDT(flag_evaluations)

  flag_evaluations[,
                   check_reporting_comment:=fcase(!is.na(check_reporting_comment) & !is.na(last_loan_comment),
                                                  paste0(check_reporting_comment,"\n",last_loan_comment),
                                               
                                                  is.na(check_reporting_comment) & !is.na(last_loan_comment),
                                                  last_loan_comment,
                                               
                                                  !is.na(check_reporting_comment) & is.na(last_loan_comment),
                                                  check_reporting_comment,
                                               
                                                  default=as.character(NA))]
  
  print(paste0("SERVER_DATASETS_REVIEW_FLAGS_db_EVALUATION_DETAILS:function call ",round(as.numeric(Sys.time()-t1,units="secs"),1)," seconds"))
  
  return (flag_evaluations)
}

SERVER_DATASETS_REVIEW_FLAGS_SETUP_CHECK <- eventReactive(c(input$indicator_check_edit_config__ids,
                                                            input$indicator_check_edit_setup__action_submit), {
                                                          
  ids <- as.numeric(unlist(strsplit(input$indicator_check_edit_config__ids,split="-")))
  
  if (length(ids) != 4) return (NULL)
  if (!ids[[1]] %in% SELECTED_PROGRAM_FACILITIES_AND_PROGRAM_LIST()$rsf_pfcbl_id ||
      !ids[[2]] %in% RSF_INDICATORS()$indicator_id ||
      !ids[[4]] %in% RSF_CHECK_FORMULAS()$check_formula_id) {
    
    return (NULL)
  }
  
  subscription <- DBPOOL %>% dbGetQuery("
    select
      scs.category_manager_rsf_pfcbl_id as rsf_pfcbl_id,
      scs.check_formula_id,
      scs.is_subscribed,
      scs.is_auto_subscribed,
      scs.subscription_comments,
      vai.users_name
    from p_rsf.view_rsf_setup_check_subscriptions scs
    left join p_rsf.view_account_info vai on vai.account_id = scs.comments_user_id
    where scs.rsf_pfcbl_id = $1::int
      and scs.check_formula_id = $2::int",
    params=list(ids[[1]],
                ids[[4]]))
  
  return (subscription)
  

},ignoreInit=FALSE,ignoreNULL=FALSE)



observeEvent(input$indicator_flags_status, {
  
  set_flag_status <- as.character(input$indicator_flags_status)
  
  if (set_flag_status %in% "revert" && !identical(set_flag_status,INDICATOR_FLAGS_SELECTED_SYS_FLAG_STATUS_VIEW())) {
    INDICATOR_FLAGS_SELECTED_SYS_FLAG_STATUS_VIEW("revert")
  } else if (!identical("regular",INDICATOR_FLAGS_SELECTED_SYS_FLAG_STATUS_VIEW())) {
    INDICATOR_FLAGS_SELECTED_SYS_FLAG_STATUS_VIEW("regular")
  }
  
})

showModal_indicator_check_config <- function(for_rsf_pfcbl_id,
                                             for_indicator_id,
                                             indicator_check_id,
                                             check_formula_id) {
  
  t1 <- Sys.time()
  
  indicator <- RSF_INDICATORS()[indicator_id==for_indicator_id]
  if (!isTruthy(indicator)) return (NULL)
  
  indicator_html <- format_html_indicator(indicator_name=indicator$indicator_name,
                                          data_category=indicator$data_category,
                                          data_type=indicator$data_type,
                                          is_system=indicator$is_system,
                                          is_calculated=indicator$is_calculated)
  
  for_name <- SELECTED_PROGRAM_FACILITIES_LIST()[rsf_pfcbl_id==for_rsf_pfcbl_id,facility_name]
  
  if (!isTruthy(check_formula_id)) { check_formula_id <- 0 } #a non-ID that will return NULL
  
  setup <- DBPOOL %>% dbGetQuery("
    select
      scs.rsf_pfcbl_id,
      scs.pfcbl_category,
      scs.check_formula_id,
      scs.is_subscribed,
      scs.is_auto_subscribed,
      scs.subscription_comments,
      scs.comments_user_id,
      icf.check_formula_title,
      vai.users_name,
      icf.variance_formula is not null and char_length(trim(icf.variance_formula)) > 10 as variance_tolerance_allowed
    from p_rsf.view_rsf_setup_check_subscriptions scs
    inner join p_rsf.indicator_check_formulas icf on icf.check_formula_id = scs.check_formula_id
    left join p_rsf.view_account_info vai on vai.account_id = scs.comments_user_id
    where scs.rsf_pfcbl_id = $1::int
      and scs.check_formula_id = $2::int",
    params=list(for_rsf_pfcbl_id,
                check_formula_id))                                 
  
  #Config allows both system and user checks to be customized
  config <- DBPOOL %>% dbGetQuery("
    select
      ic.check_name,
      ic.check_class,
      ic.check_type,
      ic.is_system,
      coalesce(scc.config_auto_resolve,ic.auto_resolve_system_check) as config_auto_resolve,
      coalesce(scc.config_check_class,ic.check_class) as config_check_class,
      coalesce(scc.config_threshold,0) as config_threshold,
      coalesce(ic.variance_tolerance_allowed,false)::bool as variance_tolerance_allowed,
      coalesce(scc.config_comments,'') as config_comments,
      scc.comments_user_id,
      vai.users_name
    from p_rsf.indicator_checks ic
    left join p_rsf.rsf_setup_checks_config scc on scc.rsf_pfcbl_id = $1::int
                                               and scc.for_indicator_id = $2::int
                                               and scc.indicator_check_id = ic.indicator_check_id
                                               and scc.check_formula_id is not distinct from NULLIF($4::text,'0')::int
    left join p_rsf.view_account_info vai on vai.account_id = scc.comments_user_id
    where ic.indicator_check_id = $3::int",
    params=list(for_rsf_pfcbl_id,
                for_indicator_id,
                indicator_check_id,
                check_formula_id))
  
  setDT(config)

  check_html <- format_html_check(check_name=config$check_name,
                                  check_class=config$check_class,
                                  check_type=config$check_type,
                                  is_subscribed=TRUE,
                                  is_system=config$is_system)
  check_formula_html <- NULL
  if (!empty(setup) && !is.na(setup$check_formula_title)) {
  check_formula_html <- format_html_indicator(
                             indicator_name=gsub("'","%39;",setup$check_formula_title),
                             data_category="formula",
                             data_type="",
                             is_system=FALSE,
                             is_calculated=FALSE,
                             is_subscribed=TRUE,
                             id=setup$check_formula_id)
  }
  
  toleranceInput <- {
    toleranceValue <- NULL
    #!isTruthy() may find FALSE (not truthy) or empty setup/config tables (also not truthy)
    if (!isTruthy(config$variance_tolerance_allowed) && 
        !isTruthy(setup$variance_tolerance_allowed)) {
      toleranceValue <- 0.0
    } else {
      toleranceValue <- suppressWarnings(as.numeric(config$config_threshold))
      if (!isTruthy(toleranceValue)) toleranceValue <- 0.0
    }
    
    toleranceValue <- as.numeric(toleranceValue) * 100
    toleranceValue <- paste0(toleranceValue,"%")
    
    ttInput <- textInput(inputId="indicator_check_edit_config__tolerance",
                                label="Auto-Resolve Below Variance",
                                value=as.character(toleranceValue),
                                placeholder="eg, '2.5%', '3 DAYS'")
    
    if (!isTruthy(config$variance_tolerance_allowed) && 
        !isTruthy(setup$variance_tolerance_allowed)) {
      ttInput <- disabled(ttInput)
    } 
    
    ttInput
  }  

  setup_ui <- NULL
  if (!empty(setup)) {
    scomments <- setup$subscription_comments
    if (!isTruthy(scomments)) scomments <- "[no comments for this check: recommend to annotate RSA basis for monitoring/not monitoring this in RSA Setup]"
    
    setup_ui <- tagList(
      fluidRow(style="padding-top:10px;",
        column(9,
               p(paste0("Setup Comments",
                        ifelse(is.na(setup$users_name),"",
                               paste0(" [",setup$users_name,"]")))),
               p(scomments)
               # textAreaInput(inputId="indicator_check_edit_setup__comments",
               #               label=paste0("Setup Comments",
               #                            ifelse(is.na(setup$users_name),"",
               #                                   paste0(" [",setup$users_name,"]"))),
               #               value=scomments,
               #               placeholder="Enter RSA reference or Business Rule for this check")
        ),
        column(3,style="padding-top:24px",
               actionButton(inputId="server_datasets_review_flags__view_check_setup_current",
                            label=paste0("Modify this Check in RSA Setup"),
                            class="btn-warning btn-sm",
                            icon=icon("screwdriver-wrench")))))
               #uiOutput(outputId="indicator_check_edit_setup__subscription_ui"))))
  }
    

  m <- modalDialog(id="view_indicator_check_edit_config",
                   div(
                     fluidRow(column(12,
                                     div(style="display:flex;flex-direction:row;",
                                         tags$label(paste0("Configure ",ifelse(config$is_system,"System","")," Flag")),
                                         div(style="padding-left:10px;",HTML(check_html)),
                                         div(style="padding-left:5px;",HTML(check_formula_html))),
                                     div(style="display:flex;flex-direction:row;",
                                         tags$label("On"),
                                         div(style="padding-left:10px;",HTML(indicator_html))))),
                     
                     fluidRow(style="border-bottom:solid black 1px;padding-bottom:10px;",
                              column(12,
                              #hidden so modal can be launched by differerent UIs.  On save, need to verify the rsf_pfcbl_id is available to user and is a system check
                              hidden(textInput(inputId="indicator_check_edit_config__ids",
                                               label=NULL,
                                               value=paste0(for_rsf_pfcbl_id,"-",
                                                            for_indicator_id,"-",
                                                            indicator_check_id,"-",
                                                            check_formula_id))))),
                     
                     setup_ui,
                     
                     fluidRow(style="padding-top:10px;",
                              column(3,
                                     selectizeInput(inputId="indicator_check_edit_config__resolving",
                                                    label="Flag Status",
                                                    choices=c(`User Review`="FALSE",
                                                              `Always Resolve`="TRUE"),
                                                    selected=toupper(paste0(config$config_auto_resolve)),
                                                    multiple=FALSE,
                                                    width="100%")),
                              column(3,
                                     selectizeInput(inputId="indicator_check_edit_config__class",
                                                    label="Flag Severity",
                                                    choices=c(`Critical`='critical',
                                                              `Error`='error',
                                                              `Warning`='warning',
                                                              `Info`='info'),
                                                    selected=tolower(config$config_check_class),
                                                    multiple=FALSE,
                                                    width="100%")),
                              column(3,toleranceInput),

                              column(3,
                                     div(style="padding-top:25px",
                                     actionButton(inputId="indicator_check_edit_config__action_delete",
                                                  label="Delete Config",
                                                  class="btn-danger")))),
                   
                     fluidRow(style="padding-top:10px;",
                              column(12,
                                     textAreaInput(inputId="indicator_check_edit_config__comments",
                                                   label=paste0("Configuration Comments",
                                                                ifelse(is.na(config$users_name),"",
                                                                       paste0(" [",config$users_name,"]"))),
                                                   value=config$config_comments)))
                   ),
                   
                   title=HTML(paste0("Flag Config For: ",for_name)),
                   footer=div(style="display:inline-block;width:100%;",
                              div(style="display:inline-block;float:left;",
                                  modalButton("Cancel")),
                              div(style="display:inline-block;float:right;",
                                  actionButton(inputId="indicator_check_edit_config__action_submit",
                                               label="Save & Close",
                                               class="btn-primary btn-success"))),
                   size="m")
  
  print(paste0("showModal_indicator_check_config:function call ",round(as.numeric(Sys.time()-t1,units="secs"),1)," seconds"))
  
  showModal(m)
}


#An alternative to managing the check subscription via the SETUP interface.
observeEvent(input$indicator_check_edit_setup__action_submit, {

  setup_check <- SERVER_DATASETS_REVIEW_FLAGS_SETUP_CHECK()
  
  if (empty(setup_check)) {
    
    showNotification(type="error",
                     ui=h3("Failed to setup check: invalid IDs or user does not have permissions"))
    return (NULL)
  }
 
  existing_comments <- as.character(setup_check$subscription_comments)
  new_comments <- as.character(input$indicator_check_edit_setup__comments)

  if (!isTruthy(existing_comments)) { existing_comments <- "" }
  if (!isTruthy(new_comments)) { new_comments <- "" }
  
  if (setup_check$is_subscribed==TRUE & (new_comments==existing_comments || nchar(new_comments) < 3)) {
    
    showNotification(type="error",
                     ui=h3("Please update setup comments about why check is deactivated to turn off this check"))
    return (NULL)
  }
  
  DBPOOL %>% dbExecute("
    insert into p_rsf.rsf_setup_checks(rsf_pfcbl_id,
                                       check_formula_id,
                                       indicator_check_id,
                                       rsf_program_id,
                                       rsf_facility_id,
                                       is_subscribed,
                                       is_auto_subscribed,
                                       subscription_comments,
                                       comments_user_id,
                                       auto_subscribed_by_reporting_cohort_id)
    select
      scs.category_manager_rsf_pfcbl_id as rsf_pfcbl_id,
      scs.check_formula_id,
      scs.indicator_check_id,
      scs.rsf_program_id,
      scs.rsf_facility_id,
      (not scs.is_subscribed) as is_subscribed,
      false as is_auto_subscribed,
      $3::text as subscription_comments,
      $4::text as comments_user_id,
      NULL as auto_subscribed_by_reporting_cohort_id
    from p_rsf.view_rsf_setup_check_subscriptions scs
    
    where scs.rsf_pfcbl_id = $1::int
      and scs.check_formula_id = $2::int
      
    on conflict(rsf_pfcbl_id,check_formula_id)
    do update
    set is_subscribed = EXCLUDED.is_subscribed,
        indicator_check_id = EXCLUDED.indicator_check_id,
        is_auto_subscribed = EXCLUDED.is_auto_subscribed,
        subscription_comments = EXCLUDED.subscription_comments,
        comments_user_id = EXCLUDED.comments_user_Id,
        auto_subscribed_by_reporting_cohort_id = EXCLUDED.auto_subscribed_by_reporting_cohort_id",
    params=list(setup_check$rsf_pfcbl_id,
                setup_check$check_formula_id,
                new_comments,
                USER_ID()))
  
  updateTextAreaInput(session=session,
                      inputId="indicator_check_edit_setup__comments",
                      label=paste0("Setup Comments [",USER_NAME(),"]"))
  
})

observeEvent(input$indicator_check_edit_config__action_delete, {
  
  ids <- as.numeric(unlist(strsplit(input$indicator_check_edit_config__ids,split="-")))
  
  if (length(ids) != 4) return (NULL)
  if (!ids[[1]] %in% SELECTED_PROGRAM_FACILITIES_AND_PROGRAM_LIST()$rsf_pfcbl_id ||
      !ids[[2]] %in% RSF_INDICATORS()$indicator_id ||
      !ids[[3]] %in% RSF_CHECKS()$indicator_check_id) {
    showNotification(type="error",
                     ui=h3("Failed to configure check: invalid IDs or user does not have permissions"))
    return (NULL)
  }
  
  check_formula_id <- as.numeric(ids[[4]])
  if (!(check_formula_id %in% RSF_CHECK_FORMULAS()$check_formula_id)) {
    check_formula_id <- NA
  }
  
  DBPOOL %>% dbExecute("delete from p_rsf.rsf_setup_checks_config scc
                        where scc.rsf_pfcbl_id = $1::int
                          and scc.for_indicator_id = $2::int
                          and scc.indicator_check_id = $3::int
                          and scc.check_formula_id = (NULLIF($4::text,'NA')::int)",
                       params=list(ids[[1]],
                                   ids[[2]],
                                   ids[[3]],
                                   check_formula_id))
  
  SERVER_SETUP_CHECKS_LIST_REFRESH(SERVER_SETUP_CHECKS_LIST_REFRESH()+1)
  SERVER_SETUP_INDICATORS_LIST_REFRESH(SERVER_SETUP_INDICATORS_LIST_REFRESH()+1) #Datasets can create/affect/auto-subscribed and should be up-to-date
  #Will also trigger checks refresh
  SERVER_DASHBOARD_REFRESH(SERVER_DASHBOARD_REFRESH()+1) #Ensure new data is reflected in any reports.

  IMPORT_LIST__REFRESH_ON_FOCUS(TRUE)
  IMPORT_FLAGS_SELECTED__REFRESH(IMPORT_FLAGS_SELECTED__REFRESH()+1)
  
  removeModal()
})

observeEvent(input$indicator_check_edit_config__action_submit, {
  
  ids <- as.numeric(unlist(strsplit(input$indicator_check_edit_config__ids,split="-")))
  
  if (length(ids) != 4) return (NULL)
  if (!ids[[1]] %in% SELECTED_PROGRAM_FACILITIES_AND_PROGRAM_LIST()$rsf_pfcbl_id ||
      !ids[[2]] %in% RSF_INDICATORS()$indicator_id ||
      !ids[[3]] %in% RSF_CHECKS()$indicator_check_id) {
    showNotification(type="error",
                     ui=h3("Failed to configure check: invalid IDs or user does not have permissions"))
    return (NULL)
  }

  config_comments <- input$indicator_check_edit_config__comments
  
  config_class <- input$indicator_check_edit_config__class
  
  config_resolving <- as.logical(input$indicator_check_edit_config__resolving)
  
  config_threshold <- input$indicator_check_edit_config__tolerance
  config_threshold <- suppressWarnings(as.numeric(gsub("[^[:digit:]\\.]","",config_threshold)))
  
  if (is.na(config_threshold)) config_threshold <- 0
  #For days, variance is in "DAYS"
  if (RSF_INDICATORS()[indicator_id == ids[2],data_type] %in% c("date")) {
    config_threshold <- round(config_threshold)
  } else {
    config_threshold <- round(config_threshold / 100,2)    
  }

  setup_check <- SERVER_DATASETS_REVIEW_FLAGS_SETUP_CHECK()
  check_formula_id <- NA
  #Expected to be empty/NULL when system check is being configured (Ie, there is no setup available for system checks)
  if (!empty(setup_check)) {
    existing_comments <- as.character(setup_check$subscription_comments)
    new_comments <- as.character(input$indicator_check_edit_setup__comments)
    check_formula_id <- setup_check$check_formula_id
    
    if (!isTruthy(existing_comments)) { existing_comments <- "" }
    if (!isTruthy(new_comments)) { new_comments <- "" }

    #means that the user changed the setup comments, but did not click to change monitoring the check
    #so save the updated user comments
    if (existing_comments != new_comments) {
      DBPOOL %>% dbExecute("
        update p_rsf.rsf_setup_checks rsc
        set is_auto_subscribed = false,
            auto_subscribed_by_reporting_cohort_id = NULL,
            subscription_comments = NULLIF($3::text,''),
            comments_user_id = $4::text
        where rsc.rsf_pfcbl_id = $1::int
          and rsc.check_formula_id = $2::int",
        params=list(setup_check$rsf_pfcbl_id,
                    setup_check$check_formula_id,
                    new_comments,
                    USER_ID()))
    }  
  }
   
  DBPOOL %>% dbExecute("
    insert into p_rsf.rsf_setup_checks_config(rsf_pfcbl_id,
                                            for_indicator_id,
                                            indicator_check_id,
                                            check_formula_id,
                                            rsf_program_id,
                                            rsf_facility_id,
                                            config_auto_resolve,
                                            config_check_class,
                                            config_threshold,
                                            config_comments,
                                            comments_user_id)
    select 
      ids.rsf_pfcbl_id,
      ind.indicator_id,
      ic.indicator_check_id,
      NULLIF($9::text,'NA')::int as check_formula_id,
      ids.rsf_program_id,
      ids.rsf_facility_id,
      coalesce($4::bool,false) as config_auto_resolve,
      coalesce($5::text,ic.check_class) as config_check_class,
      coalesce($6::numeric,0) as config_threshold,
      $7::text as config_comments,
      $8::text as comments_user_id
    from p_rsf.rsf_pfcbl_ids ids,
         p_rsf.indicators ind,
         p_rsf.indicator_checks ic
    where ids.rsf_pfcbl_id = $1::int 
      and ind.indicator_id = $2::int
      and ic.indicator_check_id = $3::int
      
    on conflict on constraint rsf_setup_checks_config_uids_ucnst -- this uses postgresql 15 nulls not distinct to accommodate null check_formula_id for sys checks
    do update
    set config_auto_resolve = EXCLUDED.config_auto_resolve,
        config_check_class = EXCLUDED.config_check_class,
        config_threshold = EXCLUDED.config_threshold,
        config_comments = EXCLUDED.config_comments,
        comments_user_id = EXCLUDED.comments_user_id",
    params=list(ids[[1]],
                ids[[2]],
                ids[[3]],
                config_resolving,
                config_class,
                config_threshold,
                config_comments,
                USER_ID(),
                check_formula_id))

    #will retroactively update active flags that are within the variance specified by the config
  if (config_resolving == TRUE || 
     (!is.na(config_threshold) && (config_threshold > 0))) {
    
      DBPOOL %>% dbExecute("
      with resolve as (

        select 
          rdc.evaluation_id,
          scc.config_comments,
          scc.comments_user_id,
          scc.config_id
        from p_rsf.rsf_setup_checks_config scc
        inner join p_rsf.view_rsf_pfcbl_id_family_tree ft on ft.from_rsf_pfcbl_id = scc.rsf_pfcbl_id
        inner join p_rsf.rsf_data_checks rdc on rdc.rsf_pfcbl_id = ft.to_family_rsf_pfcbl_id
                                            and rdc.indicator_id = scc.for_indicator_id
                                            and rdc.indicator_check_id = scc.indicator_check_id
                                            and rdc.check_formula_id is not distinct from $4::int
        left join lateral (select ((regexp_match(check_message,'\\(([[:digit:]\\.]+)[:space:]?(%|DAYS) variance\\)$'))[1]) as val,
                                           ((regexp_match(check_message,'\\([[:digit:]\\.]+[:space:]?(.*) variance\\)$'))[1]) as unit) as var 
                                           on rdc.check_message ~ 'variance'
                                           and var.val is not null
                                           and public.isnumeric(var.val) is true                                          
        where scc.rsf_pfcbl_id = $1::int
          and scc.for_indicator_id = $2::int
          and scc.indicator_check_id = $3::int
          and rdc.check_data_id_is_current is true
          and rdc.check_status = 'active'
          and (rdc.config_id is null or rdc.config_id is not distinct from scc.config_id)
          and
          (
            (scc.config_auto_resolve is true)
            or
            (case when var.unit ~* 'days' then var.val::numeric else (var.val::numeric)/100 end < coalesce(scc.config_threshold,0))
          )
      )
      update p_rsf.rsf_data_checks rdc
      set check_status = 'resolved',
          check_status_comment = concat('Resolved [Setting #',res.config_id,']: ',res.config_comments),
          check_status_user_id = res.comments_user_id,
          config_id = res.config_id
      from resolve res
      where res.evaluation_id = rdc.evaluation_id",
       params=list(ids[[1]],
                   ids[[2]],
                   ids[[3]],
                   check_formula_id))
    
    
    DBPOOL %>% dbExecute("
      with resolve as (

        select 
          dca.archive_id,
          scc.config_comments,
          scc.comments_user_id,
          scc.config_id
        from p_rsf.rsf_setup_checks_config scc
        inner join p_rsf.view_rsf_pfcbl_id_family_tree ft on ft.from_rsf_pfcbl_id = scc.rsf_pfcbl_id
        inner join p_rsf.view_rsf_pfcbl_id_current_sys_names sn on sn.rsf_pfcbl_id = ft.to_family_rsf_pfcbl_id
        inner join p_rsf.rsf_data_checks_archive dca on dca.sys_name = sn.sys_name
                                                    and dca.indicator_id = scc.for_indicator_id
                                                    and dca.indicator_check_id = scc.indicator_check_id
                                                    and dca.check_formula_id is not distinct from $4::int
        left join lateral (select ((regexp_match(check_message,'\\(([[:digit:]\\.]+)[:space:]?(%|DAYS) variance\\)$'))[1]) as val,
                                           ((regexp_match(check_message,'\\([[:digit:]\\.]+[:space:]?(.*) variance\\)$'))[1]) as unit) as var 
                                           on dca.check_message ~ 'variance'
                                           and var.val is not null
                                           and public.isnumeric(var.val) is true                                          
        where scc.rsf_pfcbl_id = $1::int
          and scc.for_indicator_id = $2::int
          and scc.indicator_check_id = $3::int
          and dca.check_status = 'active'
          and (dca.config_id is null or dca.config_id is not distinct from scc.config_id)
          and
          (
            (scc.config_auto_resolve is true)
            or
            (case when var.unit ~* 'days' then var.val::numeric else (var.val::numeric)/100 end < coalesce(scc.config_threshold,0))
          )
      )
      update p_rsf.rsf_data_checks_archive dca
      set check_status = 'resolved',
          check_status_comment = concat('Resolved [Setting #',res.config_id,']: ',res.config_comments),
          check_status_user_id = res.comments_user_id,
          config_id = res.config_id
      from resolve res
      where res.archive_id = dca.archive_id",
                         params=list(ids[[1]],
                                     ids[[2]],
                                     ids[[3]],
                                     check_formula_id))
  }
  
  SERVER_SETUP_CHECKS_LIST_REFRESH(SERVER_SETUP_CHECKS_LIST_REFRESH()+1)
  SERVER_SETUP_INDICATORS_LIST_REFRESH(SERVER_SETUP_INDICATORS_LIST_REFRESH()+1) #Datasets can create/affect/auto-subscribed and should be up-to-date
  #Will also trigger checks refresh
  SERVER_DASHBOARD_REFRESH(SERVER_DASHBOARD_REFRESH()+1) #Ensure new data is reflected in any reports.
  IMPORT_LIST__REFRESH_ON_FOCUS(TRUE)
  IMPORT_FLAGS_SELECTED__REFRESH(IMPORT_FLAGS_SELECTED__REFRESH()+1)
  
  removeModal()
})

#Action click to review cohort indicator flag details for resolutions: raises modal panel
observeEvent(input$action_indicator_flags_review, {
  
  t1<- Sys.time()
  
  import <- IMPORT_SELECTED()
  selected_indicator_flag_id <- input$action_indicator_flags_review
  
  if (!isTruthy(import)) return(NULL)
  if (!isTruthy(selected_indicator_flag_id)) return(NULL)
  
  flag_evaluations <- SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS()
  flag_selected <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]
  
  if (!isTruthy(flag_evaluations) || !isTruthy(flag_selected)) {
    return (showNotification(type="error",
                             h3("Unable to review flags as no flags exist for this selection.  Please try again by clicking on the review icon")))
  }
  
  if (nrow(flag_evaluations) >= 10) {
    show_modal_spinner(spin = "circle",
                       color = "blue",
                       text = "Loading...",
                       session = shiny::getDefaultReactiveDomain())
  }
  
  check_definition <- NULL
  setup_definition <- NULL
  config_definition <- NULL
  
  #uses view_rsf_setup_check_config to get the config based on applicability rather than actual application
  check_config <- DBPOOL %>% dbGetQuery("
    select 
      scc.config_comments as config_comments
    from p_rsf.view_rsf_setup_check_config scc
    where scc.rsf_pfcbl_id = $1::int
      and scc.for_indicator_id = $2::int
      and scc.indicator_check_id = $3::int
      and scc.check_formula_id is not distinct from (NULLIF($4::text,'NA')::int)",
    params=list(import$import_rsf_pfcbl_id,
                flag_selected$indicator_id,
                flag_selected$indicator_check_id,
                flag_selected$check_formula_id))
  
  if (!empty(check_config)) {
    config_definition <- div(icon("gears",style="color:purple"),
                             check_config$config_comments)
  } else {
    config_definition <- NULL
  }
  
  check_definition <- DBPOOL %>% dbGetQuery("
    select 
      ic.definition
    from p_rsf.indicator_checks ic
    where ic.indicator_check_id = any($1::int[])",
    params=list(dbMakeIntArray(flag_selected$indicator_check_id)))
  
  check_definition <- unlist(check_definition$definition)
  
  if (nchar(trim(check_definition))==0) { check_definition <- NULL
  } else {
    check_definition <- div(icon("info",style="color:blue"),
                            check_definition)
  }
  
  #user-defined checks will have a formula_id and system checks will not
  if (!is.na(flag_selected$check_formula_id)) {
    
    setup_definition <- DBPOOL %>% dbGetQuery("
      select 
        coalesce(vai.users_name,'SYSTEM') as name,
        scs.subscription_comments
      from p_rsf.view_rsf_setup_check_subscriptions scs
      left join p_rsf.view_account_info vai on vai.account_id = scs.comments_user_id
      where scs.rsf_pfcbl_id = $1::int
        and scs.check_formula_id = $2::int",
    params=list(import$import_rsf_pfcbl_id,
                flag_selected$check_formula_id))
    
    if (!empty(setup_definition)) {
      setup_definition <- div(icon("toggle-off",style="color:green"),
                              paste0(setup_definition$subscription_comments," [",format_name_abbreviation(setup_definition$name),"] "))
    } else {
      setup_definition <- NULL
    }
  }
  
  definition <- div(check_definition,
                    setup_definition,
                    config_definition)
  
  
  check_html <-  flag_selected$check_html
  check_formula_html <- flag_selected$check_formula_html
  
  indicator_html <- flag_selected$indicator_html
  formula_html <- flag_selected$formula_html
  
  status.choices <- c(Active="active",
                      Resolved="resolved")
  

  placeholder <- "Apply update comment to all marked flags..."
  if (any(flag_selected$check_class=="critical")) { #Allows us to "resolve" 
    
    if (!any(flag_selected$check_is_system)) {
      status.choices <- c(Active="active")
      status.selected <- "active"
      #Can always submit "active" with
      placeholder <- "Critical flags must be resolved by deleting and re-uploading corrected datasets"
    } else {
      status.choices <- c(Active="active",
                          Ignore="resolved")
      
      status.selected <- "active"
      placeholder <- "Ignoring critical flags may result in incorrect data calculations and results reporting. Ignore with caution!"
    }
  }
  
  if (any(!is.na(flag_evaluations$data_flag_value) & flag_evaluations$data_flag_value > 0)) {
    
    data_flags <- unique(flag_evaluations[data_flag_value>0,.(data_flag_name,data_flag_value)])
    
    if (nrow(data_flags) > 1) {
      showNotification(type="error",
                       h3("Multiple data flags present in checks (which should not be possbile) -- selecting first entry: ",data_flags))
      data_flags <- data_flags[1]
    }
    
    data_flags <- fcase(data_flags$data_flag_name=="MANUAL","Reject System Calculation",
                        data_flags$data_flag_name=="CALCULATE","Use System Calculation",
                        data_flags$data_flag_name=="CORRECTION","Apply Historic Correction",
                        default=paste0("ERROR: tag unknown: ",dat_flags$data_flag_name))
    
    data_flags <- setNames("applyflag",data_flags)
    status.choices <- c(status.choices,
                        data_flags)
  
  }
  
  if (any(!is.na(flag_evaluations$data_sys_flags))) {
    
    data_flags <- unique(flag_evaluations[,.(data_sys_flags)])

    if (nrow(data_flags) > 1) {
      showNotification(type="error",
                       h3("Multiple data flags present in checks (which should not be possbile) -- selecting first entry: ",data_flags))
      data_flags <- data_flags[1]
    }
    
    data_flags <- SERVER_DATASETS_FLAGS_DATA_SYS_FLAGS()[sapply(data_flag_value,bitwAnd,b=data_flags$data_sys_flags) > 0]
    
    data_flags <- fcase(data_flags$data_flag_name=="MANUAL","Undo Reject Calculation",
                        data_flags$data_flag_name=="CALCULATE","Undo System Calculation",
                        data_flags$data_flag_name=="CORRECTION","Undo Historic Correction",
                        default=paste0("ERROR: tag unknown: ",data_flags$data_flag_name))
    
    data_flags <- setNames("removeflag",data_flags)
    status.choices <- c(status.choices,
                        data_flags)
    
  }
  
  status.selected <- ""
  #status.selected <- "new"
  
  status_review.choices <- c(All="all",
                             None="none",
                             New="new")

  filter_selected <- "None"
 
  
  if (all(input$cohort_view_flagged_data=="ACTIVE")) {
    filter_selected <- "Active"
  } else if (all(input$cohort_view_flagged_data=="RESOLVED")) {
    filter_selected <- "Resolved"
  }
  
  
  
  
  indicator_formula_review_ui <- NULL
  check_formula_review_ui <- NULL
  
  check_formula_setup_ui <- div(style="width:100px","")
  indicator_setup_ui <- div(style="width:100px","System Metric")
                                                
  if (!is.na(flag_selected$indicator_is_system) &&
      flag_selected$indicator_is_system != TRUE) {
    
    indicator_setup_ui <- div(style="width:100px",
                              HTML(paste("<a href='#' ",
                                         " onclick=\"Shiny.setInputValue('action_indicator_flags__setup_indicator',",
                                                                          as.numeric(Sys.time()),
                                                                           ",{priority:'event'})\">",
                                         "Setup Metric <i class='far fa-eye'></i></a>")))
    
  }
  
  if (!is.na(flag_selected$indicator_formula_id)) {
    indicator_formula_review_ui <- actionButton(inputId="action_review_indicator_flags_audit_indicator",
                                                label="Audit Calculation",
                                                class="btn-secondary btn-sm",
                                                icon=icon("calculator"))
    
    
  }
  
  #System checks will not have a formula to review (or setup)
  if (!is.na(flag_selected$check_formula_id)) {
    check_formula_review_ui <- actionButton(inputId="action_review_indicator_flags_audit_check",
                                            label="Audit Check",
                                            class="btn-secondary btn-sm",
                                            icon=icon("flag"))
  }
  
  {
    #System checks have no formula and are not "setup" strictly speaking.
    #But being able to configure calculation overwrites is often expected
    check_formula_setup_ui <- div(style="width:100px",
                                  HTML(paste("<a href='#' ",
                                             " onclick=\"Shiny.setInputValue('action_indicator_flags__config_check',",
                                             as.numeric(Sys.time()),
                                             ",{priority:'event'})\">",
                                             "Config Flag <i class='far fa-edit'></i></a>")))

    #Except for sys_flag_indicator_not_found, which is quite customized    
    if (flag_selected$check_name=="sys_flag_indicator_not_found") {
      check_formula_setup_ui <- div(
                                  div(actionButton(inputId="action_indicator_flags__setup_not_found",
                                                   label="Setup 'Not Found' Labels in Template Headers",
                                                   class="btn-warning btn-sm",
                                                   icon=icon("screwdriver-wrench"))),
                                  div(HTML(check_html))
      )
      
      check_html <- NULL
      check_formula_html <- NULL
      indicator_setup_ui <- NULL
      indicator_html <- NULL
      formula_html <- NULL
    }
  }

  m <- modalDialog(id="view_indicator_flags_review",
                   title=HTML(paste0("Review Flags: ",
                                     import$entity_name," ",
                                     format_asof_date_label(import$reporting_asof_date)," ",
                                     "[upload #",import$import_id,"]")),
                   div(style="max-height:600px;width:100%;overflow-y:auto;",
                       fluidPage(
                         fluidRow(column(12,
                                  style="display:flex;flex-flow:row nowrap;align-content:start;",
                                         div(style="display:flex;flex-flow:column;flex-grow:1;justify-content:start;",
                                           div(style="display:flex;flex-flow:row nowrap;",
                                               indicator_setup_ui,
                                               div(HTML(indicator_html)),
                                               div(HTML(formula_html))),
                                           
                                           div(style="display:flex;flex-flow:row nowrap;",
                                               check_formula_setup_ui,
                                               div(HTML(check_html)),
                                               div(HTML(check_formula_html))),
                                         ), 
                                         div(style="display:flex;flex-flow:column;flex-shrink:1;justify-content:center;align-items:end;padding-right:15px;",
                                      # ),
                                      # column(5,
                                             div(style="display:flex;flex-flow:row nowrap;column-gap:15px;",
                                                 actionButton(inputId="server_datasets_review_flags__view_check_setup",
                                                              label=paste0("Setup ",flag_selected$check_type_name," Checks"),
                                                              class="btn-warning btn-sm",
                                                              icon=icon("screwdriver-wrench")),
                                                 
                                                 actionButton(inputId="action_review_indicator_flags_view_dashboard",
                                                            label="View Flags in Dashboard",
                                                            class="btn-primary btn-sm",
                                                            icon=icon("eye"))
                                              ),
                                               
                                              div(style="display:flex;flex-flow:row nowrap;column-gap:15px;padding-top:5px;",
                                                 
                                               indicator_formula_review_ui,
                                               
                                               check_formula_review_ui
                                              )
                                          
                                        )
                                           
                                      
                                  )),
                         fluidRow(style="padding-top:10px;",
                                  column(12,
                                         div(style='display:inline-block;font-size:15px;',
                                             definition))),
                         
                         fluidRow(style="padding-top:10px;width:100%",
                                  div(style="display:flex;flex-flow:row nowrap;column-gap:15px;width:100%",
                                    
                                    div(style="display:flex;flex-direction: row;flex-wrap:nowrap;flex-shrink:1;width:135px",
                                        selectizeInput(inputId="indicator_flags_status_filter",
                                                       label="Filter",
                                                       choices=c(ALL="None","Active","Resolved","New"),
                                                       selected=filter_selected)
                                    ),
                                    
                                    div(style="display:flex;flex-direction: row;flex-wrap:nowrap;flex-grow:1;",
                                           textAreaInput(inputId="indicator_flags_status_message",
                                                         label="Set Status Message:",
                                                         width="100%",
                                                         placeholder=placeholder,
                                                         rows = 1)
                                    ),
                                    div(style="display:flex;flex-direction: row;flex-wrap:nowrap;flex-shrink:2",
                                           div(style='width:190px;white-space:nowrap;justify-content:left;',
                                               selectizeInput(inputId="indicator_flags_status",
                                                          label="Set Status To:",
                                                          choices=status.choices,
                                                          selected=status.selected,
                                                          width = "100%")),
                                           
                                           div(style='text-align:center;justify-content:right;flex-grow:1;min-width:150px;margin-left:15px;',
                                               radioGroupButtons(
                                                 inputId="indicator_flags_selected",
                                                 label="Auto-Select",
                                                 choices=status_review.choices,
                                                 selected = "new",
                                                 size="xs"))
                                           )),
                                  ),                         
                         fluidRow(style="width:100%;border-spacing:5px 2px;border-top:solid black 2px;vertical-align:top;",
                                  column(12,
                                         style="height:100%;",
                                         dataTableOutput(outputId="server_datasets_review_flags_dataset",
                                                         width="100%")))
                       )
                   ),
                   
                   footer=div(style="display:inline-block;width:100%;",
                              div(style="display:inline-block;float:left;",
                                  actionButton(inputId="action_indicator_flags_review_cancel",
                                               label="Cancel",
                                               class="btn-primary btn-default")),
                              div(style="display:inline-block;float:right;",
                                  actionButton(inputId="action_indicator_flags_review_save",
                                               label="Save & Exit",
                                               class="btn-primary btn-success"))),
                   size="l")
  
  print(paste0("input$action_indicator_flags_review:observeEvent ",round(as.numeric(Sys.time()-t1,units="secs"),1)," seconds"))
  INDICATOR_FLAGS_SELECTED_SYS_FLAG_STATUS_VIEW("regular")
  
  showModal(m)
  
})

#When a checkbox is clicked: add it to INDICATOR_FLAGS_SELECTED_EVALUATION_IDS()
observeEvent(input$server_datasets_review_flags_selected, {
  evaluation_id <- as.numeric(input$server_datasets_review_flags_selected)
  if (!isTruthy(evaluation_id)) return(NULL)
  if (!evaluation_id %in% SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS()$evaluation_id) return (NULL)
  
  if (evaluation_id %in% INDICATOR_FLAGS_SELECTED_EVALUATION_IDS()) {
    INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(INDICATOR_FLAGS_SELECTED_EVALUATION_IDS()[-which(INDICATOR_FLAGS_SELECTED_EVALUATION_IDS()==evaluation_id)])
  } else {
    INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(unique(c(INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(),evaluation_id)))
  }
  #print(INDICATOR_FLAGS_SELECTED_EVALUATION_IDS())
})

observeEvent(input$action_indicator_flags__setup_not_found, {
  
  selected_indicator_flag_id <- as.numeric(input$action_indicator_flags_review)
  
  if (!isTruthy(selected_indicator_flag_id) ||
      !isTruthy(IMPORT_SELECTED())) return(NULL)
  
  evaluations <- SERVER_DATASETS_REVIEW_FLAGS_db_EVALUATION_DETAILS(INDICATOR_FLAGS_SELECTED_EVALUATION_IDS())
  if (empty(evaluations)) {
    return(showNotification(type="warning",
                            ui=h3("No evaluations have been selected to view/edit in Template Headears Setup")))
  }

  headers <- stringr::str_extract_all(evaluations$check_message,
                                      pattern="\\[([^]]|\\[[^]]*\\])*\\]")
  evaluations[,template_header_sheet_name:=gsub("^\\[|\\]$|\\*","",sapply(headers,`[[`,1))]
  evaluations[,template_header:=gsub("^\\[|\\]$|\\*","",sapply(headers,`[[`,2))]
  
  #evalu<<-as.data.frame(evaluations)
  poolWithTransaction(DBPOOL,function(conn) {
    
    dbExecute(conn,"create temp table _headers(template_header_sheet_name text,
                                               template_header text)
                    on commit drop")
    
    dbAppendTable(conn,
                  name="_headers",
                  value=unique(evaluations[order(template_header_sheet_name,template_header),
                                           .(template_header_sheet_name,
                                             template_header)]))
    
    dbExecute(conn,"
    
    insert into p_rsf.rsf_setup_template_headers(rsf_pfcbl_id,
                                                 template_id,
                                                 rsf_program_id,
                                                 rsf_facility_id,
                                                 template_header_sheet_name,
                                                 template_header,
                                                 action,
                                                 comment,
                                                 created_time,
                                                 created_by_user_id,
                                                 created_by_reporting_cohort_id)
    select
    ids.rsf_pfcbl_id,
    $1::int as template_id,
    ids.rsf_program_id,
    ids.rsf_facility_id,
    hr.template_header_sheet_name,
    hr.template_header,
    'default' as action,
    'via Setup Indicator Not Found (Flags Review)',
    now()::timestamptz as created_time,
    $2::text as created_by_user_id,
    NULL::int
    
    from _headers hr,p_rsf.rsf_pfcbl_ids ids
    where ids.rsf_pfcbl_id = $3::int
      and not exists(select true
                     from p_rsf.rsf_setup_template_headers sth
                     where sth.rsf_pfcbl_id = ids.rsf_pfcbl_id
                       and trim(sth.template_header_full_normalized) = 
                           trim(public.normalizelabel(concat(hr.template_header_sheet_name,
                                                        hr.template_header))))
    on conflict 
    do nothing",
    params=list(IMPORT_SELECTED()$template_id,
                USER_ID(),
                IMPORT_SELECTED()$import_rsf_pfcbl_id))
    
  })
  

  if (!"tabset_setup_program" %in% input$sidebarMenu)  {
    updateTabItems(session=session,
                   inputId="sidebarMenu",
                   selected="setup")
  }
  
  updateTabsetPanel(session=session,
                    inputId="tabset_setup_program",
                    selected="setup_templates")
  
  updateSelectizeInput(session=session,
                       inputId="server_programs__selected_facility",
                       selected=IMPORT_SELECTED()$import_rsf_pfcbl_id)
  
  templates <- RSF_TEMPLATES()
  if (empty(templates) || !IMPORT_SELECTED()$template_id %in% templates$template_id) {
    showNotification("You do not have access to any available Templates")
  } 
  # 
  # choices <- c(`None`="",
  #              setNames(templates$template_id,
  #                       templates$template_name))
  # 
  # updateSelectizeInput(session=session,
  #                      inputId="ui_setup__template_selected",
  #                      choices=choices,
  #                      selected="")
  
  updateSelectizeInput(session=session,
                       inputId="ui_setup__template_selected",
                       selected=IMPORT_SELECTED()$template_id)
  
  removeModal()
})

#When clicked, navigates to the Setup page and auto-filtered for the selected check.
observeEvent(input$action_indicator_flags__config_check, {
  
  selected_indicator_flag_id <- as.numeric(input$action_indicator_flags_review)
  

  if (!isTruthy(selected_indicator_flag_id)) return(NULL)

  config_indicator_flag <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]

  if (empty(config_indicator_flag)) return (NULL)

  selected_id <- NULL
  if (!(IMPORT_SELECTED()$import_rsf_pfcbl_id %in% SELECTED_PROGRAM_FACILITIES_AND_PROGRAM_LIST()$rsf_pfcbl_id)) {
    selected_id <- DBPOOL %>% dbGetQuery("selected coalesce(ids.rsf_facility_id,ids.rsf_program_id) as rsf_pfcbl_id
                                          from p_rsf.rsf_pfcbl_ids ids
                                          where ids.rsf_pfcbl_id = $1::int",
                                         params=list(IMPORT_SELECTED()$import_rsf_pfcbl_id))
    selected_id <- as.numeric(unlist(selected_id))
    
  } else {
    selected_id <- IMPORT_SELECTED()$import_rsf_pfcbl_id
    
  }
  
  showModal_indicator_check_config(for_rsf_pfcbl_id=selected_id,
                                   for_indicator_id=config_indicator_flag$indicator_id,
                                   indicator_check_id=config_indicator_flag$indicator_check_id,
                                   check_formula_id=config_indicator_flag$check_formula_id)
    
})

#When clicked, navigates to the Setup page and auto-filtered for the selected indicator.

observeEvent(input$action_indicator_flags__setup_indicator, {
  
 
  selected_indicator_flag_id <- as.numeric(input$action_indicator_flags_review)
  if (!isTruthy(selected_indicator_flag_id)) return(NULL)
  
  setup_indicator <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]
  if (empty(setup_indicator)) return (NULL)
  
  selected_id <- NULL
  if (!(IMPORT_SELECTED()$import_rsf_pfcbl_id %in% SELECTED_PROGRAM_FACILITIES_AND_PROGRAM_LIST()$rsf_pfcbl_id)) {
    selected_id <- DBPOOL %>% dbGetQuery("selected coalesce(ids.rsf_facility_id,ids.rsf_program_id) as rsf_pfcbl_id
                                          from p_rsf.rsf_pfcbl_ids ids
                                          where ids.rsf_pfcbl_id = $1::int",
                                         params=list(IMPORT_SELECTED()$import_rsf_pfcbl_id))
    selected_id <- as.numeric(unlist(selected_id))
    
  } else {
    selected_id <- IMPORT_SELECTED()$import_rsf_pfcbl_id
    
  }

  updateSelectizeInput(session=session,
                       inputId="ui_setup__indicator_monitoring_filter",
                       selected="")
  
  
  
  updateSelectizeInput(session=session,
                       inputId="ui_setup__indicator_search_filter",
                       selected="")
  
  updateSelectizeInput(session=session,
                       inputId="ui_setup__indicator_search_filter",
                       selected=setup_indicator$indicator_name)
  
  if (!"tabset_setup_program" %in% input$sidebarMenu)  {
    updateTabItems(session=session,
                   inputId="sidebarMenu",
                   selected="setup")
  }
  
  updateTabsetPanel(session=session,
                    inputId="tabset_setup_program",
                    selected="setup_indicators")
  
  if (!isTRUE(setup_indicator$is_system_indicator) &&
      setup_indicator$data_category %in% c("program","facility","client")) {
    
    updateSelectizeInput(session=session,
                         inputId="ui_setup__indicator_category_filter",
                         selected="setup")
    
    showNotification(type="message",
                     duration = 3,
                     ui=h3("Double-click on 'Setup Value' column to edit value (it will be auto-saved). Double-click on 'Notes' to annotate your update."))
    
  }
  
  removeModal()
  
})


observeEvent(input$server_datasets_review_flags__view_check_setup, {
  
  selected_indicator_flag_id <- as.numeric(input$action_indicator_flags_review)
  if (!isTruthy(selected_indicator_flag_id)) return(NULL)
  
  selected_indicator_check <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]
  if (empty(selected_indicator_check)) return (NULL)
  
  if (!"tabset_setup_program" %in% input$sidebarMenu)  {
    updateTabItems(session=session,
                   inputId="sidebarMenu",
                   selected="setup")
  }
  
  updateTabsetPanel(session=session,
                    inputId="tabset_setup_program",
                    selected="setup_checks")

  updateSelectizeInput(session=session,
                       inputId="ui_setup__checks_type_filter",
                       selected=selected_indicator_check$check_type)
  
  updateSelectizeInput(session=session,
                        inputId="ui_setup__checks_monitoring_filter",
                        selected="subscribed")
  
  updateSelectizeInput(session=session,
                       inputId="ui_setup__checks_type_filter",
                       selected=selected_indicator_check$check_type)
  
  removeModal()
  
})

observeEvent(input$server_datasets_review_flags__view_check_setup_current, {
  
  selected_indicator_flag_id <- as.numeric(input$action_indicator_flags_review)
  if (!isTruthy(selected_indicator_flag_id)) return(NULL)
  
  selected_indicator_check <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]
  if (empty(selected_indicator_check)) return (NULL)
  
  if (!"tabset_setup_program" %in% input$sidebarMenu)  {
    updateTabItems(session=session,
                   inputId="sidebarMenu",
                   selected="setup")
  }
  
  updateTabsetPanel(session=session,
                    inputId="tabset_setup_program",
                    selected="setup_checks")
  
  updateSelectizeInput(session=session,
                       inputId="ui_setup__checks_type_filter",
                       selected="")
  
  updateSelectizeInput(session=session,
                       inputId="ui_setup__checks_monitoring_filter",
                       selected="")
  
  updateSelectizeInput(session=session,
                       inputId="ui_setup__checks_type_filter",
                       selected="")

  updateTextInput(session=session,
                       inputId="ui_setup__checks_search_filter",
                       value=selected_indicator_check$check_formula_title)
  
  removeModal()
  
})

#Action button: go to dashboard.  If flag applies to a calculated indicator, import parameters, too
observeEvent(input$action_review_indicator_flags_view_dashboard, {
  
  import <- IMPORT_SELECTED()
  
  if (empty(import)) return(NULL)
  
  selected_indicator_flag_id <- as.character(input$action_indicator_flags_review)
  if (!isTruthy(selected_indicator_flag_id)) return(NULL)
  
  indicator_flag <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]
  if (empty(indicator_flag)) return (NULL)

  #for flags that reference the indicator explicitly in the message (many do) but especially for rsf_X_reporting flags
  #and for missing_term or indicator_not_found flags, to support setting these values.
  evaluations <- SERVER_DATASETS_REVIEW_FLAGS_db_EVALUATION_DETAILS(unlist(indicator_flag$evaluation_ids)) #This is a bit inefficient
  message_references <- lapply(RSF_INDICATORS()$indicator_name,
         function(ind,messages) {
           if (any(grepl(ind,messages))) { ind }
         },
         messages=unlist(evaluations$check_message))
  
  message_references <- unique(unlist(message_references))
  
  
  flagged_indicator_id <- unique(indicator_flag$indicator_id)
  flagged_indicator_check_id <- unique(indicator_flag$indicator_check_id)

  
  check_indicator_ids <- DBPOOL %>% dbGetQuery("
    select unnest(formula_indicator_ids) as indicator_id 
    from p_rsf.indicator_check_formulas 
    where check_formula_id = $1::int",
    params=list(indicator_flag$check_formula_id))
  
  for_indicator_names <- RSF_INDICATORS()[indicator_id==flagged_indicator_id,indicator_name]
  for_indicator_names <- c(":include:IDs",for_indicator_names)
  
  if (isTruthy(as.numeric(indicator_flag$indicator_formula_id))) for_indicator_names <- c(for_indicator_names,":expand:calculations-shallow")
  if (!empty(check_indicator_ids)) {
    for_indicator_names <- c(for_indicator_names,
                             RSF_INDICATORS()[indicator_id %in% check_indicator_ids$indicator_id,indicator_name])
  }
  if (length(message_references)) {
    for_indicator_names <- c(for_indicator_names,
                             message_references)
  }
  
  dashboard_parameters <- SERVER_DASHBOARD_RUN_OPTIONS_INIT
  #dashboard_parameters$flags_filter <- "any"
  #dashboard_parameters$flags_display <- "active"
  dashboard_parameters$format_unchanged <- "black"
  
  dashboard_parameters$format_pivot <- "DATA"
  
  if (length(flagged_entities <- unique(evaluations$pfcbl_name))) {
    dashboard_parameters$name_filter <- trimws(gsub("^[a-z]+:","",flagged_entities)) #dashbaord name filter extracts the "loan:" "borrower:" etc from pfcbl name
  }
    
  for_facility_sys_names <- SELECTED_PROGRAM_FACILITIES_LIST()[rsf_facility_id %in% import$rsf_facility_id,
                                                             rsf_pfcbl_id]
  

  SERVER_DASHBOARD_DO_LOAD(for_facility_sys_names=for_facility_sys_names,
                           for_indicator_names=for_indicator_names,
                           for_asof_dates=import$reporting_asof_date,
                           dashboard_parameters=dashboard_parameters,
                           do_run=TRUE)
})

observeEvent(input$action_review_indicator_flags_audit_indicator, {
  
  
  selected_indicator_flag_id <- input$action_indicator_flags_review
  import <- IMPORT_SELECTED()
  #browser()
  if (!isTruthy(selected_indicator_flag_id)) return(NULL)
  flag_selected <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]
  review_indicator_id <- as.numeric(flag_selected$indicator_id)
  
  if (!isTruthy(review_indicator_id)) return (NULL)
  
  show_modal_indicator_review(rsf_pfcbl_id=import$import_rsf_pfcbl_id,
                              review_asof_date=import$reporting_asof_date,
                              review_indicator_id=review_indicator_id)
  
},ignoreInit = TRUE)

observeEvent(input$action_review_indicator_flags_audit_check, {
  
  
  selected_indicator_flag_id <- input$action_indicator_flags_review
  import <- IMPORT_SELECTED()
  
  if (!isTruthy(selected_indicator_flag_id)) return(NULL)
  flag_selected <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id==selected_indicator_flag_id]
  review_check_formula_id <- as.numeric(flag_selected$check_formula_id)
  if (!isTruthy(review_check_formula_id)) return (NULL)
  
  show_modal_server_admin_checks_review(rsf_pfcbl_id=import$import_rsf_pfcbl_id,
                                        review_asof_date=import$reporting_asof_date,
                                        review_check_formula_id=review_check_formula_id)
  
},ignoreInit = TRUE)

#saves bulk comments and status for all flags of same type on this _indicator_
observeEvent(input$action_indicator_flags_review_save, {
  
  selected_evaluation_ids <- INDICATOR_FLAGS_SELECTED_EVALUATION_IDS()
  
  if (!isTruthy(selected_evaluation_ids)) return(showNotification(type="error",
                                                                  h2("Nothing is checked to update, nothing to save. Please check an item to update; or select cancel to close the window")))
  
  check_status_comment_updated <- input$indicator_flags_status_message
  check_status_updated <- input$indicator_flags_status
  
  if (!isTruthy(check_status_comment_updated)) return (showNotification(type="error",
                                                                        h2("A status comment is required to update flag status")))
  
  if (!isTruthy(check_status_updated) || 
      !check_status_updated %in% c("active",   #STANDARD
                                   "resolved", #STANDARD  
                                   "applyflag",   #Applies assigned flags on the check
                                   "removeflag"  #Removes any flags on the check
                                   )) {    
    return (showNotification(type="error",h2("Invalid status selected.")))
  } 
  
  if (isTruthy(selected_evaluation_ids) & length(selected_evaluation_ids) > 0) {
    #browser()
    #Update the flags -- and set "reverts" to be "resolved" as they'll be subsequently deleted.
   
      withProgress(message="Saving updates...",value=0.25, {
      
        update_flags <- IMPORT_FLAGS_SELECTED()[evaluation_id %in% selected_evaluation_ids,
                                                .(evaluation_id,
                                                 indicator_id,
                                                 indicator_check_id,
                                                 check_class,
                                                 indicator_flag_id,
                                                 data_sys_flags,
                                                 data_flag_value)]
        
        
        incProgress(amount=0.5,message="Uploading to database...")
        
        if (!empty(update_flags)) {

          update_flags[,csu:=check_status_updated]
          update_flags[,`:=`(check_status_updated=fcase(csu=="active","active",
                                                        csu=="resolved","resolved",
                                                        csu=="applyflag","resolved",
                                                        csu=="removeflag","active"),
                             check_status_comment_updated=check_status_comment_updated,
                             
                             data_sys_flags=fcase(csu=="active",as.numeric(NA),     #no change
                                                  csu=="resolved",as.numeric(NA),   #no change
                                                  csu=="applyflag",as.numeric(data_flag_value), #change!
                                                  csu=="removeflag",as.numeric(0)))]            #change!
          

          update_flags <- update_flags[,.(evaluation_id,
                                          indicator_check_id,
                                          check_class,
                                          check_status_updated,
                                          check_status_comment_updated,
                                          data_sys_flags=data_sys_flags)]
          
          saved <- tryCatch({
            saved <-  DBPOOL %>% db_data_update_flags(user_id=USER_ID(),  
                                                      flags=update_flags)
          },error = function(e) {
            showNotification(duration=NULL,ui=h3("This update could not be saved: ",conditionMessage(e)))
          },warning = function(w) {
            showNotification(duration=NULL,ui=h3("This update could not be saved: ",conditionMessage(w)))
          })
          
                   
        }
        
        incProgress(amount=1.0,message="Completed")
      })
    }

  if (check_status_updated %in% c("applyflag","removeflag")) {
    import <- IMPORT_SELECTED()
    #Set the overwritten data point do manual overwrite
    
    error <- tryCatch({
      withProgress(message="Recalculating...",value=0.25, {
      progress_status_message <- function(class,...) {
        dots <- list(...)
        dots <- paste0(unlist(dots),collapse=" ")
        incProgress(amount=0,
                    message=paste0("Recalculating affected data: ",dots))
      }
      
      incProgress(amount=0.25,message="Recalculating data...")
      
      DBPOOL %>% rsf_program_calculate(rsf_indicators=RSF_INDICATORS(),
                                       rsf_pf_id=import$import_rsf_pfcbl_id,
                                       for_import_id=import$import_id,
                                       maximum_computation_date=import$reporting_asof_date,
                                       status_message=progress_status_message,
                                       CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT)
    })
      NULL
    },
    error=function(e) { conditionMessage(e) },
    warning=function(w) { conditionMessage(w) })
    
    if (!is.null(error)) {
      showNotification(type="warning",
                       ui=h3(paste0("Pending calculations were found,",
                                    "but calculations were unable to complete because:\n",
                                    error,"\n",
                                    "Therefore results may be incomplete.")))
    }
    
    error <- tryCatch({
      withProgress(message="Rechecking...",value=0.25, {
      
      progress_status_message <- function(class,...) {
        dots <- list(...)
        dots <- paste0(unlist(dots),collapse=" ")
        incProgress(amount=0,
                    message=paste0("Rechecking affected data: ",dots))
      }
      
      incProgress(amount=0.25,message="Rechecking data...")
      DBPOOL %>% rsf_program_check(rsf_indicators=RSF_INDICATORS(),
                                   rsf_pf_id=import$import_rsf_pfcbl_id,
                                   for_import_id=import$import_id,
                                   check_consolidation_threshold=NA,
                                   maximum_computation_date=import$reporting_asof_date,
                                   CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT,
                                   status_message=progress_status_message)
    })
      NULL
    },
    error=function(e) { conditionMessage(e) },
    warning=function(w) { conditionMessage(w) })
    
    if (!is.null(error)) {
      showNotification(type="warning",
                       ui=h3(paste0("Pending calculations were found,",
                                    "but calculations were unable to complete because:\n",
                                    error,"\n",
                                    "Therefore results may be incomplete.")))
    }
  }
    
  IMPORT_LIST__REFRESH_ON_FOCUS(TRUE)
  IMPORT_FLAGS_SELECTED__REFRESH(IMPORT_FLAGS_SELECTED__REFRESH()+1)
  INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(c()) #NA is intentional and different from c()
  removeModal()
})

observeEvent(input$action_indicator_flags__setup_check_subscription, {
  
  ids <- input$action_indicator_flags__setup_check_subscription
  if (!isTruthy(ids)) return (NULL)

  #paste0(evaluation_id,"-",rsf_pfcbl_id,"-",check_formula_id),
  ids <- suppressWarnings(as.numeric(trimws(unlist(strsplit(ids,split="-")))))
  
  if (!all(is.numeric(ids))) return (NULL)


  # subscription_status <- DBPOOL %>% db_program_toggle_check_subscription(rsf_pfcbl_id=ids[2],
  #                                                 check_formula_id=ids[3],
  #                                                 user_id=USER_ID())
  status <- DBPOOL %>% dbGetQuery("select check_status from p_rsf.rsf_data_checks rdc where rdc.evaluation_id = $1::int",params=list(ids[1]))
  set_status <- !status$check_status=="active"

  #Instead of toggling the check, setting subscription status equal to the toggle of check status being active  
  subscription_status <- DBPOOL %>% dbGetQuery("
     insert into p_rsf.rsf_setup_checks(rsf_pfcbl_id,
                                        check_formula_id,
                                        indicator_check_id,
                                        rsf_program_id,
                                        rsf_facility_id,
                                        is_subscribed,
                                        is_auto_subscribed,
                                        auto_subscribed_by_reporting_cohort_id,
                                        subscription_comments,
                                        comments_user_id)
    select
      ids.rsf_pf_id,
      icf.check_formula_id,
      icf.indicator_check_id,
      ids.rsf_program_id,
      ids.rsf_facility_id,
      $4::bool as is_subscribed,
      false as is_auto_subscribed,
      NULL as auto_subscribed_by_reporting_cohort_id,
      case when not $2::bool is false then concat('Unsubscribed by ',coalesce(vai.users_name,'UNKNOWN'),' on ',now()::date)
           else concat('Subscribed by ',vai.users_name,' on ',now()::date) end as subscription_comments,
      $3::text as comments_user_id
    from p_rsf.rsf_pfcbl_ids ids
    inner join p_rsf.indicator_check_formulas icf on icf.check_formula_id = $2::int
    left join p_rsf.view_account_info vai on vai.account_id = $3::text
    where ids.rsf_pfcbl_id = $1::int
    on conflict(rsf_pfcbl_id,check_formula_id)
    do update
    set is_subscribed = EXCLUDED.is_subscribed,
        indicator_check_id = EXCLUDED.indicator_check_id,
        is_auto_subscribed = EXCLUDED.is_auto_subscribed,
        auto_subscribed_by_reporting_cohort_id = EXCLUDED.auto_subscribed_by_reporting_cohort_id,
        subscription_comments = concat(rsf_setup_checks.subscription_comments,'\n',EXCLUDED.subscription_comments),
        comments_user_id = EXCLUDED.comments_user_id
    returning is_subscribed",
                       params=list(ids[2],
                                   ids[3],
                                   USER_ID(),
                                   as.character(set_status)))
  
 
  dbExecute(DBPOOL," 
            update p_rsf.rsf_data_checks rdc
            set check_status = case when $2::bool is true then 'active' else 'resolved' end,
                check_status_comment = 'Resolved: By setting check subscription to ' || upper($2::text),
                check_status_user_id = $3::text,
                status_time = now()::timestamptz
            where rdc.evaluation_id = $1::int",
            params=list(ids[1],
                        as.character(subscription_status$is_subscribed),
                        USER_ID()))
  
  IMPORT_LIST__REFRESH_ON_FOCUS(TRUE)
  IMPORT_FLAGS_SELECTED__REFRESH(IMPORT_FLAGS_SELECTED__REFRESH()+1)
  INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(c()) #NA is intentional and different from c()
  removeModal()
 
})
#closes modal "view_data_flags_review"
observeEvent(input$action_indicator_flags_review_cancel, {
  INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(c()) #NA is intentional and different from c()
  removeModal()
})

# output$indicator_check_edit_setup__subscription_ui <- renderUI({
#   
#   #action_number <- as.numeric(input$indicator_check_edit_setup__action_submit) #force update on submit.
#   #if (empty(IMPORT_FLAGS_SELECTED_SUMMARY())) return (NULL)
#   
#   #config_indicator_flag <- IMPORT_FLAGS_SELECTED_SUMMARY()[indicator_flag_id== as.numeric(input$action_indicator_flags_review)][!is.na(check_formula_id)]
#   setup_check <- SERVER_DATASETS_REVIEW_FLAGS_SETUP_CHECK()
#   
#   # if (empty(config_indicator_flag)) {    
#   #   return (NULL)
#   # }
#   
#   # setup_check <- DBPOOL %>% dbGetQuery("
#   #   select
#   #     scs.is_subscribed::bool
#   #   from p_rsf.view_rsf_setup_check_subscriptions scs
#   #   where scs.rsf_pfcbl_id = $1::int
#   #     and scs.check_formula_id = $2::int",
#   # params=list(IMPORT_SELECTED()$import_rsf_pfcbl_id,
#   #             config_indicator_flag$check_formula_id))                 
#   
#   #setup_check <- SERVER_DATASETS_REVIEW_FLAGS_SETUP_CHECK()
#   
#   label <- ""
#   class <- ""
#   if (setup_check$is_subscribed==TRUE) {
#     label <- "Stop Checking Flag"
#     class <- "btn-primary btn-danger"
#   } else if (setup_check$is_subscribed==FALSE) {
#     label <- "Start Checking Flag"
#     class <- "btn-primary btn-success"
#   }
#   
#   actionButton(inputId="indicator_check_edit_setup__action_submit",
#                label=label,
#                class=class)
# })

#So far we only have evaluation_ids (so that large text comments/check messages aren't downloaded without need)
SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS <- eventReactive(SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS(), {
  
  
  evaluations <- SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS()
  INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(c())
  
  if (empty(evaluations)) return (NULL)
  
  evaluations <- evaluations[,
                             .(evaluation_id,check_class,check_status,rsf_pfcbl_id,check_is_system,check_name)]

  cohort_flag_details <- SERVER_DATASETS_REVIEW_FLAGS_db_EVALUATION_DETAILS(evaluations$evaluation_id)
  
  
  evaluations <- evaluations[cohort_flag_details,
                             on=.(evaluation_id),
                             nomatch=NULL]
  
  return (evaluations)
})

SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS_SELECTED <- eventReactive(list(SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS(),
                                                                                              input$indicator_flags_selected), {

  INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(c())                                                                                                
  evaluations <- SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS()
  
  if (empty(evaluations)) return (NULL)
  
  
  indicator_flags_selected <- req(input$indicator_flags_selected)

  #evaluations[,selected:=FALSE]
  
  if (any(indicator_flags_selected=="all",na.rm=T)) {
    #evaluations[,selected:=TRUE]
    INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(unique(evaluations$evaluation_id)) 
    
  } else if (any(indicator_flags_selected=="none",na.rm=T)) { 
    #evaluations[,selected:=FALSE]
    INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(c())                                                                                                
    
  } else {
    #evaluations[,selected := is_new_status]
    INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(unique(evaluations[is_new_status==TRUE,evaluation_id]))
    
  }
  
  evaluations[nchar(check_reporting_comment)==0,
              check_reporting_comment:=as.character(NA)]
  
  evaluations[nchar(check_status_comment)==0,
              check_status_comment:=as.character(NA)]
  
  evaluations[,
              check_status_comment:=fcase(!is.na(check_reporting_comment) & !is.na(check_status_comment),
                                          paste0("<b>[IFC Comment]</b> ",check_status_comment,
                                                 "<br>",
                                                 "<b>[CLIENT Comment]</b> ",check_reporting_comment),
                                          
                                          is.na(check_reporting_comment) & !is.na(check_status_comment),
                                          paste0("<b>[IFC Comment]</b> ",check_status_comment),
                                          
                                          !is.na(check_reporting_comment) & is.na(check_status_comment),
                                          paste0("<b>[IFC Comment]</b> {NONE}",
                                                 "<br>",
                                                 "<b>[CLIENT Comment]</b> ",check_reporting_comment),
                                          default="{MISSING}")]
  
  evaluations[,check_status_comment:=gsub("[[:cntrl:]]","<br>",check_status_comment)]
  evaluations[,check_message:=gsub("[[:cntrl:]]","<br>",check_message)]
      
 
  
  return (evaluations)
  
}) 


SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS_FILTERED <- eventReactive(list(SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS_SELECTED(),
                                                                                              input$indicator_flags_status_filter), {
  
  evaluations <- SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS_SELECTED()
  
  if (empty(evaluations)) return (NULL)
  
  indicator_flags_status_filter <- req(input$indicator_flags_status_filter)
  if (indicator_flags_status_filter %in% c("Active","Resolved","New")) {
    
    if (indicator_flags_status_filter=="Active") {
      evaluations <- evaluations[check_status=="active"]
    } else if (indicator_flags_status_filter=="Resolved") {
      evaluations <- evaluations[check_status=="resolved"]
    } else if (indicator_flags_status_filter=="New") {
      evaluations <- evaluations[is_new_status==TRUE]
    }
  }
  
  INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(intersect(INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(),
                                                    evaluations$evaluation_id)) 
  
  return (evaluations)
  
})

output$server_datasets_review_flags_dataset <- DT::renderDataTable({
  

  evaluations <- SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS_DETAILS_FILTERED() #SERVER_DATASETS_REVIEW_FLAGS_SELECTED_FLAG_EVALUATIONS()[,.(evaluation_id,check_class,check_status,rsf_pfcbl_id)]
  
  if (empty(evaluations)) {
    #INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(c())
    return (DT::datatable(data.frame(Error="This selection has no flags to display"),
                          rownames=FALSE,
                          fillContainer = TRUE,
                          options=list(
                            dom="t",
                            autoWidth=TRUE,
                            paging=FALSE
                          )))
  }
  
  selected_evaluation_ids <- isolate({ INDICATOR_FLAGS_SELECTED_EVALUATION_IDS() }) #we don't want to refresh on selection  
  
  evaluations[,
              apply_html:=paste0("<input type='checkbox' name='apply_flag_actions' id='",paste0("flag_",evaluation_id),"' value=",evaluation_id," onmousedown='event.stopPropagation();' ",
                                 ifelse((evaluation_id %in% selected_evaluation_ids), #"NEW" flags are those who've never had a comment will be auto-selected, else not.
                                        "checked=true ",
                                        ""),
                                 "onclick='Shiny.setInputValue(\"server_datasets_review_flags_selected\",",evaluation_id,",{priority:\"event\"})' />")]
  
  data_flags_view <- INDICATOR_FLAGS_SELECTED_SYS_FLAG_STATUS_VIEW() #We DO want to re-draw the table each menu select. This will affect column names
  
  
  defs <- list(list(className = 'dt-left', targets = c(0,1,2,3,4,5)),  #Zero-based targets
               list(className = 'dt-center', targets = c(6)))
  

  if (any(evaluations$check_is_system,na.rm=T)) {
    
    selected_check_name <- unique(evaluations$check_name)
    
    if (length(selected_check_name)==1) {
      
      if (selected_check_name=="sys_facility_missing_term") {
        
        #matches check_messages where the check_name and check_formula_title appear in the message
        evaluations[,evaluation_index:=1:.N]
        matches <- rbindlist(mapply(function(cn,ct,id) {
          mtch <- base::intersect(grep(cn,evaluations$check_message),
                                  grep(ct,evaluations$check_message))
          if (length(mtch)) { return (data.table(check_formula_id=id,evaluation_index=list(evaluations[mtch,evaluation_index])))
          } else { return (NULL) }
        },cn=RSF_CHECK_FORMULAS()$check_name,
          ct=RSF_CHECK_FORMULAS()$check_formula_title,
          id=RSF_CHECK_FORMULAS()$check_formula_id))
        
        if (!empty(matches)) {
          
          
          matches <- matches[,.(evaluation_index=unlist(evaluation_index,recursive=F)),
                  by=.(check_formula_id)]
          evaluations[matches,
                      check_message:=paste0("<div>",
                                            check_message,". If this check is ",
                                            paste(fifelse(test=(check_status=='active'),
                                                          yes="NOT APPLICABLE",
                                                          no="EXPECTED"),
                                                  " for ",SELECTED_PF_NAME(),
                                                  "Click here to <a href='#' ",
                                                  " onclick=\"Shiny.setInputValue('action_indicator_flags__setup_check_subscription','",
                                                  paste0(evaluation_id,"-",rsf_pfcbl_id,"-",i.check_formula_id),
                                                  "',{priority:'event'})\">",
                                                  fifelse(test=(check_status=='active'),
                                                          yes="STOP, Discontinue & Remove this check",
                                                          no="Re-START running this check"),
                                                  "<i class='fa-solid fa-arrows-rotate'></i></a>"),
                                            "</div>"),
                      on=.(evaluation_index)]
        }

        matches <- NULL
        matches <- grep("Enter value for|Edit Term",evaluations$check_message,ignore.case=T)
                               
        if (length(matches)) {
          
       
          evaluations[matches,
                      check_message:=gsub("Enter value for|Edit Term",
                                          
                                          
                                          paste("<a href='#' ",
                                                " onclick=\"Shiny.setInputValue('action_indicator_flags__setup_indicator',",
                                                as.numeric(Sys.time()),
                                                ",{priority:'event'})\">",
                                                "Edit Term <i class='fa-solid fa-screwdriver-wrench'></i></a>"),
                                          check_message,
                                          ignore.case=T)]
        }
      }
    }
  }
  
  
  
  if (data_flags_view %in% "revert") {
    
    reversions <- SERVER_DATASETS_REVIEW_FLAGS_REVERSIONS(evaluations$evaluation_id)
    
    evaluations <- evaluations[reversions,
                               on=.(evaluation_id),
                               nomatch=NULL]
    
    evaluations <- evaluations[,.(SYSID=paste0(rsf_pfcbl_id,":",evaluation_id),
                                  NAME=entity_name,
                                  Message=check_message,
                                  `System Value`=data_value,
                                  `Revert to Value`=revert_value,
                                  `Reported By`=sapply(users_name,format_name_abbreviation),
                                  Revert=apply_html)]
    
    #Just in case the join loses something that's checked, remove it so it won't secretly save.
    INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(intersect(INDICATOR_FLAGS_SELECTED_EVALUATION_IDS(),
                                                      evaluations$evaluation_id)) 
  
  } else {
    
    evaluations <- evaluations[,.(SYSID=paste0(rsf_pfcbl_id,":",evaluation_id),
                                  NAME=entity_name,
                                  Message=check_message,
                                  Comment=check_status_comment,
                                  Status=check_status,
                                  User=sapply(check_status_users_name,format_name_abbreviation),
                                  Apply=apply_html)]
  }
  
  setorder(evaluations,
           SYSID)
  
  DT::datatable(evaluations,
                rownames = FALSE,
                fillContainer=TRUE,
                height = "100%",
                escape = FALSE,
                options=list(
                  dom="t",
                  ordering=FALSE,  
                  paging=FALSE,
                  columnDefs=defs 
                )) #%>%  formatStyle(columns=c(0,1,4,5,6),whiteSpace="nowrap")
})

output$datasets_review_download_flags_action <- downloadHandler(
  filename = function() {
    
    import <- IMPORT_SELECTED()

    whentxt <- toupper(format(today(),format="%d%b"))
    fname <- import$source_name
    
    if (grepl("CHK\\d+{1,2}[A-Z]{3}",fname)) {
      fname <- gsub("CHK\\d+[A-Z]{3}","",fname)  
    }
    
    if (grepl("\\d+{1,2}[A-Z]{3}[^[:alnum:]]",fname)) {
      fname <- gsub("\\d+{1,2}[A-Z]{3}","",fname)
    }

    {
      
      if (grepl("v\\d+",fname,ignore.case = T)) {
        fname <- gsub("(v\\d+)",paste0(" - CHK",whentxt," \\1"),fname,ignore.case=T)
      } else {
        fname <- paste0(file_path_sans_ext(fname)," - CHK",whentxt,".",file_ext(fname))
      }
    }
    
    fname <- gsub("\\s+"," ",fname)
    fname <- gsub("\\s+\\.xlsx",".xlsx",fname)
    fname <- gsub("\\-\\s?\\-","-",fname)
    fname
    
  },
  content=function(file) {

    import <- IMPORT_SELECTED()
    download_facility <- SELECTED_PROGRAM_FACILITIES_LIST()[rsf_pfcbl_id==import$import_rsf_pfcbl_id]
    
    withProgress(message="Downloading file",value=0.5, {
      
      flags <- {
        
        flags <- IMPORT_FLAGS_SELECTED_SUMMARY()[,
                                                            .(pfcbl_category_rank,
                                                              check_rank,
                                                              indicator_id,
                                                              indicator_name,
                                                              formula_title,
                                                              check_formula_id,
                                                              indicator_check_id,
                                                              check_name,
                                                              check_type,
                                                              check_class,
                                                              check_formula_title,
                                                              evaluation_ids)]
        flags <- flags[,
                       .(evaluation_id=unlist(evaluation_ids,recursive=F)),
                       by=.(pfcbl_category_rank,
                            check_rank,
                            indicator_id,
                            indicator_name,
                            formula_title,
                            check_formula_id,
                            indicator_check_id,
                            check_name,
                            check_type,
                            check_class,
                            check_formula_title)]
        
        evaluations <- SERVER_DATASETS_REVIEW_FLAGS_db_EVALUATION_DETAILS(flags$evaluation_id)
        
        flags <- flags[evaluations,
                       on=.(evaluation_id),
                       nomatch=NULL]

        
        
        if (is.null(flags) || empty(flags)) flags <- data.table(evaluation_id=numeric(0),
                                                                entity_name=character(0),
                                                                rsf_pfcbl_id=numeric(0),
                                                                check_asof_date=as.Date(numeric(0)),
                                                                pfcbl_category_rank=numeric(0),
                                                                check_rank=numeric(0),
                                                                indicator_id=numeric(0),
                                                                indicator_name=character(0),
                                                                formula_title=character(0),
                                                                check_formula_id=numeric(0),
                                                                indicator_check_id=numeric(0),
                                                                check_name=character(0),
                                                                check_type=character(0),
                                                                check_class=character(0),
                                                                check_formula_title=character(0),
                                                                check_status=character(0),
                                                                check_stats_comment=character(0),
                                                                check_reporting_comment=character(0),
                                                                is_new_status=logical(0))
        
        #Because the IMPORT_FLAGS_SELECTED_SUMMARY filters the SUMMARY object only and the summary object contains all evaluation_ids as a list
        #regardless of the status.  So need to re-filter on the status selection.
        view_data_flags <- toupper(input$cohort_view_flagged_data)
        if (!isTruthy(view_data_flags)) view_data_flags <- ""
        if (view_data_flags=="ACTIVE") {
          flags <- flags[check_status=="active"]
        } else if (view_data_flags=="RESOLVED") {
          flags <- flags[check_status=="resolved"]
        } else if (view_data_flags=="NEW") {
          flags <- flags[is_new_status==TRUE]
        }
        
        setorder(flags,
                 pfcbl_category_rank,
                 check_rank,
                 entity_name,
                 check_type,
                 check_name)
      }
      
      if (empty(flags)) {
        showNotification(type="message",
                         ui=h3("There are no displayed flags to download: an empty sheet will be inserted for Current Flags"))
#        flags <- NULL
#        return (NULL)
      }
      
      wbflags <- NULL
      
      if (import$file_extension=="xlsx") {
        
        outpath <- DBPOOL %>% db_import_download_file(import_id=IMPORT_SELECTED()$import_id)
        
        if (!is.null(outpath)) {
          
          file.copy(from=outpath,
                    to=file,
                    overwrite = TRUE)
          
          if (file.exists(outpath)) file.remove(outpath)
        
          
          if (import$template_name=="IFC-QR-TEMPLATE2025") {
            
            
            lookup <- db_export_get_template(pool=DBPOOL,
                                             template_name="IFC-QR-TEMPLATE2025")
            
            wbflags <- parse_template_IFC_QR2025(pool=DBPOOL,
                                                 template_file=file,
                                                 template_lookup=lookup,
                                                 rsf_indicators=db_indicators_get_labels(DBPOOL),
                                                 return.insert_flags=flags,
                                                 return.next_date=NULL,
                                                 status_message = function(...) {},
                                                 CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT)
          
          
          
          } else {
      
            wbflags <- suppressWarnings(openxlsx2::wb_load(file=file))
            
            sheetSUMMARY <- grep("Summary",wb_get_sheet_names(wbflags),value=T,ignore.case=T)
            if (length(sheetSUMMARY) &&
                !empty(download_facility)) {
              sumdf <- wbflags$to_df(sheet=sheetSUMMARY,col_names=F,detect_dates = F)
              rsf_report <- NULL
              if (any(names(sumdf)=="B")) { rsf_report <- grep("RSF Quarterly|Rapport Trimestriel",sumdf$B,ignore.case = T) }
              if (length(rsf_report) && rsf_report[1] < 10) {
                rsf_report <- rsf_report[1]
                tojason <- wbflags$to_df(sheet=sheetSUMMARY,col_names=F,detect_dates = F,cols="B",rows=rsf_report,show_formula=T)
                if (!grepl("hyperlink",tojason,ignore.case = T)) {
                  wbflags$add_formula(sheet=sheetSUMMARY,
                                      dims=paste0("B",rsf_report),
                                      x=paste0('HYPERLINK("https://datanalytics-int.worldbank.org/rsf-prod/?',
                                               download_facility$id,
                                               '","',sumdf$B[rsf_report],'")'))
                }
              }
            }
            
            sheetCURRENTFLAGS <- "Current Flags"
            if (any(wbflags$sheet_names==sheetCURRENTFLAGS)) {
              
              #!important:
              #clean_sheet() does not clean tables.  So clean-up tables and this must happen FRIST
              #before clean_sheet removes the headers and leaves the tables object out of synch.
              existing_tables <- wbflags$get_tables(sheet=sheetCURRENTFLAGS)
              if (nrow(existing_tables) && length(existing_tables)) {
                existing_tables <- existing_tables$tab_name
                if (length(existing_tables)) {
                  for (tn in existing_tables) {
                    message(paste0(tn," already exists: removing from Current Flags"))
                    wbflags$remove_tables(sheet=sheetCURRENTFLAGS,
                                          table=tn,
                                          remove_data=FALSE)
                  }
                }
              }
              
              wbflags$clean_sheet(sheetCURRENTFLAGS)
              
              wbflags$worksheets[[which(wbflags$sheet_names==sheetCURRENTFLAGS)]][["sheetPr"]] <- xml_node_create(
                "sheetPr", 
                xml_children = xml_node_create(
                  "tabColor", 
                  xml_attributes = c(rgb = "FFFF0000")
                )
              )
              
            } else {
              
              wbflags$add_worksheet(sheet=sheetCURRENTFLAGS,
                                    zoom=80,
                                    tab_color=wb_color("purple"))
            }

            if (empty(flags)) {
              flags <- data.table(evaluation_id="",
                                  check_asof_date=import$reporting_asof_date,
                                  entity_name="",
                                  check_type="",
                                  check_class="",
                                  indicator_name="Nothing",
                                  check_formula_title="Nothing",
                                  check_name="Nothing",
                                  check_status="Nothing",
                                  check_message="There are no open issues for this dataset",
                                  check_status_comment="",
                                  check_reporting_comment="")
            }
            
            wbflags$add_data(sheet=sheetCURRENTFLAGS,
                                   dims="B5",
                                   col_names=TRUE,
                                   with_filter=TRUE,
                                   x=flags[,
                                           .(FLAGID=evaluation_id,
                                             DATE=check_asof_date,
                                             NAME=entity_name,
                                             type=check_type,
                                             class=check_class,
                                             CHECK=paste0(indicator_name,": ",ifelse(is.na(check_formula_title),check_name, #system checks only have a check_name
                                                                                     check_formula_title)),
                                             STATUS=check_status,
                                             MESSAGE=check_message,
                                             `IFC Comments`=ifelse(is.na(check_status_comment),"",trimws(check_status_comment)),
                                             `Client Comments`=ifelse(is.na(check_reporting_comment),"",trimws(check_reporting_comment)))])
            
            
            if (!empty(download_facility)) {
            wbflags$add_formula(sheet=sheetCURRENTFLAGS,
                                dims="A1",
                                x=paste0('HYPERLINK("https://datanalytics-int.worldbank.org/rsf-prod/?',
                                         download_facility$id,
                                         '","RSF FLAG REPORT Generated on: ',today(),'")'))
            } else {
              wbflags$add_data(sheet=sheetCURRENTFLAGS,
                               x=paste0("RSF FLAG REPORT Generated on: ",today()),
                               dims="A1")
            }
            
            wbflags$add_font(sheet=sheetCURRENTFLAGS,
                             dims="B5:K5",
                             size=11,
                             bold=TRUE,
                             color = wb_color(hex = "#FFFFFF"))
            
            wbflags$add_fill(
              sheet = sheetCURRENTFLAGS,
              dims="B5:K5",
              color = wb_color(hex = "#002060") 
            )
            
            wbflags$add_cell_style(sheet=sheetCURRENTFLAGS,
                                   dims=paste0("G6:G",nrow(flags)+5),
                                   wrap_text = TRUE) 
            
            wbflags$add_cell_style(sheet=sheetCURRENTFLAGS,
                                   dims=paste0("H6:H",nrow(flags)+5),
                                   wrap_text = TRUE) 
            
            wbflags$add_cell_style(sheet=sheetCURRENTFLAGS,
                                   dims=paste0("I6:I",nrow(flags)+5),
                                   wrap_text = TRUE) 
            
            wbflags$add_cell_style(sheet=sheetCURRENTFLAGS,
                                   dims=paste0("J6:J",nrow(flags)+5),
                                   wrap_text = TRUE) 
            
            #Don't have hyperlinks
            # wbflags$add_font(sheet=sheetCURRENTFLAGS,
            #                  dims=paste0("B6:B",nrow(flags)+5),
            #                  size=9,
            #                  color = wb_color(hex = "#0000FF"), 
            #                  underline = "single")
            
            wbflags$add_data_validation(sheet=sheetCURRENTFLAGS,
                                        dims=paste0("H6:H",nrow(flags)+5),
                                        type="list",
                                        value='"Review,Closed,Past Reporting Error"',
                                        allow_blank=FALSE)
            
            {
              
              wbflags$add_dxfs_style(name="checkStatusReview",
                                     font_color = wb_color(hex = "#006100"),
                                     bg_fill = wb_color(hex = "#C6EFCE"))
              
              wbflags$add_dxfs_style(name="checkStatusError",
                                     font_color = wb_color(hex = "#FFC7CE"),
                                     bg_fill = wb_color(hex = "#9C0006"))
              
              wbflags$add_dxfs_style(name="checkStatusClosed",
                                     font_color = wb_color(hex = "#333333"),
                                     bg_fill = wb_color(hex = "#E1E1E1"))
              
              wbflags$add_dxfs_style(name="checkClassCritical",
                                     font_color = wb_color(hex = "#F4CCCC"),
                                     bg_fill = wb_color(hex = "#800000"))
              
              wbflags$add_dxfs_style(name="checkClassError",
                                     font_color = wb_color(hex = "#FCE5CD"),
                                     bg_fill = wb_color(hex = "#CC0000"))
              
              wbflags$add_dxfs_style(name="checkClassWarning",
                                     font_color = wb_color(hex = "#FFF2CC"),
                                     bg_fill = wb_color(hex = "#ED7D31"))
              
              wbflags$add_dxfs_style(name="checkClassInfo",
                                     font_color = wb_color(hex = "#D9EAD3"),
                                     bg_fill = wb_color(hex = "#1155CC"))
              
            }
            
            wbflags$add_conditional_formatting(sheet=sheetCURRENTFLAGS,
                                               dims=paste0("H6:H",nrow(flags)+5),
                                               type = "containsText",
                                               rule="Review",
                                               style = "checkStatusReview")
            
            wbflags$add_conditional_formatting(sheet=sheetCURRENTFLAGS,
                                               dims=paste0("H6:H",nrow(flags)+5),
                                               type = "containsText",
                                               rule = "Closed",
                                               style = "checkStatusClosed")
            
            wbflags$add_conditional_formatting(sheet=sheetCURRENTFLAGS,
                                               dims=paste0("H6:H",nrow(flags)+5),
                                               type = "containsText",
                                               rule = "Past Reporting Error",
                                               style = "checkStatusError")
            
            
            wbflags$add_conditional_formatting(sheet=sheetCURRENTFLAGS,
                                               dims=paste0("F6:F",nrow(flags)+5),
                                               type = "containsText",
                                               rule = "critical",
                                               style = "checkClassCritical")
            
            wbflags$add_conditional_formatting(sheet=sheetCURRENTFLAGS,
                                               dims=paste0("F6:F",nrow(flags)+5),
                                               type = "containsText",
                                               rule = "error",
                                               style = "checkClassError")
            
            wbflags$add_conditional_formatting(sheet=sheetCURRENTFLAGS,
                                               dims=paste0("F6:F",nrow(flags)+5),
                                               type = "containsText",
                                               rule = "warning",
                                               style = "checkClassWarning")
            
            wbflags$add_conditional_formatting(sheet=sheetCURRENTFLAGS,
                                               dims=paste0("F6:F",nrow(flags)+5),
                                               type = "containsText",
                                               rule = "info",
                                               style = "checkClassInfo")
            
           
            wbflags$set_col_widths(sheet=sheetCURRENTFLAGS,
                                   cols=1+c(1,2,3,4,5,6,7,8,9,10), #Col B is +1 offset
                                   widths = c(12, #Flag ID/Link
                                              10, #check date 
                                              35, #entity name
                                              17, #check type
                                              10, #check class
                                              45, #check 
                                              9,  #status
                                              70, #Message
                                              70, #Comment
                                              70))#Response
            
           
            #Reorder current flags to position 3
            sorder <- which(wbflags$sheet_names==sheetCURRENTFLAGS)
            neworder <- c()
            if (length(wbflags$sheetOrder) <= 3) {
              neworder <- c(wbflags$sheetOrder[-sorder],sorder) #add to last
            } else {
              neworder <- wbflags$sheetOrder[-sorder]
              neworder <- c(neworder[1:2],
                            sorder,
                            neworder[3:length(neworder)]) #add to 3rd
            }

            wbflags$set_order(neworder)
            
            
            for (s in wbflags$get_sheet_names()) {
              
              wbflags$set_sheetview(sheet=s,
                                    tab_selected=as.numeric((s==sheetCURRENTFLAGS)))
            }
            
            wbflags$set_active_sheet(3)
            #wbflags$set_selected(sheet=3)
            wbflags$set_sheetview(sheet=sheetCURRENTFLAGS,
                                  top_left_cell = "A1")
            
            wbflags$freeze_pane(sheet=sheetCURRENTFLAGS,
                                first_active_row=6,
                                first_active_col="C")
            
          }
          
          openxlsx2::wb_save(wbflags,file=file,overwrite = T)
          #wbflags$save(file=file,overwrite=TRUE)
        }
      
      
      } else if (import$file_extension %in% c("pdf","txt")) {

        setorder(flags,
                 entity_name,
                 check_status,
                 indicator_name,
                 check_name,
                 check_formula_title,
                 check_class,
                 check_message)
        
        wbflags <- paste0(flags$entity_name,": ",
               flags$indicator_name,": ",ifelse(is.na(flags$check_formula_title),flags$check_name,flags$check_formula_title),
               " [",toupper(flags$check_status),":",flags$evaluation_id,"] [",flags$check_type,":",toupper(flags$check_class),"]\n",
               flags$check_message,"\n\n")
        
        writeLines(text=wbflags,
                   con=file)
        
      }
      
      incProgress(amount=1.0,message="Completed")
    })
  })


output$datasets_review_download_zeroversion_action <- downloadHandler(
  filename = function() {
    
    import <- IMPORT_SELECTED()
    whentxt <- toupper(format(today(),format="%d%b"))
    f <- import$source_name
    #f <- "#3 51197 - OTP Leasing - 1Q26 - v2.xlsx"
    #f <- "#3 51197 - OTP Leasing - 1Q26 - CHK18MAY v2.xlsx"
    if (grepl("CHK\\d+[A-Z]{3}[^[:alnum:]]",f)) {
      f <- gsub("^(.*CHK)(\\d+[A-Z]{3})([^[:alnum:]].*)$",paste0("\\1",whentxt,"\\3"),f,ignore.case = T)
      
      
      #f <- gsub("CHK(\\d+)",paste0("CHK",chk+1),f)
    } else {
      
      if (grepl("v\\d",f,ignore.case = T)) {
        f <- gsub("(v\\d+)",paste0(" - CHK",whentxt," \\1"),f)
      } else {
        f <- paste0(file_path_sans_ext(f)," - CHK",whentxt,".",file_ext(f))
      }
    }
    f <- gsub("\\s+"," ",f)
    f <- gsub("\\s+\\.xlsx",".xlsx",f)
    f <- gsub("\\-\\s?\\-","-",f)
  },
  content=function(file) {
    
    import <- IMPORT_SELECTED()
    withProgress(message="Downloading file",value=0.5, {
      
      flags <- {
        flags <- IMPORT_FLAGS_SELECTED_SUMMARY()[,
                                                          .(pfcbl_category_rank,
                                                            check_rank,
                                                            indicator_id,
                                                            indicator_name,
                                                            formula_title,
                                                            check_formula_id,
                                                            indicator_check_id,
                                                            check_name,
                                                            check_type,
                                                            check_class,
                                                            check_formula_title,
                                                            evaluation_ids)]
        flags <- flags[,
                       .(evaluation_id=unlist(evaluation_ids,recursive=F)),
                       by=.(pfcbl_category_rank,
                            check_rank,
                            indicator_id,
                            indicator_name,
                            formula_title,
                            check_formula_id,
                            indicator_check_id,
                            check_name,
                            check_type,
                            check_class,
                            check_formula_title)]
        
        evaluations <- SERVER_DATASETS_REVIEW_FLAGS_db_EVALUATION_DETAILS(flags$evaluation_id)
        
        flags <- flags[evaluations,
                       on=.(evaluation_id),
                       nomatch=NULL]
        
        
        
        if (is.null(flags) || empty(flags)) flags <- data.table(evaluation_id=numeric(0),
                                                                entity_name=character(0),
                                                                rsf_pfcbl_id=numeric(0),
                                                                check_asof_date=as.Date(numeric(0)),
                                                                pfcbl_category_rank=numeric(0),
                                                                check_rank=numeric(0),
                                                                indicator_id=numeric(0),
                                                                indicator_name=character(0),
                                                                formula_title=character(0),
                                                                check_formula_id=numeric(0),
                                                                indicator_check_id=numeric(0),
                                                                check_name=character(0),
                                                                check_type=character(0),
                                                                check_class=character(0),
                                                                check_formula_title=character(0),
                                                                check_status=character(0),
                                                                check_stats_comment=character(0),
                                                                is_new_status=logical(0))
        
        #Because the IMPORT_FLAGS_SELECTED_SUMMARY filters the SUMMARY object only and the summary object contains all evaluation_ids as a list
        #regardless of the status.  So need to re-filter on the status selection.
        view_data_flags <- toupper(input$cohort_view_flagged_data)
        if (!isTruthy(view_data_flags)) view_data_flags <- ""
        if (view_data_flags=="ACTIVE") {
          flags <- flags[check_status=="active"]
        } else if (view_data_flags=="RESOLVED") {
          flags <- flags[check_status=="resolved"]
        } else if (view_data_flags=="NEW") {
          flags <- flags[is_new_status==TRUE]
        }
        
        setorder(flags,
                 pfcbl_category_rank,
                 check_rank,
                 entity_name,
                 check_type,
                 check_name)
      }
      
      if (empty(flags)) {
        showNotification(type="message",
                         ui=h3("There are no displayed flags to download: an empty sheet will be inserted for Current Flags"))
        #        flags <- NULL
        #        return (NULL)
      }
      
      wbflags <- NULL
      
      if (import$file_extension=="xlsx") {
        
        outpath <- DBPOOL %>% db_import_download_file(import_id=IMPORT_SELECTED()$import_id)
        
        if (!is.null(outpath)) {
          
          file.copy(from=outpath,
                    to=file,
                    overwrite = TRUE)
          
          if (file.exists(outpath)) file.remove(outpath)
          
          
          if (import$template_name=="IFC-QR-TEMPLATE2025") {
            
            lookup <- db_export_get_template(pool=DBPOOL,
                                             template_name="IFC-QR-TEMPLATE2025")
            
            wbflags <- parse_template_IFC_QR2025(pool=DBPOOL,
                                                 template_file=file,
                                                 template_lookup=lookup,
                                                 rsf_indicators=db_indicators_get_labels(DBPOOL),
                                                 return.insert_flags=flags,
                                                 return.next_date=NULL,
                                                 status_message = function(...) {},
                                                 CALCULATIONS_ENVIRONMENT=CALCULATIONS_ENVIRONMENT)
            
            
            
          } else {
            
            wbflags <- suppressWarnings(openxlsx2::wb_load(file=file))
            
            if (any(wbflags$sheet_names=="Current Flags")) {
              wbflags$remove_worksheet(sheet="Current Flags")
            }
            wbflags$add_worksheet(sheet="Current Flags")
            sorder <- which(wbflags$sheet_names=="Current Flags")
            wbflags$set_order(c(sorder,wbflags$sheetOrder[-sorder]))
            wbflags$add_data_table(sheet="Current Flags",
                                   table_name="RSF_current_flags",
                                   dims="B1",
                                   x=flags[,
                                           .(FLAGID=evaluation_id,
                                             CHECK_DATE=check_asof_date,
                                             NAME=entity_name,
                                             type=check_type,
                                             class=check_class,
                                             MESSAGE=check_message,
                                             CHECK=paste0(indicator_name,": ",ifelse(is.na(check_formula_title),check_name, #system checks only have a check_name
                                                                                     check_formula_title)),
                                             STATUS=check_status,
                                             comment=check_status_comment,
                                             user=check_status_users_name)])
            wbflags$set_active_sheet(sheet="Current Flags")
            wbflags$set_col_widths(sheet="Current Flags",
                                   cols=c(1,2,3,4,5,6,7,8,9,10),
                                   widths = c(10,
                                              13, #check date 
                                              35, #entity name
                                              17, #check type
                                              10, #check class
                                              90, #check message
                                              90, #check
                                              10,
                                              10,
                                              10))
            
          }
          
          openxlsx2::wb_save(wbflags,file=file,overwrite = T)
          #wbflags$save(file=file,overwrite=TRUE)
        }
        
        
      } else if (import$file_extension %in% c("pdf","txt")) {
        
        setorder(flags,
                 entity_name,
                 check_status,
                 indicator_name,
                 check_name,
                 check_formula_title,
                 check_class,
                 check_message)
        
        wbflags <- paste0(flags$entity_name,": ",
                          flags$indicator_name,": ",ifelse(is.na(flags$check_formula_title),flags$check_name,flags$check_formula_title),
                          " [",toupper(flags$check_status),":",flags$evaluation_id,"] [",flags$check_type,":",toupper(flags$check_class),"]\n",
                          flags$check_message,"\n\n")
        
        writeLines(text=wbflags,
                   con=file)
        
      }
      
      #catch-all 
      # if (is.null(wbflags)) {
      #   
      #   wbflags <- openxlsx2::wb_workbook(creator="RSF Jason")
      #   wbflags$add_worksheet(sheet="Current Flags")
      #   wbflags$add_data_table(sheet="Current Flags",
      #                          table_name="RSF_current_flags",
      #                          x=flags[,
      #                                  .(FLAGID=evaluation_id,
      #                                    CHECK_DATE=check_asof_date,
      #                                    NAME=entity_name,
      #                                    type=check_type,
      #                                    class=check_class,
      #                                    MESSAGE=check_message,
      #                                    CHECK=paste0(indicator_name,": ",ifelse(is.na(check_formula_title),check_name, #system checks only have a check_name
      #                                                                            check_formula_title)),
      #                                    STATUS=check_status,
      #                                    comment=check_status_comment,
      #                                    user=check_status_users_name)])
      #   
      #   wbflags$set_active_sheet(sheet="Current Flags")
      #   wbflags$set_col_widths(sheet="Current Flags",
      #                          cols=c(1,2,3,4,5,6,7,8,9,10),
      #                          widths = c(10,
      #                                     13, #check date 
      #                                     35, #entity name
      #                                     17, #check type
      #                                     10, #check class
      #                                     90, #check message
      #                                     90, #check
      #                                     10,
      #                                     10,
      #                                     10))
      #   wbflags$save(file=file,
      #                overwrite=TRUE)
      # }
      
      
      
      
      
      incProgress(amount=1.0,message="Completed")
    })
  })

