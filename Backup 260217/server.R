shinyServer(function(input, output, session) {
  
  #GLMApps 2025-10-24 Start ###############################
  # â ADD THIS RIGHT HERE â just after server starts
  output$db_connection_info <- renderPrint({
    list(
      DB_HOST = Sys.getenv("DB_HOST")
    )
  })
  #GLMApps 2025-10-24 End ###############################
  
  credentials <- suppressWarnings(tbl(pool,"my_table")) %>% select(user, password, admin, updated_password) %>% data.frame()
  credentials$admin = as.logical(credentials$admin)
  credentials$updated_password = as.logical(credentials$updated_password)
  credentials = data.frame(credentials)
  
  #credentials$is_hashed_password = 0
  #create_db(
    #credentials_data = credentials,
    #s
    # passphrase = "passphrase_wihtout_keyring"
  #)"2024-09-07
  
  res_auth <- secure_server(check_credentials = check_credentials(credentials))
  creds_reactive <- reactive({
    reactiveValuesToList(res_auth)
    
  })
  
  
# call the logout module with reactive trigger to hide/show
  ###### 
  ##logout_init <- callModule(shinyauthr::logoutServer, 
                            ##id = "logout", 
                            ##active = reactive(credentials()$user_auth))
  
  # call login module supplying data frame, user and password cols
  # and reactive trigger
  ##credentials <- callModule(shinyauthr::loginServer, 
                            ##id = "login", 
                            ##data = user_base,
                            ##user_col = user,
                            ##pwd_col = password,
                            ##log_out = reactive(logout_init()))
  
  # pulls out the user information returned from login module
  #user_data <- reactive({credentials()$info})
  ######
  

    # call login module supplying data frame,
    # user and password cols and reactive trigger
  

#Functions  
####### 
  
  
output$auth_output <- renderPrint({
    ##reactiveValuesToList(res_auth)$user
    reactiveValuesToList(res_auth)$user
    #creds_reactive()$admin
    #reactiveValuesToList(res_auth)$admin
    #credentials_data$password
  })

observe({ 
if (length(reactiveValuesToList(res_auth)) != 0) {
if (reactiveValuesToList(res_auth)$updated_password == FALSE)  {
  vals <- reactiveValues(txt = NULL)
      # Create modal
      popupModal <- function(failed = FALSE) {
        modalDialog(
          textInput("txt", "update password"),
          if (failed)
            div(tags$b("Not good enough", style = "color: red;")),
          footer = tagList(
            #modalButton("Cancel"),
            actionButton("ok1", "OK")
          )
        )
      }
      # Show modal when button is clicked.
      showModal(popupModal())
      observeEvent(input$ok1, {
        if (!is.null(input$txt)) {
          #vals$txt <- input$txt
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE my_table set updated_password = 1, password = "', input$txt,'" WHERE user = "',reactiveValuesToList(res_auth)$user,'"') 
          dbEscapeStrings(conn,sql)
          dbSendQuery(conn,sql)
          poolReturn(conn)
          removeModal()
          credentials <- suppressWarnings(tbl(pool,"my_table")) %>% select(user, password, admin, updated_password) %>% data.frame()
          credentials$admin = as.logical(credentials$admin)
          credentials$updated_password = as.logical(credentials$updated_password)
          #create_db(
            #credentials_data = credentials,
            #sqlite_path = "database.sqlite", # will be created
            #passphrase = NULL
            # passphrase = "passphrase_without_keyring"
          #)
          
        } else {
          showModal(popupModal(failed = TRUE))
        }
      })
      
      # Print inputted text
      output$print <- renderPrint({
        if (is.null(vals$txt))
          "No data selected"
        else
          vals$txt
      })
}
}
})



#observeEvent(input$val1,{cat("triggered when input$val1 changes)")})

  deleteVisit = function (var_Table, sql, v_aim = "", generateTable, var_caption) {
    table_last_clicked = paste0(var_Table,"_row_last_clicked")
    var_deleteID = input[[table_last_clicked]]
    generateTableFun <- match.fun(generateTable)
    if (length(var_deleteID) > 0) {
      #v_aim = input$searchTextBox
      #sql = paste0("SELECT t3.name, t1.visit_id, t1.report  FROM visit_reports t1  INNER JOIN visits t2 on t2.visit_id = t1.visit_id INNER JOIN farmList t3 on t2.farm_id = t3.farm_id ORDER BY visit_id DESC")
      conn <- poolCheckout(pool)
      if (v_aim == "") {
        delete_id = (dbGetQuery(conn, sql) %>% pull(visit_id))[as.numeric(var_deleteID)]
      } else {
        delete_id = (dbGetQuery(conn, sql) %>% filter(str_detect(report, v_aim)) %>% pull(visit_id))[as.numeric(var_deleteID)]
      }
      if (!is.na(delete_id)) {
        showModal(modalDialog(
          title = "Delete submission",
          paste0("you are about to permanently delete visit ", delete_id),
          footer = tagList(
            modalButton("Dismiss"),
            actionButton("ok2", "OK",style = "color:white;background-color: red;")
          )
        ))
        observeEvent(input$ok2,{
          conn <- poolCheckout(pool)
          dbSendQuery(conn, paste0("DELETE FROM visits WHERE visit_id = ", delete_id))
          poolReturn(conn)
          output[[var_Table]] = renderDT({
            #validate(
            #need(input$searchTextBox != "","please select a search phrase")
            #)
            if (v_aim == "") {
              mm = generateTableFun() %>% arrange(desc(visit_id))
            } else {
              mm = generateTableFun() %>% filter(str_detect(report, v_aim)) %>% arrange(desc(visit_id))
            }
            mm},selection = 'single',rownames = FALSE,
            options = list(scrollY = 700,
                           paging = FALSE,
                           initComplete = JS("function(settings, json) {",
                                             "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                           )
            ), 
            caption = htmltools::tags$caption(
              style = 'caption-side: top; text-align: left; color:black; font-weight: bold; font-size: 18px;',
              var_caption))
          removeModal()
        },ignoreInit = TRUE)
      }
    }
  }

  trim <- function (x) gsub("^\\s+|\\s+$", "", x)
  
  convertToGroup <- function(x, addDate = TRUE) {
    inFile <- input$file1
    if (!is.null(inFile)) {
      wdsFoo = read.csv(inFile$datapath, stringsAsFactors = F)
      x = data.frame(x, row.names = NULL)
      if (names(wdsFoo)[3] == "date2") {
        mm = tbl(pool, "farmList") %>% filter(vet_code == "Peddars") %>% select(name, slap_mark) %>% data.frame()
        for (i in 1:nrow(mm)) {
          #wdsFoo = wdsFoo %>% mutate(name = ifelse(name == mm$slap_mark[i], mm$name[i], name))
          wdsFoo[wdsFoo$name == mm$slap_mark[i],"name"] = mm$name[i]
        }
        x = merge(x,wdsFoo, by = "name")
        var_filter = (x$DateAssessed > as.Date(as.character(x$date1))) & (x$DateAssessed < as.Date(as.character(x$date2)))
        x = x[var_filter,]
        x = ungroup(x) %>% select(-date1, -date2)
      } else if (names(wdsFoo)[3] != "date2") {
        var_b = abbreviate(x$name, minlength=12)
        if (addDate == TRUE) {
          x$group = paste(var_b, format(as.Date(x$DateAssessed), "%d%b%y"), sep = " ")
        } else {
          x$group = var_b  
        }
      }
    } else if (is.null(inFile)){
      var_b = abbreviate(x$name, minlength=12)
      if (addDate == TRUE) {
        x$group = paste(var_b, "\n",format(as.Date(x$DateAssessed), "%d%b%y"), sep = " ")
      } else {
        x$group = var_b  
      }
    }
    x$group = factor(x$group, levels = unique(x$group[order(x$name,as.character(x$DateAssessed))],ordered=TRUE))
    return(x)
  }
  
  percent_format <- function(nplaces = NULL) {
    function(x) {
      if (length(x) == 0) return(character())
      if (is.null(nplaces)) x <- round_any(x, precision(x) / 100)
      else x <- round_any(x, 10^-(nplaces+2))
      paste0(comma(x * 100), "%")
    }
  }
  
  # swap uploaded CSV and QVRs in AWS
  #renderFoo = function () {
    #inFile <- input$file1
    #if (input$include_qvr == TRUE) {
      #if (length(input$farms_qvr) == 0) {
        #wdsFoo = suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% data.frame()
      #}  else {
        #wdsFoo = suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% filter(slap_mark %in% getSlap(input$farms_qvr)) %>% data.frame()
      #}
    #wdsFoo = wdsFoo %>% arrange(desc(visit_on))
    #wdsFoo
    #}
  #}
  
  
# generate functions  
  
 ##### 

  generateFarmTable <- function () {
    var_farms = suppressWarnings(tbl(pool, "farmList")) %>% filter (vet_code == "Peddars") %>% select(name, postcode, slap_mark, cph, assurance_number, farm_id, delivery_code, contact, tel1, tel2, address, current, type, email, pigs_sold) %>% data.frame() %>%
      mutate(postcode = sprintf(paste0("<a href='", sapply(paste0("http://google.com/maps?q=",postcode), URLdecode),"' target='_blank'>", postcode ,"</a>"))) %>% arrange(desc(current), name)
    #return(var_farms)
  }
  
  
  createFieldReport <- function (var_fieldsman = NULL, var_deleted = FALSE, var_ADG = TRUE) {
    input$refreshField_report
    rv$result
    ###### dataframe for all batches 
    nn = suppressWarnings(tbl(pool, "batch_peddars")) %>% 
      select("batch_id" = id, av_weight, "date_in" = date, "weight_in" = av_weight) %>%
      left_join(tbl(pool, "grouping"), by = "batch_id") 
    if (var_ADG) {
      both = suppressWarnings(tbl(pool, "pigs_out")) %>% left_join(nn, by = "batch_id")  %>% collect() %>% group_by(batch_id) %>% summarise("ADG" = round(weighted.mean((av_weight - weight_in)/as.numeric(as.Date(date)-as.Date(date_in)), pigs),3), "pigs_out" = sum(pigs))
    }
    group_names =  tbl(pool,"grouping") %>% inner_join(tbl(pool,"groups") %>% filter(name == "fill"),by = c("group_id"= "id"), copy= T) %>% select("id"= batch_id,"group" = group_id)
    completion_date = today() - 240
    conn <- poolCheckout(pool)
    if(length(input$chbx_includeDeleted2) > 0) {
      var_deleted = input$chbx_includeDeleted2
      if (var_deleted == FALSE) {
        var_deleted = "AND t1.deleted = 0 AND t1.current = 1"
      } else {
        var_deleted = ""
      }
    }
    if (length(var_fieldsman) != 0) {
      if (var_fieldsman %in% c("MC", "RS", "EWS", "GG", "PT", "CC", "RG")) {
        nn = paste0("AND t2.fieldsman = '",var_fieldsman, "'")
      }
    } else {
      nn = ""
    }
    sql = sprintf("SELECT t1.id, t2.name, t3.name AS 'source', t1.date, t1.pigs, t1.av_weight, t1.mortality, t2.fieldsman, t1.current, t1.deleted, t2.type, t1.transfers     
                FROM batch_peddars t1
                JOIN farmList t2 on t1.farm_id = t2.farm_id
                JOIN farmList t3 on t1.source_id = t3.farm_id
                WHERE t2.type != 22 %s AND DATE(t1.date) > '%s'%s
                ORDER BY name ASC, source ASC, date DESC", var_deleted, completion_date, nn)
    wds_field_report = dbGetQuery(conn, sql)
    poolReturn(conn)
    if (var_ADG) {
      wds_field_report = wds_field_report %>% left_join(both, by = c("id" = "batch_id"), copy = T) 
    } 
    wds_field_report = wds_field_report  %>% left_join(group_names, by = "id", copy = T) %>%
      arrange(name, group, source, date)
    return(wds_field_report)
  }
  
  
  
  
  
  
  
  
  
  
  
  observeEvent(input$refreshField_report,{
    dt1_search <- reactive({
      input$field_report_state$search$search
    })
    #print(dt1_search())
    #output$field_report = spitoutFieldReport()
    updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
  })
  
  observe({
    if( length(input$include_ARP) >0) {
      if (input$include_ARP == T) {
        var_farm = input$farms_qvr
        var_farm_id = tbl(pool, "farmList") %>% filter(name == var_farm) %>% pull(farm_id)
        mm = tbl(pool, "pharmacy") %>% left_join(tbl(pool, "products") %>% select("product_id" = id, product, type))  %>% data.frame() %>% filter(type == "antibiotic",farm_id == var_farm_id, date > today() - 540) %>% select(product) %>% distinct() %>% pull(product)
        updatePickerInput(session, "dose_rates", selected = mm)
        }
      }
    })
  
  observeEvent(input$next_farm,{
      dt1_search <- reactive({
      input$field_report_state$search$search
    })
      var_farm = tbl(pool, "farmList") %>% filter(vet_code == "Peddars", fieldsman == local(input$fieldsman), current == 1) %>% select(name) %>% arrange(name) %>% distinct() %>% data.frame()
      var_position = which(var_farm$name == dt1_search()) + 1
      if (length(var_position) == 0) {var_position = 1}
      var_farm = var_farm$name[var_position]
    output$field_report = spitoutFieldReport()
    updateSearch(proxyFieldReport, keywords = list(global = var_farm))
  })
  
  spitoutFieldReport = function() {
    DT::renderDT({
      #input$addBatch
      var_comments = reactive(suppressWarnings(tbl(pool, "batch_comments")) %>% data.frame() %>% 
        arrange(desc(date)) %>%
        mutate("date" = format(as.Date(date), format = "%d %b-%Y")) %>%
        mutate(comment = ifelse(is.na(comment), "no comments" ,paste(date, comment, sep = ": "))) %>%
        group_by(batch_id) %>% 
        mutate(comment = paste0(comment,collapse = "<br/>")) %>% 
        ungroup() %>% select(batch_id, comment) %>%
        unique())
      var_drugs = reactive(suppressWarnings(tbl(pool, "pharmacy")) %>% filter(as.Date(date) > (today() -7)) %>%
        distinct(farm_id, product_id) %>%
        left_join(suppressWarnings(tbl(pool, "products")) %>% select ("product_id" = id, product), by = "product_id") %>%
        left_join(suppressWarnings(tbl(pool, "farmList")) %>% 
                    filter (vet_code == "peddars") %>%
                    select(farm_id, name), by = "farm_id") %>% 
        data.frame() %>%
        group_by(name) %>% 
        summarise(drugs = paste0(product,collapse = ", ")))
      wds_field_report = var_batches2_reactive() %>% 
        left_join(var_comments(), by = c("id" = "batch_id")) %>%
        left_join(var_drugs(), by = "name") %>%
        mutate("weeks" = paste0(round(as.numeric(today() - as.Date(date))/7,0), " weeks")) %>%
        mutate("percentage" = mortality/pigs) 
      if (isolate(input$chbx_includeDeleted2) == F) { 
        wds_field_report = select(wds_field_report, id, group, name, drugs, source, date, weeks, pigs, pigs_out, av_weight, mortality, percentage, ADG, comment, fieldsman) %>% 
          arrange(name, group, source, date)
      } else {
        wds_field_report = select(wds_field_report, id, group,name, weeks, drugs, source, date, pigs, pigs_out, av_weight, mortality, percentage, ADG, comment, fieldsman, current, deleted) %>% 
          arrange(name, group, source, date)
      }
      wds_field_report = wds_field_report %>%
        mutate("date" = format(as.Date(date), format = "%d %b-%Y"))
      
      js <- c(
        "function(thead, data, start, end, display) {",
        "  $('th', thead).css({'background-color': 'black', 'color': 'white'});",
        "}"
      )
      
      
      
      wds_field_report %>% datatable(editable = T, escape = F, rownames = F, selection = list(mode = "multiple"), 
                                     colnames=c("pigs out" = 9, "av weight" = 10,"mort" = 11, "perc" = 12),
                                     extensions = "FixedColumns",
                                     options = list(scrollY = "700",
                                                    scrollX = TRUE,
                                                    autoWidth = TRUE,
                                                    fixedColumns = list(leftColumns = 3),
                                                    columnDefs = list(list(className = 'dt-left', targets = "_all"), list(width = '200px', targets = 13)),
                                                    headerCallback = JS(js),
                                                    fillContainer = T,
                                                    searchHighlight = TRUE,
                                                    class = 'cell-border stripe',
                                                    search = list(regex = TRUE, caseInsensitive = TRUE),
                                                    keys = TRUE,
                                                    paging = FALSE
                                     )) %>% formatPercentage(c("perc"), 1)
      
    })
  }
  
  output$edit_table = DT::renderDT({
    req(reactiveValuesToList(res_auth)$user == "bea@peddarspigs.co.uk" || reactiveValuesToList(res_auth)$user == "iain.mortimer@gmail.com"|| reactiveValuesToList(res_auth)$user == "sam@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "polly@peddarspigs.co.uk")
    #req(reactiveValuesToList(res_auth)$admin)
    var_table = input$tableEdits
    tbl(pool,var_table) %>% data.frame()
  },editable = T, escape = FALSE, selection = 'single',rownames = FALSE,
  options = list(scrollY = 300,
                 scrollX = T,
                 paging = FALSE,
                 initComplete = JS("function(settings, json) {",
                                   "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                 )
  ), 
  caption = htmltools::tags$caption(
    style = 'caption-side: top; text-align: left; color:black; font-weight: bold; font-size: 18px;',
    "Editable Table"))
  
  
  
  observeEvent(input$edit_table_cell_edit, {
    print(1)
    var_table = input$tableEdits
    row  <- input$edit_table_cell_edit$row
    clmn <- input$edit_table_cell_edit$col + 1
    print(row)
    print(clmn)
    var_value <- input$edit_table_cell_edit$value
    var_names = names(tbl(pool,var_table) %>% data.frame())
    #print(var_names)
    var_id = tbl(pool,var_table) %>% data.frame() %>% slice(row) %>% pull(var_names[1])
    print(var_id)
    sql = paste0("UPDATE ",  var_table, " SET ", var_names[clmn]," = '",var_value, "' WHERE ", var_names[1]," = '",var_id, "'")
    print(sql)
    conn <- poolCheckout(pool)
    dbSendQuery(conn,sql)
    poolReturn(conn)
  })
  
  observeEvent(input$refreshFarmTable,{
    dt1_search <- reactive({
      input$farm_table_state$search$search
    })
    #print(dt1_search()
    output$farm_table = spitOutFarmTable()
    updateSearch(proxyFarmList, keywords = list(global = dt1_search()))
  })
  

  spitOutFarmTable = function () {
    DT::renderDT({
      #input$sowList_cell_edit
      df = generateFarmTable() %>% 
        datatable(editable = T, selection = list(mode = "single"), rownames = F, 
                       options = list(scrollY = "500", 
                                                                  scrollX = TRUE,
                                                                  autoWidth = TRUE,
                                                                  #fixedColumns = list(leftColumns = 1),
                                                                  fillContainer = T,
                                                                  class = "display",
                                                                  paging = FALSE,
                                                                  #search = list(regex = FALSE, caseInsensitive = FALSE, search = default_search),
                                                                  #pageLength = 10, 
                                                                  #displayStart = 50,
                                                                  initComplete = JS("function(settings, json) {",
                                                                                    "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                  )), escape = FALSE) #%>% 
        #formatStyle(0, target = "row", backgroundColor = styleRow(which(df$current == 0),"black"))
    })
  }
  

  
  
  generatevisitSearchResults = function() {
    sql = paste0("SELECT t1.visit_id, t3.name, t2.date, t2.type, t1.report  FROM visit_reports t1  INNER JOIN visits t2 on t2.visit_id = t1.visit_id INNER JOIN farmList t3 on t2.farm_id = t3.farm_id WHERE vet_code = 'Peddars' ORDER BY visit_id")
    conn <- poolCheckout(pool)
    mm = dbGetQuery(conn, sql)
    poolReturn(conn)
    return(mm)
  }
  
  
 saveVHP <- function() {
    wds_VHP = prepareVHP()
    #visits = wds_visits
    x = 0
    if (length(isolate(input$visits)) > 0){
      if(isolate(input$visits) != "") {
        if (length(isolate(input$report)) > 0) {
          #if (length(var_action_points()) > 0) {
            #var_actions1 = paste(isolate(var_action_points()[,1]),collapse = "|")
          #} else if (isolate(var_visitID()) %in% isolate(wds_VHP$visit_id)) {
            #var_actions1 = wds_VHP[wds_VHP$visit_id %in% isolate(var_visitID()),"input_actions1"]
          #} else  {
            #var_actions1 = "none"
          #}
          #if (input$insertBtn > 0) {
            #if (length(var_training()) > 0) {
              #var_training1 = paste(isolate(var_training()[,1]),collapse = "|")
            #} else if (isolate(var_visitID()) %in% isolate(wds_VHP$visit_id)) {
              #var_training1 = wds_VHP[wds_VHP$visit_id %in% isolate(var_visitID()),"input_actions2"]
            #} else  {
              #var_training1 = ""
            #}
          #}
          var_id = isolate(var_visitID())[1,1]
          var_report = isolate(input$report)
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE visit_reports set report = ?report WHERE visit_id = ?id ;')
          query <- sqlInterpolate(conn, sql, report = var_report, id = var_id)
          dbEscapeStrings(conn,query)
          dbSendQuery(conn,query)
          poolReturn(conn)
        if (length(isolate(input$reportAPs)) > 0) {
            var_id = isolate(var_visitID())[1,1]
            var_report = isolate(input$reportAPs)
            conn <- poolCheckout(pool)
            sql = paste0('UPDATE visit_reports set input_actions1 = ?report  WHERE visit_id = ?id ;')
            query <- sqlInterpolate(conn, sql, report = var_report, id = var_id)
            dbEscapeStrings(conn,query)
            dbSendQuery(conn,query)
            poolReturn(conn)
        }
          #if (input$insertAP > 0) { 
            #conn <- poolCheckout(pool)
            #sql = paste0('UPDATE visit_reports set input_actions1 = "',var_actions1,'" WHERE visit_id = ', isolate(var_visitID()))
            #dbSendQuery(conn,sql)
            #poolReturn(conn)
          #}
          #if (input$insertBtn > 0) {
            #conn <- poolCheckout(pool)
            #sql = paste0('UPDATE visit_reports set input_actions2 = "',var_training1,'" WHERE visit_id = ', isolate(var_visitID()))
            #dbSendQuery(conn,sql)
            #poolReturn(conn)
          #}
          output$lastUpdated = renderText({
            paste("last saved ", format(Sys.time(), "%H:%M:%S"))
          })
        }
      }
    }
 }
 
 
 #saveSalmonella <- function() { 
 #visits = wds_visits
 #if (!is.null(isolate(input$visits))){
   #if(isolate(input$visits != "")) {
     #if (!is.null(isolate(input$comments_Sal))) {
       #conn <- poolCheckout(pool)
       #sql = paste0('UPDATE visit_reports set salmonella = "',isolate(input$comments_Sal),'" WHERE visit_id = ', isolate(var_visitID()))
       #dbEscapeStrings(conn,sql)
       #dbSendQuery(conn,sql)
       #poolReturn(conn)
       #output$lastUpdated3 = renderText({
         #paste("last saved ", format(Sys.time(), "%H:%M:%S"))
       #})
     #}
   #}
 #}
 #}

###### 
  
 
  
# file upload  
#######   

  values2 <- reactiveValues(
    upload_state = NULL
  )
  
  file_input <- reactive({
    if (is.null(values2$upload_state)) {
      return(NULL)
    } else if (values2$upload_state == 'uploaded') {
      return(input$file1)
    } else if (values2$upload_state == 'reset') {
      return(NULL)
    }
  })
  
  observeEvent(input$chbx_includeDeleted2,{
  
    dt1_search <- reactive({
      input$field_report_state$search$search
    })
    output$field_report = spitoutFieldReport()
    updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
    })
  
  
  
  
  observeEvent(input$delete_batch,{
    validate(
      need(length(isolate(input$field_report_rows_selected)) != 0, "")
    )
    var_row = isolate(input$field_report_rows_selected)
    #var_batch = createFieldReport(input$fieldsman, input$chbx_includeDeleted2, FALSE) %>% slice(var_row) %>% pull(id)
    var_batch = var_batches_reactive() %>% slice(var_row) %>% pull(id)
    var_batches = paste(var_batch, collapse = ",")
    if (length(var_batch) > 0) {
      showModal(modalDialog(
        title = "Delete Batches",
        paste0("You are about to permanently delete batch ", var_batches),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton("ok24", "OK",style = "color:white;background-color: red;")
        )
      ))
    }
  },ignoreInit = TRUE)
  
  observeEvent(input$ok24,{
    validate(
      need(length(isolate(input$field_report_rows_selected)) != 0, "")
    )
    var_row = isolate(input$field_report_rows_selected)
    #var_batch = createFieldReport(input$fieldsman, input$chbx_includeDeleted2, FALSE) %>% slice(var_row) %>% pull(id)
    var_batch = var_batches_reactive() %>% slice(var_row) %>% pull(id)
    var_batches = paste(var_batch, collapse = ",")
    conn <- poolCheckout(pool)
    sql = paste0("UPDATE batch_peddars set deleted = 1 WHERE id IN (", var_batches,")")
    dbSendQuery(conn, sql)
    poolReturn(conn)
    removeModal()
    dt1_search <- reactive({
      input$field_report_state$search$search
    })
    rv$result = sql
    updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
  })
  
  ######. CLOSE BATCH
  observeEvent(input$close_batch,{
    validate(
      need(length(isolate(input$field_report_rows_selected)) != 0, "")
    )
    #pigs_out
    var_row = isolate(input$field_report_rows_selected)
    # var_batch_df are the batch details of rows selected
    # id name source date pigs av_weight mortality fieldsman current deleted type transfers  ADG pigs_out group
    #var_batch_df = var_batches_reactive() %>% 
     # slice(var_row)
    # find group 
    var_group = var_batches_reactive() %>% 
      slice(var_row) %>% pull(group)
    var_group = var_group[1]
    # list of batch ids selected
    var_batch_ids = var_batches_reactive() %>% 
      slice(var_row)  %>% pull(id)
    # a null group can cause problems so avoid
    # generate list of permited ids and then ids in group
    if (!is.na(var_group)) {
      all_batch_ids = tbl(pool, "batch_peddars") %>% filter(deleted == 0, current == 1) %>% pull(id)
      var_group_ids = tbl(pool, "grouping") %>% filter(group_id == var_group) %>% filter(batch_id %in% all_batch_ids) %>% pull(batch_id) 
    } else {
      var_group_ids = var_batch_ids
    }
    # generate list of pigs out dataframe batch id and pigs out
    df_pigs_out = tbl(pool, "pigs_out") %>% 
      filter(batch_id %in% var_batch_ids) %>% 
      group_by(batch_id) %>% 
      summarise("pigs_out" = sum(pigs)) %>%
      select("id" = batch_id, pigs_out)
    # generate dataframe of pigs out by group for display and info only
    df_pigs_out_group = tbl(pool, "pigs_out") %>% 
      filter(batch_id %in% var_group_ids) %>%
      group_by(date) %>% 
      summarise("pigs_out" = sum(pigs)) %>%
      select(date, pigs_out) %>%
      data.frame()
    # dataframe for display of selected batch details by group
    num_pigs = reactive(var_batches_reactive() %>% 
                          slice(var_row) %>%
                          left_join(df_pigs_out, copy = TRUE) %>%
                          mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out)) %>%
                          group_by(group) %>% summarise(tot_pigs_in = sum(pigs), tot_pigs_out = sum(pigs_out), mortality = sum(mortality))
                          #select()
                        )
    
    # batches selected with their pigs and mortality and group and pigs out

    ###### ENTER BATCH DETAILS ON CLOSE
    
    output$my_table <- DT::renderDT({
      num_pigs()
    },options = list(dom = 't'), selection = 'single',rownames= FALSE)
    output$my_table2 <- DT::renderDT({
      df_pigs_out_group
    },caption = paste0("pigs sold from group ", var_group), options = list(dom = 't'), selection = 'single',rownames= FALSE)
    var_problems = suppressWarnings(tbl(pool, "batch_peddars")) %>% filter(id %in% var_batch_ids) %>% pull(problems)
    var_tails = suppressWarnings(tbl(pool, "batch_peddars")) %>% filter(id %in% var_batch_ids) %>% pull(tails) %>% max(na.rm = T)
    var_selected_problems = unlist(strsplit(gsub("\\|","B",var_problems),"B"))
    var_close = T
    showModal(modalDialog(
      checkboxInput("close_close", "close batches",var_close),
      tags$h2('Please enter batch data'),
      textInput('comment_close', 'Comment'),
      numericInput("extra_mortality","mortality",num_pigs()$mortality[1],1 ),
      numericInput("transfers_close","Transfers", 0, 1),
      DT::dataTableOutput("my_table"),
      dateInput("date_close", "date closed",value = today()),
      numericInput("weight_close","Weight _transfered", 80, 1),
      prettyRadioButtons(
          inputId = "cbgTails",
          label = "Tail biting",
          choiceNames = c("none","mild","moderate","severe"),
          choiceValues = c(0,1,2,3),
          selected = var_tails,
          status = "primary"
        ),
      checkboxGroupButtons(
        inputId = "cbgProblems",
        label = "What problems",
        choices = c("salmonella", 
                    "coughing weaners", "coughing growers", "coughing finishers","wasting","meningitis weaners","meningitis growers", "mycoplasma lameness", "bloody guts", "scour post weaning", "scour weaners", "scour finishers"),
        selected = var_selected_problems,
        status = "primary",
        checkIcon = list(
          yes = icon("ok", 
                     lib = "glyphicon"),
          no = icon("remove",
                    lib = "glyphicon"))
      ),
      DT::dataTableOutput("my_table2"),
      footer=tagList(
        actionButton('submit_close', 'Submit'),
        modalButton('cancel')
      )
    ))
    
    # display whatever is listed in l
    #output$text <- renderPrint({
    #if (is.null(l$name)) return(NULL)
    #paste('Name:', l$name, 'and state:', l$state)
    #})
    
    ############

    #var_pigs = num_pigs() %>%
      #pull(pigs) 
    #var_dead = num_pigs() %>%
      #pull(mortality)
    #var_out = num_pigs() %>%
      #pull(pigs_out)
    #var_missing = num_pigs() %>%
      #pull(missing)
    #var_batches = paste(var_batch, collapse = ",")
    #if (length(var_batch) > 0) {
      #if (sum(var_pigs - var_dead - var_out - var_missing) < 5) {
      #showModal(modalDialog(
        #title = "Close Batches",
        #paste0("You are about to close batch ", var_batches),
        #footer = tagList(
          #modalButton("Dismiss"),
          #actionButton("ok25", "OK",style = "color:white;background-color: red;")
        #)
      #))
      #observeEvent(input$ok25,{
        #conn <- poolCheckout(pool)
        #sql = paste0("UPDATE batch_peddars set current = 0 WHERE id IN (", var_batches,")")
        #dbSendQuery(conn, sql)
        #poolReturn(conn)
        #removeModal()
        #output$field_report = spitoutFieldReport()
      #})
      #} else {
        #inputSweetAlert(
          #session = session,
          #inputId = "addMissing",
          #title = "Close Batches",
          #text = paste0("there are still pigs on farm ", var_pigs - var_dead - var_out - var_missing, " to be precise"),
          #type = "info",
          #input = "text",
          #inputOptions = NULL,
          #inputPlaceholder = "would you like to add to missing",
          #inputValidator = NULL,
          #btn_labels = "Ok",
          #btn_colors = NULL,
          #reset_input = TRUE
        #)
        #observeEvent(input$addMissing,{
          #if (length(as.numeric(input$addMissing)) > 0) {
            #if (!is.na(as.numeric(input$addMissing))) {
              #if (as.numeric(input$addMissing) > 0) {
                #tot_pigs = (var_pigs-var_out-var_missing-var_dead) %>% sum()
                #n2 = length(var_pigs)
                #value = as.numeric(input$addMissing)
                #var_remainder = 0
                #for (i in 1:n2) {
                  #nn = (value* (var_pigs[i]-var_dead[i]-var_missing[i]-var_out[i])/tot_pigs) + var_remainder
                  #mm = trunc(nn + var_remainder)
                  #var_remainder = nn - mm
                  #mm = mm + var_missing[i]
                  #conn <- poolCheckout(pool)
                  #sql = paste0('UPDATE batch_peddars set missing = ', mm , ' WHERE id = ', var_batch[i])
                  #dbSendQuery(conn, sql)
                  #poolReturn(conn)
                #}
              #}
            #}
          #}
          #removeModal()
          #output$field_report = spitoutFieldReport()
        #})
      #}
    #}
  },ignoreInit = TRUE)
  
  
  
  ######. CLOSE BATCH
  observeEvent(input$close_batch2,{
    validate(
      need(length(isolate(input$field_report_rows_selected)) != 0, "")
    )
    #pigs_out
    var_row = isolate(input$field_report_rows_selected)
    # var_batch_df are the batch details of rows selected
    # id name source date pigs av_weight mortality fieldsman current deleted type transfers  ADG pigs_out group
    #var_batch_df = reactive(createFieldReport(input$fieldsman, input$chbx_includeDeleted2, FALSE) %>% 
                              #slice(var_row))
    # find group 
    var_group = var_batches_reactive() %>% 
      slice(var_row) %>% pull(group)
    var_group = var_group[1]
    # list of batch ids selected
    var_batch_ids = var_batches_reactive() %>% 
      slice(var_row) %>% pull(id)
    # a null group can cause problems so avoid
    # generate list of permited ids and then ids in group
    if (!is.na(var_group)) {
      all_batch_ids = tbl(pool, "batch_peddars") %>% filter(deleted == 0, current == 1) %>% pull(id)
      var_group_ids = tbl(pool, "grouping") %>% filter(group_id == var_group) %>% filter(batch_id %in% all_batch_ids) %>% pull(batch_id) 
    } else {
      var_group_ids = var_batch_ids
    }
    # generate list of pigs out dataframe batch id and pigs out
    df_pigs_out = tbl(pool, "pigs_out") %>% 
      filter(batch_id %in% var_batch_ids) %>% 
      group_by(batch_id) %>% 
      summarise("pigs_out" = sum(pigs)) %>%
      select("id" = batch_id, pigs_out)
    # generate dataframe of pigs out by group for display and info only
    df_pigs_out_group = tbl(pool, "pigs_out") %>% 
      filter(batch_id %in% var_group_ids) %>%
      group_by(date) %>% 
      summarise("pigs_out" = sum(pigs)) %>%
      select(date, pigs_out) %>%
      data.frame()
    # dataframe for display of selected batch details by group
    num_pigs = reactive(var_batches_reactive() %>% 
                          slice(var_row) %>%
                          left_join(df_pigs_out, copy = TRUE) %>%
                          mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out)) %>%
                          group_by(group) %>% summarise(tot_pigs_in = sum(pigs), tot_pigs_out = sum(pigs_out), mortality = sum(mortality))
                        #select()
    )
    
    # batches selected with their pigs and mortality and group and pigs out
    
    ###### ENTER BATCH DETAILS

    output$my_table <- DT::renderDT({
      num_pigs()
    },options = list(dom = 't'), selection = 'single',rownames= FALSE)
    output$my_table2 <- DT::renderDT({
      df_pigs_out_group
    },caption = paste0("pigs sold from group ", var_group), options = list(dom = 't'), selection = 'single',rownames= FALSE)
    var_problems = suppressWarnings(tbl(pool, "batch_peddars")) %>% filter(id %in% var_batch_ids) %>% pull(problems)
    var_tails = suppressWarnings(tbl(pool, "batch_peddars")) %>% filter(id %in% var_batch_ids) %>% pull(tails) %>% max(na.rm = T)
    var_selected_problems = unlist(strsplit(gsub("\\|","B",var_problems),"B"))
    var_close = F
    showModal(modalDialog(
      splitLayout(checkboxInput("close_close", "close batches",var_close),checkboxInput("var_mortimer", "continuous flow",F)),
      tags$h2('Please enter batch data'),
      textInput('comment_close', 'Comment'),
      numericInput("extra_mortality","mortality",sum(num_pigs()$mortality),1 ),
      numericInput("total_pigs_in2","pigs in",sum(num_pigs()$tot_pigs_in),1),
      numericInput("transfers_close","Transfers", 0, 1),
      DT::dataTableOutput("my_table"),
      dateInput("date_close", "date closed",value = today()),
      numericInput("weight_close","Weight _transfered", 80, 1),
      prettyRadioButtons(
        inputId = "cbgTails",
        label = "Tail biting",
        choiceNames = c("none","mild","moderate","severe"),
        choiceValues = c(0,1,2,3),
        selected = var_tails,
        status = "primary"
      ),
      checkboxGroupButtons(
        inputId = "cbgProblems",
        label = "What problems",
        choices = c("salmonella", 
                    "coughing weaners", "coughing growers", "coughing finishers","wasting","meningitis weaners","meningitis growers", "mycoplasma lameness", "bloody guts", "scour post weaning", "scour weaners", "scour finishers"),
        selected = var_selected_problems,
        status = "primary",
        checkIcon = list(
          yes = icon("ok", 
                     lib = "glyphicon"),
          no = icon("remove",
                    lib = "glyphicon"))
      ),
      DT::dataTableOutput("my_table2"),
      footer=tagList(
        actionButton('submit_close', 'Submit'),
        modalButton('cancel')
      )
    ))
  },ignoreInit = TRUE)

  #group all selected batches on close
  
  groupAll = function(n2, var_batch_ids, var_mortimer) {
    if (n2 > 1 & var_mortimer == T) {
      for (i in 1:n2) {
        mm = var_batch_ids[i]
        if ((tbl(pool,"grouping") %>% filter(batch_id == mm) %>% data.frame() %>% nrow()) == 0) {
        conn <- poolCheckout(pool)
        dbWriteTable(pool, name = 'groups', value = data.frame("name" = "fill"), overwrite = FALSE, append = TRUE, row.names = FALSE)
        var_groupID = tbl(pool,"groups") %>% pull(id) %>% max()
        dbWriteTable(pool, name = 'grouping', value = data.frame("group_id" = var_groupID, "batch_id" = var_batch_ids[i]), overwrite = FALSE, append = TRUE, row.names = FALSE)
        poolReturn(conn)
      }
    }
    }
  }
  
  dd2 = function (b,n) {
    x = 0
    for (i in 1:b) {
      x = x + i}
    x
    for (i in 1:b) {
      m[i] = trunc(n/x * i)
    }
    y = n - sum(m)
    if (y > 0) {
    for (i in 1:y) {
      m[i] = m[i] + 1
    }
    }
    m
  }
  

  # only store the information if the user clicks submit
  observeEvent(input$submit_close, {
    # remove modal
    removeModal()
    #select rows
    var_row = isolate(input$field_report_rows_selected)
    #how many rows
    n2 = length(var_row)
    #recreate field report then select the rows
    #var_batch_df = reactive(createFieldReport(input$fieldsman, isolate(input$chbx_includeDeleted2), TRUE))
    #Here
    var_batch_ids = var_batches2_reactive() %>% slice(var_row) %>% pull(id)
    #if continuous flow
    if(length(input$var_mortimer) > 0) {
    if (input$var_mortimer == T) {
      groupAll(n2, var_batch_ids, TRUE)
    }
    }
    df_pigs_out = tbl(pool, "pigs_out") %>% 
      filter(batch_id %in% var_batch_ids) %>% 
      group_by(batch_id) %>% 
      summarise("pigs_out" = sum(pigs)) %>%
      select("id" = batch_id, pigs_out)
    num_pigs = reactive(var_batches2_reactive() %>% slice(var_row) %>%
                          left_join(df_pigs_out, copy = TRUE) %>%
                          mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out)) %>%
                          group_by(group) %>% summarise(tot_pigs_in = sum(pigs), tot_pigs_out = sum(pigs_out), mortality = sum(mortality))
                        #select()
    )
    # batches selected with their pigs and mortality and group and pigs out
    var_batches = var_batches2_reactive() %>% 
      slice(var_row) %>% 
      select(id, group, pigs, pigs_out, mortality, name) %>%
      mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out)) %>%
      data.frame()
    l <- reactiveValues()
    l$extra_mortality <- input$extra_mortality
    l$missing <- input$missing_close
    l$transfers <- input$transfers_close
    l$comment <- input$comment_close
    l$weight <- input$weight_close
    l$date <- input$date_close
    l$pigs <- num_pigs()$tot_pigs_in
    l$pigs_out <- num_pigs()$tot_pigs_out
    l$mortality <- num_pigs()$mortality
    l$problems <- paste(input$cbgProblems, collapse ="|")
    l$tails <- paste(input$cbgTails, collapse ="|")
    # need number of batches 
    #n2 = length(num_pigs)
    # var remainder is there to account for the pigs left over after each allocation, nrow num_pigs must be 1 or two groups 
    if (nrow(num_pigs()) == 1) {
      # calculations that require leftover pigs > 0
      if ((l$pigs-l$pigs_out) > 0) {
        var_remainder = 0
        for (i in 1:n2) {
          nn = ((var_batches$pigs[i] - var_batches$pigs_out[i])/(l$pigs-l$pigs_out))*l$extra_mortality + var_remainder
          mm = trunc(nn)
          var_remainder = nn - mm + 0.00001
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE batch_peddars set mortality = "', mm , '", problems = "', l$problems ,'", tails = "', l$tails, '" WHERE id = ', var_batches$id[i])
          dbSendQuery(conn, sql)
          poolReturn(conn)
        }
        
        if (input$close_close == T) {
          var_remainder = 0
          for (i in 1:n2) {
            nn = ((var_batches$pigs[i] - var_batches$pigs_out[i])/(l$pigs-l$pigs_out))*l$transfers + var_remainder
            mm = trunc(nn)
            var_remainder = nn - mm + 0.00001
            conn <- poolCheckout(pool)
            sql = paste0('UPDATE batch_peddars set transfers = ', mm , ', current = 0 WHERE id = ', var_batches$id[i])
            dbSendQuery(conn, sql)
            poolReturn(conn)
          }
        }
      } else if (input$close_close == T) {
        for (i in 1:n2) {
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE batch_peddars set current = 0 WHERE id = ', var_batches$id[i])
          dbSendQuery(conn, sql)
          poolReturn(conn)
        }
      }
      #wds_batch = data.frame(addBatch)
      var_farm_close = var_batches %>% slice(1) %>% pull(name)
      #print(suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name == (var_batches %>% slice(1) %>% pull(name))))
      var_farmID = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name ==var_farm_close) %>% pull(farm_id)
      #var_sourceID = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name == local(input$farms_source2)) %>% pull(farm_id)
      var_batches_id = var_batches %>% pull(id)
      if (l$comment != "") {
        wds_comment = data.frame("batch_id" = var_batches_id, date = input$date_close, comment = l$comment)
        dbWriteTable(pool, name = 'batch_comments', value = wds_comment, overwrite = FALSE, append = TRUE, row.names = FALSE)
      }
      # add a new batch to left overs
      if (l$transfers > 0) {
        wds_batch = data.frame("farm_id" = var_farmID, "date" = l$date, "source_id" = var_farmID,"pigs" = l$transfers, "av_weight" = l$weight)
        dbWriteTable(pool, name = 'batch_peddars', value = wds_batch, overwrite = FALSE, append = TRUE, row.names = FALSE)
      }
    }
    # group a single ungrouped batch
    if (n2 == 1 & input$close_close == T) {
      #print(11)
      var_batchID = var_batches$id[1]
      #print(var_batchID)
      if ((tbl(pool,"grouping") %>% filter(batch_id == var_batchID) %>% data.frame() %>% nrow()) == 0) {
        #print(22)
        conn <- poolCheckout(pool)
        dbWriteTable(pool, name = 'groups', value = data.frame("name" = "fill"), overwrite = FALSE, append = TRUE, row.names = FALSE)
        #var_groupID <- dbGetQuery(conn, "select last_insert_id();")
        var_groupID = tbl(pool,"groups") %>% pull(id) %>% max()
        #print(var_groupID)
        dbWriteTable(pool, name = 'grouping', value = data.frame("group_id" = var_groupID, "batch_id" = var_batches$id[i]), overwrite = FALSE, append = TRUE, row.names = FALSE)
        poolReturn(conn)
      }
    }
    # spread mortality across groups in continuous flow units
    #print(input$extra_mortality)
    var_batch_df = var_batches2_reactive() %>% arrange(desc(date))
    if (length(input$var_mortimer) > 0) {
    if (n2 > 1 & input$close_close != T & input$var_mortimer) {
      var_mortality = dd2(n2,input$extra_mortality)
      for (i in 1:n2) {
        conn <- poolCheckout(pool)
        mort = var_mortality[i]
        sql = paste0('UPDATE batch_peddars set mortality = "', mort , '" WHERE id = ', var_batch_df$id[i])
        dbSendQuery(conn, sql)
        poolReturn(conn)
      }
    }
    }
    dt1_search <- reactive({
      input$field_report_state$search$search
    })
    #print(dt1_search())
    #output$field_report = spitoutFieldReport()
    var_changesmade = paste0("")
    output$changesmade <- renderText({
      var_changesmade
    })
    rv$result = sql
    updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
  })
  
  
  
  
  proxyFarmList = dataTableProxy('farm_table')
  proxyScriptTable3 = dataTableProxy('script_table3')
  proxyFieldReport = dataTableProxy('field_report')
  proxyPharmacyApproved = dataTableProxy("pharmacy_table_approved")
  proxyPharmacy = dataTableProxy('pharmacy_table')
  #proxyBatchesFarmer = dataTableProxy('batches_farmer')
  
  
  observeEvent(input$clearPharmacy, {
    proxyPharmacy %>% selectRows(NULL)
  })
  
  #observeEvent(input$select1, {
    #proxy %>% selectRows(as.numeric(input$rows))
  #})
  
  #observeEvent(input$select2, {
    #proxy %>% selectColumns(input$col)
  #})
  
  observeEvent(input$clearFieldReport, {
    proxyFieldReport %>% selectRows(NULL)
  })
  
  
  bb = reactive({
      tbl(pool, "batch_peddars") %>% 
      #remove current and deleted batches
      filter(current == 0, deleted == 0)  %>%
      mutate("date" = as.character(date)) %>% 
      # use groups
      left_join(tbl(pool, "grouping"), by = c("id" = "batch_id")) %>% 
      #bring in name of source farm and restrict to sows
      inner_join(tbl(pool, "farmList") %>% filter(type == 2) %>% select(farm_id,name), by = c("source_id" = "farm_id")) %>%
      filter(date > "2023-04-01") %>% select(group_id, name, date, tails) %>% 
      data.frame() %>%
      #convert to months group by source name, month and severity
      #mutate("date" = format(as.Date(date), '%Y%m')) %>% 
      distinct()
  })
  
  
  observe({
    if(length(input$derogations) > 0) {
      input$derogations
      #wds_report = prepareVHP() %>% select(id, laboratory) %>% filter(id == input$visits) %>% pull(laboratory)
      var_date = input$derogations
      var_report = tbl(pool, "derogations") %>% select(date, report) %>% filter(date == var_date) %>% pull(report)
      updateTextAreaInput(session, "report_derogation", value = var_report )
      #updateTextAreaInput(session, "report_BPHS", value = prepareVHP() %>% select(id, BPHS) %>% filter(id == input$visits) %>% pull(BPHS))
    }
    })
  
  

  observeEvent(input$append_Derogation,{
        if ((input$panelly) =='TBR2') {
          var_date = isolate(input$derogations)
          var_id = tbl(pool,"derogations") %>% filter(date == var_date) %>% pull(id)
          var_report = isolate(input$report_derogation)
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE derogations set report = ?report WHERE id = ?id ;')
          query <- sqlInterpolate(conn, sql, report = var_report, id = var_id)
          dbEscapeStrings(conn,query)
          dbSendQuery(conn,query)
          poolReturn(conn)
        }
  })
  
  observeEvent(input$add_Derogation,{
    conn <- poolCheckout(pool)
    dbWriteTable(pool, name = 'derogations', value = data.frame("date" = input$derogationDate), overwrite = FALSE, append = TRUE, row.names = FALSE)
    poolReturn(conn)
  })
  
  ######## working code
  
  output$derogation_table1 = DT::renderDT({
    mm = bb() %>%
      #convert to months group by source name, month and severity
      mutate("date" = format(as.Date(date), '%Y%m')) %>% 
      group_by(name, tails) %>% count() %>% ungroup() #%>% mutate(date = as.Date(paste0(date,"01"), format = "%Y%m%d"))
    mm_totals = mm %>% group_by(name) %>% summarise("total" = sum(n))
    nn = mm %>% left_join(mm_totals) %>% mutate("percentage" = round(n/total * 100,0))
    nn$tails = factor(nn$tails)
    levels(nn$tails) = c("none", "mild", "moderate","severe")
  }, caption = 'Batches tail biting as a percentage by breeding herd', 
  escape = FALSE, selection = 'single', 
  options = list(scrollY = "400",info = FALSE,scrollX = TRUE,fillContainer = T,class = "display",paging = FALSE,
                 initComplete = JS("function(settings, json) {","$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")), 
  rownames = FALSE)
  
  output$derogation_plot2 = renderPlotly({
    
    mm = bb() %>% mutate(Year = year(date)) %>%
      mutate("date" = format(as.Date(date), '%Y%m')) %>% 
      group_by(name, tails, Year) %>% count() %>% ungroup() #%>% mutate(date = as.Date(paste0(date,"01"), format = "%Y%m%d"))
    mm_totals = mm %>% group_by(name, Year) %>% summarise("total" = sum(n))
    nn = mm %>% left_join(mm_totals) %>% mutate(Year = as.character(Year)) %>% filter(Year != 2025) %>% mutate("percentage" = round(n/total * 100,0))
    nn$tails = factor(nn$tails)
    levels(nn$tails) = c("none", "mild", "moderate","severe")
    plot1 = ggplot(nn, aes(x = Year, y = percentage, fill = tails)) +  
      geom_bar(stat = "identity", position = "stack") + 
      labs(y = "percentage completed batches", x = "year filled", title = "percentage completed batches tail bitten by breeding herd by year") + 
      scale_fill_manual("severity", values = c("severe" = "black", "moderate" = "red", "mild" = "blue", "none" = "grey")) +
      facet_wrap( ~ name)
    ggplotly(plot1)  
  })

  ####################
  output$derogation_plot1 = renderPlotly({
  bb = tbl(pool, "batch_peddars") %>% 
    filter(current == 0, deleted == 0)  %>%
    mutate("date" = as.character(date)) %>% 
    left_join(tbl(pool, "grouping"), by = c("id" = "batch_id")) %>% 
    #left_join(tbl(pool, "farmList") %>% select(farm_id,name), by = c("farm_id" = "farm_id")) %>%
    filter(date > "2023-04-01") %>% select(group_id, date, tails) %>% 
    data.frame() %>%
    mutate("date" = format(as.Date(date), '%Y%m')) %>% 
    distinct() %>% group_by(date, tails) %>%
    count() %>% ungroup() %>% 
    mutate(date = as.Date(paste0(date,"01"), format = "%Y%m%d"))
  
  
  bb_totals = bb %>% group_by(date) %>% summarise("total" = sum(n))
  
  cc = bb %>% left_join(bb_totals) %>% mutate(percentage = n/total * 100)
  
  
  cc = cc %>% complete(date, tails) %>% mutate(n = ifelse(is.na(n),0,n), tails = as.character(tails)) %>% rename("batches" = "n")
  cc$tails = factor(cc$tails)
  levels(cc$tails) = c("none", "mild", "moderate","severe")
  #nn$tails = as.character(nn$tails)
  plot1 = ggplot(cc, aes(x = as.Date(date), y = percentage, fill = tails)) +  
    geom_bar(stat = "identity", position = "stack") + 
    scale_x_date(date_breaks = "1 months", date_labels = "%b %y") + 
    theme(axis.text.x = element_text(angle = -45, vjust=0)) + 
    labs(y = "percentage completed batches", x = "month filled", title = "percentage completed batches tail bitten by month") + 
    scale_fill_manual("severity", values = c("severe" = "black", "moderate" = "red", "mild" = "blue", "none" = "grey"))
  ggplotly(plot1)
  })
  
  dd = reactive({tbl(pool, "batch_peddars") %>% 
    filter(current == 0, deleted == 0)  %>%
    #mutate("date" = as.character(date)) %>% 
    left_join(tbl(pool, "grouping"), by = c("id" = "batch_id")) %>% 
    #left_join(tbl(pool, "farmList") %>% select(farm_id,name), by = c("farm_id" = "farm_id")) %>%
    filter(date > "2024-01-01") %>% select(group_id, farm_id, tails) %>% 
    data.frame() %>%
    mutate(bitten = tails > 0) %>%
    #mutate("date" = format(as.Date(date), '%Y%m')) %>% 
    distinct() %>% group_by(farm_id, bitten) %>%
    count() %>% ungroup() %>% complete(farm_id, bitten) %>%
    mutate(n = ifelse(is.na(n),0,n)) %>% filter(bitten == TRUE)
  })
  
  output$derogation_plot3 = renderPlotly({
    plot1 = ggplot(dd(), aes(x = n)) +  
      geom_density() +
      labs(x = "farm batches with tail biting", title = "density of number of batches with tail biting by farm") 
    ggplotly(plot1)
  })
  
  
  
  output$derogation_table2 = DT::renderDT({
    dd = dd() %>% filter(n== 0) %>% left_join(tbl(pool,"farmList") %>% select(farm_id, name), copy = T) %>% select(name)
    dd 
  }, caption = 'farms without any tail biting last year', 
  escape = FALSE, selection = 'single', 
  options = list(scrollY = "400",info = FALSE,scrollX = TRUE,fillContainer = T,class = "display",paging = FALSE,
                 initComplete = JS("function(settings, json) {","$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")), 
  rownames = FALSE)
  
  
  
  observeEvent(input$addToComments,{
    conn <- poolCheckout(pool)
    var_slapMark = getSlap(input$farms_qvr)
    var_comments = suppressWarnings(tbl(pool, "HealthStatus")) %>% filter (slap_mark == var_slapMark) %>% pull(Comments)
    if (!is.null(var_comments) & (!is.na(var_comments))){
    var_redtractor = paste(var_comments,", ", input$var_comment)
    } else {
    var_redtractor = input$var_comment
    }
    sql = paste0('UPDATE HealthStatus set Comments = "', var_redtractor,  '" WHERE slap_mark = "', var_slapMark, '"')
    dbSendQuery(conn, sql)
    poolReturn(conn)
    
  },ignoreInit = TRUE)
  
  observeEvent(input$EP0,{
    conn <- poolCheckout(pool)
    var_table = makeLastReported()
    var_examinationID = as.numeric(var_table[input$table_LastReported_rows_selected,"examination_id"])
    #var_comments = suppressWarnings(tbl(pool, "HealthStatus")) %>% filter (slap_mark == var_slapMark) %>% pull(Comments)
    sql = paste0('UPDATE examinations set EP0 = 1 WHERE examination_id = ', var_examinationID)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    output$table_LastReported = DT::renderDT({
      makeLastReported()
    },selection = 'single',rownames= FALSE)
  },ignoreInit = TRUE) 
  
  #observeEvent(input$changeCountry,{
    #conn <- poolCheckout(pool)
    #var_table = makeLastReported()
    #var_examinationID = as.numeric(var_table[input$table_LastReported_rows_selected,"examination_id"])
    #var_comments = suppressWarnings(tbl(pool, "HealthStatus")) %>% filter (slap_mark == var_slapMark) %>% pull(Comments)
   # sql = paste0("UPDATE examinations set country = '", input$country, "' WHERE examination_id = ", var_examinationID)
   # dbSendQuery(conn, sql)
   # poolReturn(conn)
   # output$table_LastReported = DT::renderDT({
   #   makeLastReported()
   # },selection = 'single',rownames= FALSE)
  #},ignoreInit = TRUE)
  
  observeEvent(input$file1, {
    values2$upload_state <- 'uploaded'
  },ignoreInit = TRUE)
  
  observeEvent(input$reset,{
    values2$upload_state <- 'reset'
    reset('inFile')
  },ignoreInit = TRUE)
  
  observeEvent(input$script_load,{
    #var_scriptID = input$script_table3_row_last_clicked
    var_script = prepareScripts(var_approved = 1, var_mailed = 1) %>% data.frame() %>% slice(input$script_table3_row_last_clicked)
    updateSelectInput(session,"sb_feed", choices = c("",suppressWarnings(tbl(pool, "feedList")) %>% pull(feed)), selected = var_script$feed)
    updateNumericInput(session,"feedQty_script", value = var_script$feed_qty1 )
    updateTextInput(session,"instructions_script",value = var_script$instructions)
    updateNumericInput(session,"pigNumbers_script", value = var_script$pig_numbers)
    updateSelectInput(session,"farms_script",selected = var_script$name)
    updateSelectInput(session,"infeed_script",selected = var_script$product)
    updateSelectInput(session,"manufacturer_script",selected = var_script$mill)
    updateNumericInput(session,"inclusion_script", value = var_script$inclusion)
    if (var_script$deliveredTo != var_script$name) {
      updateCheckboxInput(session, "cbxDeliverElsewhere", value = T)
      #output$farms_script_delivery = renderUI({
        #selectInput("farms_script_delivery","delivery farm",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame() %>% select(name),selected = var_script$deliveredTo)
      #})
      updateSelectInput(session,"farms_script_delivery",selected = var_script$deliveredTo)
    }
    },ignoreInit = TRUE)
  
  #observeEvent(input$QVR_load,{
    # button to load data from most recent visit
    #wdsFoo = suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% data.frame() %>% filter(slap_mark == getSlap(input$farms_qvr)) %>% arrange(desc(visit_on)) %>% slice(input$QVRs_byFarm_row_last_clicked)
    #nn = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% data.frame() %>% filter(assurance_number %in% unlist(strsplit(gsub("\\|","B",wdsFoo %>% pull(assurance_numbers)),"B"))) %>% pull(name)
    #updateTextInput(session, "QVR_comments", value = wdsFoo %>% pull(comments))
    #updateSelectInput(session, "QVR_indoors", selected = wdsFoo %>% pull(indoors))
    #updateNumericInput(session, "QVR_breeding",value = wdsFoo %>% pull(number_breeding))
    #updateNumericInput(session, "QVR_growers",value = wdsFoo %>% pull(number_nursery_grower))
    #updateNumericInput(session, "QVR_finishers_lte",value = wdsFoo[1,8])
   # updateNumericInput(session, "QVR_finishers",value = wdsFoo %>% pull(number_finishers_gte_50kg))
    #updateTextInput(session, "QVR_farmer",value = wdsFoo %>% pull(farmer_name))
    #updateSelectInput(session, "farms_source", selected = nn)
    #updateTextInput(session, "text_medAdmin",value = sub('.{1}', '',wdsFoo %>% pull(medAdmin)))
    #updateTextInput(session, "text_poorlyPigs",value = sub('.{1}', '',wdsFoo %>% pull(poorlyPigs)))
    #updateTextInput(session, "text_euthPigs",value = sub('.{1}', '',wdsFoo %>% pull(euthPigs)))
    #updateCheckboxInput(session, "check_medAdmin",value = as.numeric(stri_extract_first(wdsFoo %>% pull(medAdmin), regex="\\d+")))
    #updateCheckboxInput(session, "check_poorlyPigs",value = as.numeric(stri_extract_first(wdsFoo %>% pull(poorlyPigs), regex="\\d+")))
    #updateCheckboxInput(session, "check_euthPigs",value = as.numeric(stri_extract_first(wdsFoo %>% pull(euthPigs), regex="\\d+")))
  #},ignoreInit = TRUE)
  
  #observeEvent(input$QVR_write,{
    # send updated data to QVR table on shiny
    #var_farm = input$farms_qvr
    #var_indoors = input$QVR_indoors
    #var_farmID = suppressWarnings(tbl(pool,"farmList")) %>% filter(name == var_farm) %>% pull(farm_id)
    #var_already = suppressWarnings(tbl(pool,"farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame()
    #var_type = input$QVR_type
    #if (nrow(var_already) > 0) {
      #conn <- poolCheckout(pool)
      #sql = paste0('UPDATE farm_vaccinationSchedules set indoors = "', var_indoors,'", type = "', var_type,'" WHERE farm_id = ', var_farmID)
      #dbSendQuery(conn, sql)
      #poolReturn(conn)
    #} else {
      #var_row = data.frame("farm_id" = var_farmID, "indoors" = var_indoors, "type" = var_type)
      #dbWriteTable(pool, name = 'farm_vaccinationSchedules', value = var_row, overwrite = FALSE, append = TRUE, row.names = FALSE)
    #}
    #showModal(modalDialog(
      #title = "Vet Declaration",
      #HTML(paste("I confirm that the pigs on these premises are Ã¢ÂÂunder my care", 
             #"I have completed this Red Tractor Pigs Veterinary Report on the basis of my knowledge of the unit and using information supplied by the producer or his representative. and having physically witnessed all pig production areas of the farm today",
             #"I have reviewed the Veterinary Health Plan and updated it where necessary",
             #"I found no evidence of pigs experiencing unnecessary pain or distress",
             #"It is my view that the standard of management of supplementary piglet rearing accommodation on this farm is appropriate",
             #"Having carried out a quarterly review (documented separately), I recommend this farm performs tail docking (tick N/A if not docking and therefore no quarterly review)",
             #"Having carried out a quarterly review (documented separately), I recommend this farm performs tooth reduction (tick N/A if not reducing teeth and therefore no quarterly review)",
             #"Since the previous quarterly veterinary visit, reporting of relevant diseases to the AHDB Significant Diseases Charter or Scottish Pig Health Charter has been done in accordance with the relevant Charter Terms & Conditions (tick N/A if no relevant disease outbreaks have occurred)",
             #"The farmÃ¢ÂÂs Antibiotic Reduction Plan (where required following identification as a Persistent High User) is appropriate and there is evidence the actions are being implemented in line with the indicated timescales",
             #"Antibiotics prescribed for use on this unit are in accordance at all times with the Pig Veterinary SocietyÃ¢ÂÂs (PVS) Prescribing Principles for Antimicrobials, which reflect RUMA guidelines",
             #"Prescription of antibiotics for use on this unit is in accordance at all times with the Pig Veterinary SocietyÃ¢ÂÂs (PVS) Prescribing Principles for Antimicrobials, which reflect RUMA guidelines",
             #"I recommend unconditional continuing scheme registration"
             #, sep = "<br>")),
      #footer = tagList(
        #modalButton("Dismiss"),
        #actionButton("ok3", "OK",style = "color:white;background-color: red;")
      #)
    #))
    #observeEvent(input$ok3,{
      # after vet OKs
      #showModal(modalDialog(  
      #title = "Farmer Declaration",
      #HTML(paste("That to the best of my knowledge, the information supplied on this form and to my veterinary surgeon is correct."
        #,"That if I or anyone involved with this farm has been prosecuted within the last 12 months or if any prosecutions are pending for Animal Welfare, Animal Movements, Food Safety or Environmental offences my Assurance Certification Body has been informed."
        #,"That if I have been advised by my abattoir or by VMD of any positive residue results relating to my farm I have informed both my vet and my Assurance Certification Body."
        #,"That I take ultimate responsibility for correct antibiotic use on this farm. I have reviewed antibiotic use with my Veterinary Surgeon within the last 12 months and that at all times I am adhering to the treatment recommendations for antibiotic use prescribed by my Veterinary Surgeon."
        #, sep = "<br>")),
      #footer = tagList(
        #modalButton("Dismiss"),
        #actionButton("ok4", "OK",style = "color:white;background-color: red;")
      #)
      #))
      #observeEvent(input$ok4,{
        # after farmer OKs append QVR table
      #isolate({
        #wdsFoo = suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% data.frame() %>% filter(slap_mark == getSlap(input$farms_qvr), visit_on == as.character(input$visit_Date))
        #var_medAdmin =paste(as.numeric(input$check_medAdmin),input$text_medAdmin,collapse="")
        #var_poorlyPigs =paste(as.numeric(input$check_poorlyPigs),input$text_poorlyPigs,collapse="")
        #var_euthPigs =paste(as.numeric(input$check_euthPigs),input$text_euthPigs,collapse="")
        ### insert cbgQVR result here
        #var_vet_response = paste(input$cbgQVR, collapse ="|")
        #if (nrow(wdsFoo) == 0) {
          #if (length(input$farms_source) >0) {
            #gg = data.frame(getSlap(input$farms_qvr),as.character(input$visit_Date), paste(getFarmAN(as.character(input$farms_source)), collapse = "|"),input$QVR_comments, input$QVR_indoors, input$QVR_breeding, input$QVR_growers, input$QVR_finishers, input$QVR_type,input$QVR_RW, input$QVR_farmer,1,1,var_medAdmin,var_poorlyPigs,var_euthPigs,var_vet_response)
          #} else {
            #gg = data.frame(getSlap(input$farms_qvr),as.character(input$visit_Date), "", input$QVR_comments, input$QVR_indoors, input$QVR_breeding, input$QVR_growers, input$QVR_finishers, input$QVR_type,input$QVR_RW, input$QVR_farmer,1,1,var_medAdmin,var_poorlyPigs,var_euthPigs, var_vet_response)
          #}
            #var_Names = suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% select(-1) %>% data.frame() %>% names() 
            #print(1)
            #print(var_Names)
            #names(gg) = var_Names
            #print(head(gg))
            #dbWriteTable(pool, name = 'QVRs', value = gg, overwrite = FALSE, append = TRUE, row.names = FALSE)
            
            #output$QVRs_byFarm = DT::renderDT({
              #suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% filter(slap_mark %in% getSlap(input$farms_qvr)) %>% data.frame() %>% arrange(desc(visit_on))
            #},selection = 'single', escape = FALSE,rownames= FALSE)
            #}
        #removeModal()
    #})
      #},ignoreInit = TRUE)
  #},ignoreInit = TRUE)
  #},ignoreInit = TRUE)
  
  
#######  
  
# get functions
  
  # gets one id for another or data from AWS
  
  ######
  
  
  #getFarmAN = function (x) {
    ##req(credentials()$user_auth)
    #mm = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% data.frame()
    #if (x %in% mm$name) {
      #mm = filter(mm, name %in% x) %>% pull(assurance_number)
      #return(mm)
    #} else {
      #return(x)
    #}
  #}
  
  getSlap = function (x) {
    ##req(credentials()$user_auth)
    mm = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% data.frame()
    if (x %in% mm$name) {
      mm = filter(mm, name == x) %>% pull(slap_mark)
      return(mm)
    } else {
      return(x)
    }
  }
  
  getFarmName = function (x) {
    ##req(credentials()$user_auth)
    mm = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% data.frame()
    if (x %in% mm$farm_id) {
      mm = filter(mm, farm_id == x) %>% pull(name)
      return(mm)
    } else {
      return(x)
    }
  }
  
  getVisitID = function (x) {
    mm = prepareVHP() %>% filter(id == x) %>% pull(visit_id)
    return(mm)
  }
  
  getFarmID_slap = function (x) {
    ##req(credentials()$user_auth)
    mm = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% data.frame()
    if (x %in% mm$slap_mark) {
      mm = filter(mm, slap_mark %in% x) %>% pull(farm_id)
      return(mm)
    } else {
      return(x)
    }
  }
  
  
  
  #getSourceFarms <- function() {
    #inFile <- input$file1
    #if (!is.null(renderFoo())) {
      #wdsFoo = renderFoo()
      #wdsFoo = data.frame(wdsFoo, row.names = NULL)
      #if (names(wdsFoo)[3] == "assurance_numbers") {
       # x = slice(wdsFoo,as.integer(input$foo1_rows_selected)) %>%
       #   mutate (quarters = getQuarters(visit_on))
       # return(x)
     # } else {
    #    return(NULL)
    #  }
    #} else {
    #  return(NULL)  
   # }
  #}
  
  #getQuartersMedication <-  function () {
    #conn <- poolCheckout(pool)
    #sql = sprintf("SELECT EffDate, Quarters FROM scripts
                  #UNION SELECT InputDate, Quarters FROM poars")
    #mm = dbGetQuery(conn, sql) %>% arrange(desc(EffDate)) %>% pull(Quarters) %>% unique()
    #poolReturn(conn)
    #return(mm)
  #}
  
  ######
  # outputs
  
  #######
  # med audit
  #####
  #output$tab_AimsInput <- renderUI({
    #url <- a("AIMs Input", href="https://www.dropbox.com/s/kvlagvl15enlqs7/aimsinput.numbers?dl=1")
    #tagList("URL link:", url)
  #})
  
  #output$tab_RTInput <- renderUI({
    #url <- a("Red Tractor Input", href="https://www.dropbox.com/s/2ez6p79zpt2blj1/redtractor%20input%20forms.csv?dl=1")
    #tagList("URL link:", url)
  #})
  
  #output$RT_farms = DT::renderDT({
    #input$addToComments
    #mm = suppressWarnings(tbl(pool, "HealthStatus")) %>% dplyr::filter (str_detect(Comments, "Red Tractor")) %>% select(slap_mark, Comments) %>% data.frame()
    #nn = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% select(slap_mark, farm_id, name) %>% data.frame()
    #oo = suppressWarnings(tbl(pool, "visits")) %>% filter (type == "redTractor") %>% select(farm_id, date) %>% mutate(date = as.Date(date)) %>% group_by(farm_id) %>% summarise (max(date))    
    #mm = mm %>% left_join(nn, copy = T) %>% left_join(oo, copy = T) %>% data.frame()
    #mm
  #})
  
  #output$welly = renderUI({
    #absolutePanel(style = "overflow-y:scroll; max-height: 350px",
      #top = 0, right = 20, width = 280,
      #draggable = TRUE, fixed = TRUE,
      #wellPanel(
        #HTML(markdownToHTML(fragment.only=TRUE, text=c("Enter farm details here"
        #))),
        #splitLayout(numericInput("yearHerdSize", "Year:", value = format(Sys.Date(), "%Y"), min = 2001, max = 2025, step = 1, width = '85%'),actionButton('addHerd', 'Add:')),
        #numericInput("pigsSold", "finish pigs sold per year", value = 0, width = '75%'),
        #tableOutput("PigNos"),
        #numericInput("numSows", "average number of sows", value = 0, width = '75%'),
        #numericInput("weaned", "pigs weaned per year", value = 0, width = '75%'),
        #numericInput("offSow", "pigs sold off sow", value = 0, width = '75%'),
        #numericInput("weaners", "weaners sold per year", value = 0, width = '75%')
        #),
      #style = "opacity: 0.92"
    #)
  #})
  
  #output$PigNos = renderTable({
    #input$addHerd
    #validate(
      #need(input$farms_medication != "","select a farm")
    #)
    #var_ClientAccNo = preparePOARs() %>% filter(Name == input$farms_medication) %>% pull(ClientAccNo) %>% unique()
    #mm = suppressWarnings(tbl(pool, "pigNums")) %>% filter(ClientAccNo == var_ClientAccNo) %>% select(Year, PigsSold) %>% data.frame()  
    #mm}, rownames = FALSE)
  #####
  
  output$username <- reactive({
    session$user
  })
  
  #output$population_BPHS = renderUI({
    #input$import_BPHS
    #input$import_BPHS_Pauls
    #input$deleteFarmButton
    #var_date <- suppressWarnings(tbl(pool, "examinations")) %>% pull(DateAssessed)
    #dateRangeInput("population_BPHS", "restrict total population of examinations",start = as.Date(min(var_date)))
  #})
  
  output$disp_date <- renderPrint(input$disp_date)
  
  output$price_by_farm = DT::renderDT({ 
    input$addPharmacy
    date1 = local(input$disp_date)[1]
    date2 = local(input$disp_date)[2]
    var_price_by_farm = suppressWarnings(tbl(pool, "pharmacy")) %>% 
      filter(date >= date1 & date < date2, deleted == 0) %>%
      select(farm_id, date, quantity, batch_number) %>% 
      left_join(suppressWarnings(tbl(pool, "batchNumbers")) %>% 
                  select(batch_number, price), by = "batch_number") %>%
      left_join(suppressWarnings(tbl(pool, "farmList")) %>% 
                                   filter(vet_code == "Peddars") %>% 
                                   select(farm_id, name), by = "farm_id") %>%
      data.frame() %>% 
      group_by(name) %>% 
      summarise(cost = sum(quantity*price, na.rm = T))
  var_price_by_farm
  }, caption = 'Costings', selection = 'single', options = list(scrollY = "200",
                                                                scrollX = F,
                                                                fillContainer = T,
                                                                class = "display",
                                                                autoWidth = TRUE,
                                                                columnDefs = list(list(width = '50px', targets = "_all")),
                                                                paging = FALSE,
                                                                initComplete = JS("function(settings, json) {",
                                                                                                 "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                )), rownames = FALSE)
  
  
  output$training = DT::renderDT({
    #print(input$include_training + input$include_VHP > 0)
    input$farms_qvr
    var_farmID = getFarmID(input$farms_qvr)
    mm = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID, current == TRUE) %>% select(id, staff_name, training) %>% data.frame() %>% mutate(training = gsub("\\|",", ",training))
    #mm = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_id) %>% select(id, staff_name, training) %>% data.frame() %>% mutate(training = paste(unlist(strsplit(gsub("\\|","B",training),"B")), collapse = ", "))
    mm
    }, escape = FALSE, selection = 'single', rownames = FALSE)
  
  
  observeEvent(input$updateCredentials, {
  create_db(
  credentials_data = credentials,
  sqlite_path = "database.sqlite", # will be created
  passphrase = NULL
  #passphrase = "passphrase_wihtout_keyring"
  )
  })
  
  
  
  observeEvent(input$addStaffBtn,{
    var_name = input$addStaff
    var_farmName = input$farms_qvr
    var_farmID = suppressWarnings(tbl(pool, "farmList")) %>% select (farm_id, name) %>% filter(name == var_farmName) %>% pull(farm_id)
    wds_staff = data.frame("farm_id" = var_farmID, "staff_name" = var_name)
    dbWriteTable(pool, name = 'staff', value = wds_staff, overwrite = FALSE, append = TRUE, row.names = FALSE)
    output$training = DT::renderDT({
      #var_Farmid = getFarmID(input$farms_qvr)
      mm = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID, current == TRUE) %>% select(id, staff_name, training) %>% data.frame() %>% mutate(training = gsub("\\|",", ",training))
      mm
    }, escape = FALSE, selection = 'single', rownames = FALSE)
  },ignoreInit = TRUE)
  
  observeEvent(input$trainingBtn,{
    if (length(input$training_row_last_clicked) > 0) {
    var_farmID = getFarmID(input$farms_qvr)
    var_id = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID, current == TRUE) %>%
      data.frame() %>%
      slice(input$training_row_last_clicked) %>% pull(id)
    conn <- poolCheckout(pool)
    var_training = paste(input$cbgTraining, collapse ="|")
    var_date = as.character(input$visit_Date)
    sql = paste0('UPDATE staff set training = "', var_training,'" ,date = "', var_date,'" WHERE id = ', var_id)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    output$training = DT::renderDT({
      var_farmID = getFarmID(input$farms_qvr)
      mm = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID, current == TRUE) %>% select(id, staff_name, training) %>% data.frame() %>% mutate(training = gsub("\\|",", ",training))
      mm
    }, escape = FALSE, selection = 'single', rownames = FALSE)
    }
  },ignoreInit = TRUE)
  
  observeEvent(input$addVaccSchedule,{
    var_farmID = getFarmID(input$farms_qvr)
    var_schedule = unique(c(input$cbgVaccSchedule1,input$cbgVaccSchedule2,input$cbgVaccSchedule3,input$cbgVaccSchedule4))
    var_schedule = paste(var_schedule, collapse = "|")
    var_schedule_farms = suppressWarnings(tbl(pool, "farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame()
    var_type = input$farm_type_vaccination
    
    
    
    
    if (nrow(var_schedule_farms) > 0) {
      conn <- poolCheckout(pool)
      sql = paste0('UPDATE farm_vaccinationSchedules set vaccination_schedule = "', var_schedule,'" WHERE farm_id = ', var_farmID)
      dbSendQuery(conn, sql)
      sql = paste0('UPDATE farm_vaccinationSchedules set type = "', var_type,'" WHERE farm_id = ', var_farmID)
      dbSendQuery(conn, sql)
      poolReturn(conn)
      
    } else {
      var_row = data.frame("farm_id" = var_farmID, "vaccination_schedule" = var_schedule)
      dbWriteTable(pool, name = 'farm_vaccinationSchedules', value = var_row, overwrite = FALSE, append = TRUE, row.names = FALSE)
      }
    },ignoreInit = TRUE)
  
  observe({
    input$training_row_last_clicked
    input$farms_qvr
    #isolate(print(length(input$training_row_last_clicked)))
    if (isolate(length(input$training_row_last_clicked)) > 0 ) {
    var_farmID = isolate(getFarmID(input$farms_qvr))
    var_id = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID, current == TRUE) %>% select(id, staff_name, training) %>% data.frame() %>% slice(input$training_row_last_clicked) %>% pull(id)
    var_training = suppressWarnings(tbl(pool,"staff")) %>% filter(id == var_id) %>% pull(training)
    var_selected = unlist(strsplit(gsub("\\|","B",var_training),"B"))
    updateCheckboxGroupButtons(session,
                             "cbgTraining",
                             selected = var_selected
                             )
    }
    })
  
  observe({
    if (length(input$farms_qvr) > 0) {
    var_farmID = getFarmID(input$farms_qvr)
    var_farmType = suppressWarnings(tbl(pool, "farmList")) %>% filter(farm_id == var_farmID) %>% data.frame() %>% pull(type)
    print(var_farmType)
    var_farmType = ifelse(var_farmType == 2,"sow",ifelse(var_farmType == 5, "boar_stud",""))
    #var_id = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID)  %>% data.frame() %>% pull(vaccine_schedule)
    #var_schedule = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(gilts ==T) %>% data.frame() %>% pull(label)
    #var_values = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(gilts ==T) %>% data.frame() %>% pull(id)
    var_selected = suppressWarnings(tbl(pool, "farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame() %>% pull(vaccination_schedule)
    var_selected = unlist(strsplit(gsub("\\|","B",var_selected),"B"))
    updateCheckboxGroupButtons(
      inputId = "cbgVaccSchedule1",
      selected = var_selected
    )
    updateCheckboxGroupButtons(
      inputId = "cbgVaccSchedule2",
      selected = var_selected
    )
    updateCheckboxGroupButtons(
      inputId = "cbgVaccSchedule3",
      selected = var_selected
    )
    updateCheckboxGroupButtons(
      inputId = "cbgVaccSchedule4",
      selected = var_selected
    )
    updateTextInput(session, "farm_type_vaccination",value = var_farmType)
    }
  })
  
  #output$QVR_indoors = renderUI({
    #var_farm = input$farms_qvr
    #var_farmID = suppressWarnings(tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(farm_id)
    #var_selected = suppressWarnings(tbl(pool, "farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame() 
    #if (nrow(var_selected) > 0) {
      #var_selected = var_selected %>% pull(indoors)
    #} else {
      #var_selected = "indoors"
    #}
    #selectInput("QVR_indoors", "Indoors", c("indoors", "outdoors"), var_selected)
  #})
  
  
  #output$QVR_type = renderUI({
    #var_farm = input$farms_qvr
    #var_farmID = suppressWarnings(tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(farm_id)
    #var_selected = suppressWarnings(tbl(pool, "farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame() 
    #if (nrow(var_selected) > 0) {
      #var_selected = var_selected %>% pull(type)
    #} else {
      #var_selected = "wean_to_finish"
    #}
    #selectInput("QVR_type", "type",c("farrow_to_finish" = "farrow_to_finish", "sow" = "sow", "nursery" = "nursery", "finisher" = "finisher", "wean_to_finish" = "wean_to_finish","boar_stud"="boar_stud"), var_selected)
  #})
  
  #output$cbgVaccSchedule2 = renderUI({
    #var_farmID = getFarmID(input$farms_qvr)
    #var_schedule = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(sows ==T) %>% data.frame() %>% pull(label)
    #var_values = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(sows ==T) %>% data.frame() %>% pull(id)
    #var_selected = suppressWarnings(tbl(pool, "farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame() %>% pull(vaccination_schedule)
    #var_selected = unlist(strsplit(gsub("\\|","B",var_selected),"B"))
    #checkboxGroupButtons(
      #inputId = "cbgVaccSchedule2",
      #label = "Vaccinations Sows",
      #choiceNames = var_schedule,
      #choiceValues = var_values,
      #selected = var_selected,
      #status = "primary",
      #checkIcon = list(
    #    yes = icon("ok", 
    #               lib = "glyphicon"),
    #    no = icon("remove",
   #               lib = "glyphicon"))
   # )
  #})

  #output$cbgVaccSchedule3 = renderUI({
    #var_farmID = getFarmID(input$farms_qvr)
    #var_id = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID)  %>% data.frame() %>% pull(vaccine_schedule)
    #var_schedule = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(boars ==T) %>% data.frame() %>% pull(label)
    #var_values = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(boars ==T) %>% data.frame() %>% pull(id)
    #var_selected = suppressWarnings(tbl(pool, "farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame() %>% pull(vaccination_schedule)
    #var_selected = unlist(strsplit(gsub("\\|","B",var_selected),"B"))
    #checkboxGroupButtons(
      #inputId = "cbgVaccSchedule3",
      #label = "Vaccinations Boars",
      #choiceNames = var_schedule,
      #choiceValues = var_values,
      #selected = var_selected,
      #status = "primary",
      #checkIcon = list(
        #yes = icon("ok", 
          #         lib = "glyphicon"),
        #no = icon("remove",
         #         lib = "glyphicon"))
    #)
  #})
  
  #output$cbgVaccSchedule4 = renderUI({
    #var_farmID = getFarmID(input$farms_qvr)
    #var_schedule = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(piglets ==T) %>% data.frame() %>% pull(label)
    #var_values = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(piglets ==T) %>% data.frame() %>% pull(id)
    #var_selected = suppressWarnings(tbl(pool, "farm_vaccinationSchedules")) %>% filter(farm_id == var_farmID) %>% data.frame() %>% pull(vaccination_schedule)
    #var_selected = unlist(strsplit(gsub("\\|","B",var_selected),"B"))
    #checkboxGroupButtons(
      #inputId = "cbgVaccSchedule4",
      #label = "Vaccinations Piglets",
      #choiceNames = var_schedule,
      #choiceValues = var_values,
      #selected = var_selected,
      #status = "primary",
      #checkIcon = list(
        #yes = icon("ok", 
            #       lib = "glyphicon"),
        #no = icon("remove",
             #     lib = "glyphicon"))
    #)
  #})
  
  #output$feed_name = renderUI({
    #selectInput("sb_feed","feed name",suppressWarnings(tbl(pool, "feedList")) %>% pull(feed))
  #})
  
  #output$farms_script = renderUI({
    #selectInput("farms_script","farm",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame() %>% select(name))
  #})
  
  ##########hide
  #output$farms_script_delivery = renderUI({
    #validate(
      #need(input$cbxDeliverElsewhere == T,"if you want delivered to a different farm check above")
    #)
    #selectInput("farms_script_delivery","delivery farm",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame() %>% select(name))
  #})
  ######
  
  #output$cbgProblems = renderUI({
    #validate(
      #need(!is.null(input$batch_table_rows_selected[length(input$batch_table_rows_selected)]), "please select batch"),
      #need(prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted))  %>% data.frame() %>% nrow() >= input$batch_table_rows_selected[length(input$batch_table_rows_selected)], "please select batch")
    #)
    #var_batchID = prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted)) %>% data.frame() %>% arrange(desc(date)) %>% slice(input$batch_table_rows_selected[length(input$batch_table_rows_selected)]) %>% pull(id)
    #var_problems = suppressWarnings(tbl(pool, "batch_peddars")) %>% filter(id == var_batchID) %>% pull(problems)
    #var_selected = unlist(strsplit(gsub("\\|","B",var_problems),"B"))
    #checkboxGroupButtons(
      #inputId = "cbgProblems",
      #label = "What problems",
      #choices = c("Salmonella", 
      #            "coughing weaners", "coughing growers", "coughing finishers","wasting","meningitis weaners","meningitis growers", "mycoplasma lameness"),
      #selected = var_selected,
      #status = "primary",
      #checkIcon = list(
      #  yes = icon("ok", 
       #            lib = "glyphicon"),
      #  no = icon("remove",
      #            lib = "glyphicon"))
   # )
  #})
  
  
  #output$insertAP = renderUI({
    #input$visits
    #updateNumericInput(session, "apnum",
                       #value = 0)
    #actionButton('insertAP', 'Insert')
  #})
  
  #output$insertBtn = renderUI({
    #input$visits
    #updateNumericInput(session, "smbernum",
                       #value = 0)
    #actionButton('insertBtn', 'Insert')
  #})
  
  output$vetDec_details = DT::renderDT({
    if (input$include_qvr == T) {
      validate(
        need(input$farms_qvr!= "" & input$quarters_qvr!= "","select a valid farm and quarter")
      )
      var_vetDec_details()
    }
  })
  
  #output$vetDec_confirmation = renderTable({
    #if (input$include_qvr == T) {
      #validate(
        #need(input$farms_qvr!= "" & input$quarters_qvr!= "","select a valid farm and quarter")
      #)
      #var_vetDec_confirmation()
    #}
  #})
  
  #output$farmDetails = renderText({
    #if (input$include_qvr == T) {
      #var_selectedQVR = suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% filter(slap_mark %in% getSlap(input$farms_qvr)) %>% data.frame() %>% arrange(desc(visit_on))
      #var_extraDetails = suppressWarnings(tbl(pool,"farmList")) %>% select (name, cph, slap_mark, postcode, assurance_number)
      #var_selectedQVR = var_selectedQVR %>% left_join(var_extraDetails, by = "slap_mark", copy = TRUE) %>% slice(input$QVRs_byFarm_row_last_clicked)      
      #validate(
        #need(input$farms_qvr!= "" & input$quarters_qvr!= "","select a valid farm and quarter")
      #)
      #wds_farmDetails = paste(var_selectedQVR[,"name"]," ",var_selectedQVR[,"postcode"], ", slap mark - ",var_selectedQVR[,"slap_mark"], var_selectedQVR[,"assurance_number"], var_selectedQVR[,"cph"], "\n ",var_selectedQVR[,"comments"],"\n","\n",collapse="")
      #var_farmDetails %>% wds_farmList %>% select(name, postcode, slap_mark, assurance_number, farm_id)
      #wds_farmDetails
    #}
  #})
  
  #output$vetDetails = renderTable({
    #if (input$include_qvr == T) {
      #validate(
        #need(input$farms_qvr!= "" & input$quarters_qvr!= "","select a valid farm and quarter")
      #)
      #var_vetDetails()
    #}
  #})
  
  #output$stockDetails = renderTable({
    #if (input$include_qvr == T) {
      #validate(
        #need(input$farms_qvr!= "" & input$quarters_qvr!= "","farm and quarter")
      #)
      #var_stockDetails()
    #}
  #})
  
  #output$movements = renderTable ({
    #if (input$include_qvr == T) {
      #var_movements()
    #}
  #})
  
  #output$farmerDec = renderTable({
    #var_farmerDec
  #})
  
  #output$health_table = DT::renderDT({
    #nn = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% select(slap_mark, name)
    #mm = prepareHealthData() %>% left_join(nn, by=c("Slap.No." = "slap_mark"), copy=T)  %>% select (1,7,2:6) %>% arrange(desc(Date)) %>% data.frame()
    #mm
  #})
  
  
  #output$lab_select = renderUI({
    #selectInput("lab_select","test",c("All",suppressWarnings(tbl(pool, "lab_Data")) %>% pull(Analyte)))
  #})
  
  #output$farms_lab = renderUI({
    ##req(credentials()$user_auth)
    #selectInput("farms_lab","farm",c(suppressWarnings(tbl(pool, "farmList")) %>% pull(name)),multiple=TRUE)
  #})
  
  
  ########################################
  ########################################
  #output$farms_pharmacy = renderUI({
    #selectInput("farms_pharmacy","farm",c("",(suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name)), "Marks Van", "Jims Van","Peters Van"))
  #})
  
  observe({
    if(length(input$products_pharmacy) > 0 & length(input$farms_pharmacy) > 0) {
    var_farm = isolate(input$farms_pharmacy)
    #print(var_farm)
    var_farm_id = suppressWarnings(tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(farm_id)
    #print(var_farm_id)
    var_product = input$products_pharmacy
    #print(var_product)
    var_product_id = suppressWarnings(tbl(pool, "products")) %>% filter(product == var_product) %>% pull(id)
    #print(var_product_id)
    if(length(var_farm_id) > 0 & length(var_product_id) > 0) {
    nn = suppressWarnings(tbl(pool, "pharmacy")) %>% filter(farm_id == var_farm_id, product_id == var_product_id) %>% pull(disease)
    #print(nn)
    updateSelectInput(session, "disease_pharmacy", selected = nn[length(nn)])
    }
    }
  })
  
  
  output$mortality_monthly = renderPlot ({
    
  prepareMortality <- function () {
    #var_deleted = as.integer(var_deleted)
    var_deleted = FALSE
    mm = paste0(" WHERE t1.deleted = 0")
    nn = paste0(" , t1.deleted")
    conn <- poolCheckout(pool)
    sql = sprintf("SELECT t1.id, t1.current, t2.name, t3.name AS 'source', t1.date, t1.pigs, t1.av_weight, t1.mortality %s 
                FROM batch_peddars t1
                JOIN farmList t2 on t1.farm_id = t2.farm_id
                JOIN farmList t3 on t1.source_id = t3.farm_id
                %s ORDER BY date DESC", nn, mm)
    wds_batches = dbGetQuery(conn, sql)
    poolReturn(conn)
    wds_batches
}
gg = prepareMortality()
df_gg = gg %>% filter(date > (today() - 240) | current == 0) %>%
  mutate(current = ifelse(current == 1, "current", "closed")) %>% 
  group_by(month = lubridate::floor_date(as.Date(date), "month"), current) %>% 
  filter (month >= "2023-07-01", av_weight < 12) %>% 
  summarise(mortality = sum(mortality)/sum(pigs), tot_pigs = sum(pigs))
maxx = df_gg %>% pull(mortality) %>% max()
mm = ggplot(df_gg %>% data.frame(), aes(x = as.Date(month), y = mortality, label = paste0(round(mortality,3) *100, "%\n", tot_pigs, " pigs"))) + 
  geom_bar(stat="identity") + 
  geom_label_repel(size = 3, position=position_dodge2(.9), fill = alpha(c("white"),0.5)) +
  facet_grid(current ~.,scales = "free_y") + 
  scale_x_date(date_breaks = "1 months", date_labels = "%b %y") + 
  scale_y_continuous(limits = c(0, maxx + .01),labels = percent) + 
  labs(title = "monthly mortality", x = "month filled") +
  theme(axis.text.x = element_text(angle = -45, vjust=0))
print(mm)

})
  
  
  output$pharmacy_table = DT::renderDT({
    #input$approvePharmacy
    input$farms_pharmacy
    rv$result_pharmacy
    var_farm = input$farms_pharmacy
    if (var_farm != "") {
      wds_phar = preparePharmacy7() %>% filter(name == var_farm) %>% arrange(desc(id)) %>% select(-product_id)
    } else {
      wds_phar =preparePharmacy7() %>% arrange(desc(id)) %>% select(-product_id)
    }
    datatable(wds_phar %>% data.frame(), caption = htmltools::tags$caption("Pharmacy to be approved", style="color:red"), editable = T, rownames = F, options = list(scrollY = "300",
                                                          scrollX = TRUE,
                                                          fillContainer = T,
                                                          class = "display",
                                                          paging = FALSE,
                                                          initComplete = JS("function(settings, json) {",
                                                                            "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                          ))) %>% formatStyle(
                                                            columns = 10,
                                                            color = "red") %>% 
      formatStyle("resolution", target = 'row', backgroundColor = styleEqual(NA, "lightblue"))}, escape = FALSE, selection = 'multiple')
  
  
  output$pharmacy_table_approved = DT::renderDT({
    #input$approvePharmacy
    #input$deletePharmacy
    rv$result_pharmacy_approved
    input$farms_pharmacy
    var_farm = input$farms_pharmacy
    if (var_farm != "") {
      wds_phar = preparePharmacy7(0,1) %>% filter(name == var_farm) %>% arrange(desc(id)) %>% select(-product_id)
    } else {
      wds_phar =preparePharmacy7(0,1) %>% arrange(desc(id)) %>% select(-product_id)
    }
    #wds_phar = wds_phar %>% inner_join(tbl(pool, "pharmacy_approvals") %>% select(pharmacy_id, "approved_by" = user), by = c("id" = "pharmacy_id"), copy = T)
    datatable(wds_phar %>% data.frame() , caption = htmltools::tags$caption("Pharmacy approved", style="color:red"), editable = T, rownames = F, options = list(scrollY = "300",
                                                                   scrollX = TRUE,
                                                                   fillContainer = T,
                                                                   class = "display",
                                                                   paging = FALSE,
                                                                   initComplete = JS("function(settings, json) {",
                                                                                     "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                   ))) %>% formatStyle(
                                                                     columns = 10,
                                                                     color = "red") %>% 
      formatStyle("resolution", target = 'row', backgroundColor = styleEqual(NA, "lightblue"))}, escape = FALSE, selection = 'multiple')
  
  
  
  
  
  
  output$ggTails = renderPlotly({
  if (length(input$include_TBR) > 0) {
    if (input$include_TBR == T) {
    var_farmID = getFarmID(input$farms_qvr)
    if (input$farmType_tails == "breeding") {
      bb = tbl(pool, "batch_peddars") %>% 
        filter(current == 0, deleted == 0, source_id == var_farmID)  %>% 
        mutate("date" = as.character(date)) %>% 
        left_join(tbl(pool, "grouping"), by = c("id" = "batch_id")) %>%
        filter(date > "2023-04-01") %>% select(group_id, farm_id, date, tails) %>% 
        data.frame() %>% 
        mutate("date" = format(as.Date(date), '%Y%m')) %>% 
        distinct() %>% group_by(date, tails)
      var_title = "Tailbiting reported in completed batches sourced from "
    } else {
      bb = tbl(pool, "batch_peddars") %>% 
        filter(current == 0, deleted == 0, farm_id == var_farmID)  %>% 
        mutate("date" = as.character(date)) %>%
        left_join(tbl(pool, "grouping"), by = c("id" = "batch_id")) %>%
        filter(date > "2023-04-01") %>% select(group_id, farm_id, date, tails) %>% 
        data.frame() %>%
        mutate("date" = format(as.Date(date), '%Y%m')) %>% 
        distinct() %>% group_by(date, tails)
      var_title = "Tailbiting reported in completed batches at "
    }
      mm = bb %>% count() %>% ungroup() %>% mutate(date = as.Date(paste0(date,"01"), format = "%Y%m%d"))
      nn = mm %>% complete(date, tails) %>% mutate(n = ifelse(is.na(n),0,n), tails = as.character(tails)) %>% rename("batches" = "n")
      nn$tails = factor(nn$tails)
      levels(nn$tails) = c("none", "mild", "moderate","severe")
      plot2 = ggplot(nn, aes(x = date, y = batches, fill = tails), xlab="month") +
        geom_bar(stat = "identity", position = "dodge2", width = 30) + 
        #scale_fill_discrete(breaks = c("0","1","2","3"), labels=c("none", "mild", "moderate","severe")) + 
        geom_text(aes(label = batches), position = position_dodge(30), vjust = -0.5, size = 4, color = "black") +
        scale_fill_manual("tails damage", values = c("none" = "lightgreen", "mild" = "blue", "moderate" = "orange", "severe" = "red")) +
        labs(y = "completed batches", x = "month filled", title = paste0(var_title, input$farms_qvr)) + 
        theme(legend.position='right')
      ggplotly(plot2)
    }}
  })
  
  output$ggTails2 = renderPlotly({
  if (input$include_TBR == T) {
    if (input$farmType_tails == "nursery") {
      var_farmID = getFarmID(input$farms_qvr)
      bb = tbl(pool, "batch_peddars") %>% 
        filter(current == 0, deleted == 0, source_id == var_farmID)  %>% 
        mutate("date" = as.character(date)) %>% 
        filter(date > "2023-04-01") %>% select(id, farm_id, date, tails) %>% 
        data.frame() %>% 
        mutate("date" = format(as.Date(date), '%Y%m')) %>% group_by(date, tails)
      var_title = "Tailbiting reported in completed batches sourced from " 
      
      mm = bb %>% count() %>% ungroup() %>% mutate(date = as.Date(paste0(date,"01"), format = "%Y%m%d"))
      
      nn = mm %>% complete(date, tails) %>% mutate(n = ifelse(is.na(n),0,n), tails = as.character(tails)) %>% rename("batches" = "n")
      nn$tails = factor(nn$tails)
      
      
      levels(nn$tails) = c("none", "mild", "moderate","severe")
      
      plot1 = ggplot(nn, aes(x = date, y = batches, fill = tails)) +  
        geom_bar(stat = "identity", position = "dodge2", width = 30) + 
        geom_text(aes(label = batches), position = position_dodge(30), vjust = -0.5, size = 4, color = "black")  + 
        #scale_fill_discrete("severity", breaks = c("0","1","2","3"), labels=c("none", "mild", "moderate","severe")) + 
        #scale_colour_brewer(palette="Set1") + 
        scale_fill_manual("tails damage", values = c("none" = "lightgreen", "mild" = "blue", "moderate" = "orange", "severe" = "red")) +
        labs(y = "completed batches", x = "month filled", title = paste0(var_title, input$farms_qvr)) + 
        theme(legend.position='right')
      ggplotly(plot1)
    }
  }
  })
  
  
  
  
  output$total_pigs_weaned = renderPlotly({
    validate(
      need(input$cbx_source == TRUE, "1 doesn't = 2") 
    )
    wds_plot = makeBatches_source() %>% filter(av_weight < 10, av_weight > 2)
    wds_plot$arrival = as.Date(wds_plot$arrival)
    wds_plot$Weight = wds_plot$pigs
    wds_pander = wds_plot %>% filter(arrival > "2022-09-09" ) %>%
      mutate("week1" = format(as.Date(arrival), "%y%V"), "week2" = format(as.Date(arrival), "%Y-wk%V")) %>% 
      group_by(week1, week2) %>%
      summarise(av_weight = weighted.mean(av_weight, weight = pigs), farm_name = paste(farm_name,collapse = "\n" ), pigs= sum(pigs)) %>%
      ungroup() %>%
      arrange(desc(week1)) %>% 
      select("nursery" = farm_name, "date" = week2, "av weight" = av_weight, pigs, "week" = week1)
    wds_pander$week = nrow(wds_pander):1
    wds_pander$batch = rev(head(rep(c("berwick","crox", "brandon"),ceiling(nrow(wds_pander)/3)),nrow(wds_pander)))
    z=ggplot(wds_pander, aes(x = week, y = pigs, text = date)) + geom_point(aes(color = batch)) + geom_smooth(aes(group = 1),fill = "blue") + scale_color_manual(values = c("red", "blue", "green")) +
      #scale_x_date(date_breaks = "3 months", date_labels = "%b %y") + scale_y_continuous(limits = c(2, #NA)) +
      theme(axis.text.x = element_text(angle = 45)) +
      scale_x_continuous(breaks = wds_pander$week, labels = wds_pander$date)  +
      labs(title = paste0("Total pigs weaned across all farms"))
    ggplotly(z,tooltip = c("batch","date", "pigs"))
  })
  
  output$total_pigs_weaned_batch = renderPlotly({
    validate(
      need(input$cbx_source == TRUE, "1 doesn't = 2") 
    )
    wds_plot = makeBatches_source() %>% filter(av_weight < 10, av_weight > 2)
    wds_plot$arrival = as.Date(wds_plot$arrival)
    wds_plot$Weight = wds_plot$pigs
    wds_pander = wds_plot %>% filter(arrival > "2022-09-09" ) %>%
      mutate("week1" = format(as.Date(arrival), "%y%V"), "week2" = format(as.Date(arrival), "%Y-wk%V")) %>% 
      group_by(week1, week2) %>%
      summarise(av_weight = weighted.mean(av_weight, weight = pigs), farm_name = paste(farm_name,collapse = "\n" ), pigs= sum(pigs)) %>%
      ungroup() %>%
      arrange(desc(week1)) %>% 
      select("nursery" = farm_name, "date" = week2, "av weight" = av_weight, pigs, "week" = week1)
    wds_pander$week = nrow(wds_pander):1
    wds_pander$batch = rev(head(rep(c("berwick","crox", "brandon"),ceiling(nrow(wds_pander)/3)),nrow(wds_pander)))
    wds_pander$date2 = as.Date(paste0(wds_pander$date,4),"%Y-wk%W%u")
    z=ggplot(wds_pander, aes(x = week, y = pigs, text = date2)) + geom_point(aes(color = batch)) + 
      scale_color_manual(values = c("red", "blue", "green")) + 
      geom_smooth(aes(color=batch, group = batch),se = FALSE) + 
      #scale_x_date(date_breaks = "3 months", date_labels = "%b %y") + scale_y_continuous(limits = c(2, #NA)) +
      theme(axis.text.x = element_text(angle = 45)) +
      scale_x_continuous(breaks = wds_pander$week, labels = wds_pander$date) + 
      labs(title = paste0("Total pigs weaned across all farms"))
    ggplotly(z,tooltip = c("batch","date2", "pigs"))
  
  })
  
  output$batch_table = DT::renderDT({
    input$farms_qvr
    input$chbx_includeDeleted
    mm = prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted))  %>% data.frame() %>% arrange(desc(date))
    if (isolate(input$chbx_includeDeleted) == TRUE) {
      names(mm) = c("Batch","Farm", "Source Farm", "arrival", "no. pigs", "average weight", "mortality", "deleted")
    } else {
      names(mm) = c("Batch","Farm", "Source Farm", "arrival", "no. pigs", "average weight", "mortality")
    }
      datatable(mm, editable = isolate(input$chbx_includeDeleted)
  )}, caption = 'Batches', escape = FALSE, selection = list(mode = "multiple", selected = NULL,target = "row")
, options = list(scrollY = "200",
                                                                               scrollX = TRUE,
                                                                               fillContainer = T,
                                                                               class = "display",
                                                                               paging = FALSE,
                                                                               initComplete = JS("function(settings, json) {",
                                                                                                 "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                               )), rownames = FALSE)
  
  
  
  
  output$farm_mortality = renderPlotly({
    validate(
      need(input$chbx_include_mortality == TRUE, "") 
    )
    mm = prepareBatches(input$farms_qvr)  %>% data.frame() %>% arrange(desc(date))
    mm = mm %>% left_join(tbl(pool, "grouping"),by = c("id"="batch_id"),copy = T) %>% 
      mutate(group_id = ifelse(is.na(group_id), id, group_id)) %>% group_by(group_id) %>% 
      summarise(date = max(date), mort = sum(mortality)/sum(pigs)) %>% filter(date > "2023-04-06") %>%
      data.frame()
    mm = ggplot(mm %>% data.frame() %>% filter(!is.na(mort)), aes(x = as.Date(date), y = mort)) + geom_bar(stat="identity")  + scale_x_date(date_breaks = "1 months", date_labels = "%b %y") + 
      scale_y_continuous(limits = c(0, 0.30),labels = percent) + labs(title = "mortality", x = "month filled") +
      scale_x_date(limits = c(as.Date("2023-01-01"),as.Date("2025-01-01")))
    ggplotly(mm)
  })
  
  
  output$farm_ADG = renderPlotly({ 
    validate(
      need(input$chbx_include_mortality == TRUE, "") 
    )
  mm = tbl(pool, "batch_peddars") %>% left_join(tbl(pool,"grouping"), by = c("id" = "batch_id")) %>% 
    left_join(tbl(pool,"farmList") %>% select(farm_id, name), by = c("farm_id" = "farm_id")) %>% 
    filter(date > "2023-03-01", current == 0, deleted == 0) %>% 
    select(name, "date_in" = date, "batch_id" = id, group_id, "pigs_in" = pigs, "weight_in" = av_weight) %>% 
    left_join(tbl(pool, "pigs_out"), by = "batch_id") %>% data.frame() %>% 
    group_by(name, batch_id, group_id) %>% 
    summarise(pigs_out = sum(pigs), pig_days = sum(as.numeric(as.Date(date)-as.Date(date_in))*pigs), pig_weight = sum(pigs*(av_weight-weight_in)), date_filled = min(date_in)) %>% 
    ungroup()  %>% 
    mutate(group_id = ifelse(is.na(group_id),batch_id,group_id)) %>% 
    select(group_id, pig_days,pig_weight, name, date_filled) %>% 
    filter(name==local(input$farms_qvr)) %>% 
    group_by(group_id) %>% 
    summarise("adg" = sum(pig_weight)/sum(pig_days), "date_filled" = min(date_filled)) 
  
  
  mm = ggplot(mm %>% filter(!is.na(adg)), aes(x = as.Date(date_filled), y = adg, label = round(adg,2))) + 
    geom_bar(stat="identity") + 
    geom_text(stat = "identity", nudge_y = 0.01, colour = "blue") +
    scale_x_date(limits = c(as.Date("2023-01-01"),as.Date("2025-01-01"))) +
    coord_cartesian(ylim=c(0.35,1.1))
  
  ggplotly(mm)
  #print(mm)
  })
  
  
  output$batch_comments = DT::renderDT({
    validate(
      need(!is.null(input$batch_table_rows_selected[length(input$batch_table_rows_selected)]), ""),
      need(prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted))  %>% data.frame() %>% nrow() >= input$batch_table_rows_selected[length(input$batch_table_rows_selected)], "")
    )
    var_batch = prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted)) %>% 
      slice(as.numeric(input$batch_table_rows_selected[length(input$batch_table_rows_selected)])) %>% 
      pull(id)
    var_batch = as.numeric(var_batch)
    mm = suppressWarnings(tbl(pool, "batch_comments")) %>% 
      filter(batch_id == var_batch) %>% 
      select(date,comment) %>% 
      data.frame() %>%
      arrange(desc(date))
      mm
  }, caption = 'Comments', escape = FALSE, selection = 'single', options = list(scrollY = "200",
                                                                                scrollX = TRUE,
                                                                                fillContainer = T,
                                                                                class = "display",
                                                                                paging = FALSE,
                                                                                initComplete = JS("function(settings, json) {",
                                                                                                  "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                )), rownames = FALSE)
  
  
  
  
  
  
  makeBatches_source = function (var_farm = "") {
    var_sourceID = getFarmID(var_farm)
    if (var_farm != ""){
      var_batches = suppressWarnings(tbl(pool, "batch_peddars"))  %>% filter(source_id == var_sourceID, deleted == 0) 
    } else {
      var_batches = suppressWarnings(tbl(pool, "batch_peddars"))  %>% filter( deleted == 0) %>% select(-farm_id) %>% rename(farm_id = source_id)
    }
    var_farmNames = var_batches %>% 
      left_join(select(suppressWarnings(tbl(pool, "farmList")), farm_id, name)) %>% 
      select(id, farm_id, name, "arrival" = date, av_weight, pigs, mortality, problems)
    var_batches = var_batches %>% pull(id) %>% as.numeric()
    var_comments = suppressWarnings(tbl(pool, "batch_comments")) %>% filter(batch_id %in% var_batches) %>% 
      right_join(var_farmNames, by = c("batch_id" = "id")) %>% 
      mutate(comment = ifelse(is.na(comment), "no comments" ,paste(date, comment, sep = ": "))) %>%
      select(batch_id, name, comment, arrival, av_weight, pigs, problems) %>%
      data.frame() %>%
      group_by(batch_id, name, av_weight) %>% 
      mutate(comment = paste0(comment,collapse = "<br/>"),problems = gsub("\\|","<br/>",problems)) %>%
      distinct() %>% arrange (desc(arrival)) %>% 
      select("farm_name" = name, arrival, comment, av_weight, pigs, problems) 
  }
  
  makeBatches_source2 = function (var_farm = NULL) {
    if (!is.null(var_farm)) {
      var_sourceID = getFarmID(var_farm)
      var_batches = suppressWarnings(tbl(pool, "batch_peddars"))  %>% 
        filter(source_id == var_sourceID, deleted == 0) 
    } else {
      var_sourceID = suppressWarnings(tbl(pool, "farmList")) %>% filter(current == 1) %>% pull(farm_id)
      var_batches = suppressWarnings(tbl(pool, "batch_peddars"))  %>% 
        filter(deleted == 0, source_id %in% var_sourceID) 
    }
    var_farmNames = var_batches %>% inner_join(filter(suppressWarnings(tbl(pool, "farmList")), type == 2) %>% select(farm_id, name), by = c("source_id" = "farm_id")) %>% 
      select(id, name, "arrival" = date, av_weight, pigs, mortality, problems)
    var_batches = var_batches %>% pull(id) %>% as.numeric()
    var_comments = suppressWarnings(tbl(pool, "batch_comments")) %>%
      filter(batch_id %in% var_batches) %>% 
      right_join(var_farmNames, by = c("batch_id" = "id")) %>% 
      mutate(comment = ifelse(is.na(comment), "no comments" ,paste(date, comment, sep = ": "))) %>%
      select(batch_id, name, comment, arrival, av_weight, pigs, problems) %>%
      data.frame() %>%
      group_by(batch_id, name, av_weight) %>% 
      mutate(comment = paste0(comment,collapse = "<br/>"),problems = gsub("\\|","<br/>",problems)) %>% 
      distinct() %>% 
      arrange (desc(arrival)) %>% 
      select("source_name" = name, arrival, comment, av_weight, pigs, problems) 
  }
  
  output$batch_comments_source = DT::renderDT({
    input$cbx_source
    validate(
      need(input$cbx_source == TRUE, "1 doesn't = 2") 
    )
    makeBatches_source(input$farms_qvr) 
  }, caption = paste0('Comments from ',input$farms_qvr, ' as a source'), escape = FALSE, selection = 'single', options = list(scrollY = "400",
                                                                                scrollX = TRUE,
                                                                                fillContainer = T,
                                                                                class = "display",
                                                                                paging = FALSE,
                                                                                initComplete = JS("function(settings, json) {",
                                                                                                  "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                )), rownames = FALSE)
  
  
  
  
  
  
  
  output$weanData = renderPlotly({
    input$farms_qvr
    validate(
      need(input$cbx_source == TRUE, "1 doesn't = 2") 
    )
    wds_plot = makeBatches_source(isolate(input$farms_qvr)) %>% filter(av_weight < 10, av_weight > 2)
    wds_plot$arrival = as.Date(wds_plot$arrival)
    #wds_plot$week = format(as.Date(wds_plot$arrival, "%y%V"))
    wds_plot$Weight = wds_plot$pigs
    wds_plot = wds_plot %>% filter(arrival > "2022-09-09" )
    z=ggplot(wds_plot, aes(x = arrival, y = av_weight, label = pigs, weight = Weight)) + geom_point(aes(text = farm_name)) + geom_smooth(color="blue"
                                                                                                                                         ,fill = "blue") + 
      scale_x_date(date_breaks = "3 months", date_labels = "%b %y") + scale_y_continuous(limits = c(2, NA)) +
      labs(title = paste0("Average weight weaned  ",isolate(input$farms_qvr)), caption = "hover over point to see total pigs and farm")
      
    gp = ggplotly(z, tooltip=c("farm_name","arrival", "av_weight", "pigs"))
    gp
  })
  
  
  
  
  
  output$mortality_league = DT::renderDT({
    validate(
      need(input$cbx_source == TRUE, "97 doesn't = 2") 
    )
      mm = tbl(pool, "batch_peddars") %>% filter(date > "2023-04-06", current == 0) %>% 
        group_by(source_id) %>% slice_max(n=3,order_by = date) %>% 
        summarise("mortality" = sum(mortality)/ sum(pigs), "pigs" = sum(pigs)) %>% 
        left_join(tbl(pool,"farmList") %>% select(farm_id, name, type, current), by = c("source_id" = "farm_id")) %>% 
        filter(pigs > 1500, type == 2, current == 1) %>% arrange(mortality) %>% 
        mutate("mortality" = paste0(round(mortality*100,2), "%")) %>%
        filter(name != "Banham") %>% select(name, mortality, pigs) %>%
        data.frame()
      #datatable(mm, rownames = F, caption = "Mortality league")
      mm %>% datatable(rownames = F, caption = "Mortality league", options = list(fillContainer = T,
                                                                                                    class = "display",
                                                                                                    searching = FALSE,
                                                                                                    paging = FALSE,
                                                                                                    initComplete = JS("function(settings, json) {",
                                                                                                                      "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                                    )), escape = FALSE, selection = 'multiple')
  })
  
  
  
  
  
  
  output$mortalityData = renderPlotly({
    #input$farms_qvr
    validate(
      need(input$cbx_source == TRUE, "1 doesn't = 2") 
    )
    input$farms_qvr
  var_source = tbl(pool, "farmList") %>% data.frame() %>% filter(name == local(input$farms_qvr)) %>% data.frame() %>% pull(farm_id)
  mm = tbl(pool, "batch_peddars") %>% filter(source_id == var_source, date > "2023-04-06") %>% group_by(date) %>% summarise("mortality" = sum(mortality)/ sum(pigs), "pigs" = sum(pigs)) %>%
    ungroup()
  av_mort = mm %>% summarise("av_mort" = sum(mortality * pigs)/sum(pigs)) %>% pull(av_mort) %>% round(digits = 4)
  mm = ggplot(mm %>% data.frame(), aes(x = as.Date(date), y = mortality)) + 
    geom_bar(stat="identity")  + scale_x_date(date_breaks = "1 months", date_labels = "%b %y") + 
    geom_hline(yintercept = 0.05, colour = "red") +
    geom_hline(yintercept = av_mort, colour = "blue") +
    scale_y_continuous(limits = c(0, 0.30),labels = percent) + 
    labs(title = "mortality", x = "month filled")  + 
    annotate("text", y=0.056, x= as.Date("2023-04-15"), label="Target") + 
    annotate("text", y = av_mort + 0.006, x= as.Date("2023-12-15"), label=paste0("Mean, ", paste0(av_mort*100, "%"))) + 
    theme(axis.text.x = element_text(angle = -45, vjust=0))
  ggplotly(mm)
  })
  
  
  
  
  output$mgsAB = renderPlotly({
    mm = tbl(pool,"pharmacy") %>% left_join(tbl(pool,"products"), by = c("product_id" = "id")) %>% left_join(tbl(pool, "farmList") %>% select(name,farm_id), by = "farm_id") %>% data.frame() %>% mutate("purchased" = floor_date(ymd(as.Date(date)), 'month'))  %>% filter(type == "antibiotic") %>% group_by(name, purchased, product) %>% summarise("total" = sum(quantity * concentration * pack_size)) %>% ungroup() %>% filter(total>0)
    
    
    nn = tbl(pool,"scripts_peddars") %>% left_join(tbl(pool,"inFeed"), by = c("product_id" = "id")) %>% left_join(tbl(pool,"activeIngredients") %>% select(inFeed_id, concentration), by = c("id" = "inFeed_id")) %>% left_join(tbl(pool, "farmList") %>% select(name,farm_id), by = "farm_id") %>% data.frame() %>% mutate("purchased" = floor_date(ymd(as.Date(date)), 'month'))  %>% filter(type == "antibiotic") %>% group_by(name, purchased, product) %>% summarise("total" = sum(feed_qty1*inclusion*concentration/1000)) %>% ungroup() %>% filter(total>0)
    
    cc = rbind(mm,nn) %>% group_by(name, purchased) %>% summarize("total_mnth" = sum(total)/1000) %>% data.frame()
    
    var_months = year(max(cc %>% filter(name == input$farms_qvr) %>% pull(purchased)))*12 + month(max(cc %>% filter(name == input$farms_qvr) %>% pull(purchased))) -(year(min(cc %>% filter(name == input$farms_qvr) %>% pull(purchased)))*12 + month(min(cc %>% filter(name == input$farms_qvr) %>% pull(purchased)))) +1
    var_totalMonthly = sum(cc %>% filter(name == input$farms_qvr) %>% pull(total_mnth))/(var_months)
    
    z = ggplot(cc %>% filter(name == input$farms_qvr), aes(x = purchased,y = total_mnth)) + geom_bar(stat="identity", position = "dodge",na.rm = TRUE) + labs (x="date", y="total grams antibiotic", title = paste0("total monthly grams antibiotic, ",input$farms_qvr)) + geom_hline(yintercept = var_totalMonthly, colour = "red")
    zly = ggplotly(z)
  })
  
  #output$weanData2 = renderPlotly({
    #input$cbx_source
    #if (input$cbx_source == TRUE) {
    #wds_plot = makeBatches_source2() %>% filter(av_weight < 10, av_weight > 2)
    #wds_plot$arrival = as.Date(wds_plot$arrival)
    #wds_plot$Weight = wds_plot$pigs
    #z=ggplot(wds_plot, aes(x = arrival, y = av_weight, weight = Weight, colour = source_name, group = source_name)) + geom_smooth(aes(group = source_name), se = FALSE) + 
      #scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
      #labs(title = paste0("Benchmark sow units"), caption = "Double click and click on farm name in legend to select individual farms or all")
    #gp = ggplotly(z, tooltip=c("y","group"))
    #gp
    #}
  #})
  
  
  
  
  output$totalPigs = renderPlotly({
    input$farms_qvr
    validate(
      need(input$cbx_source == TRUE, "1 doesn't = 2") 
    )
  wds_plot = makeBatches_source(input$farms_qvr) %>% filter(av_weight < 10, av_weight > 2)
  wds_plot$arrival = as.Date(wds_plot$arrival)
  wds_plot$Weight = wds_plot$pigs
  wds_pander = wds_plot %>% filter(arrival > "2022-09-09" ) %>% 
    arrange(arrival)
    for (i in 1:(nrow(wds_pander)-1)) {
      if(wds_pander$arrival[i+1] < wds_pander$arrival[i] + 10) {
        wds_pander$arrival[i+1] = wds_pander$arrival[i]
      }
    }
      wds_pander = wds_pander %>% mutate("week1" = format(as.Date(arrival), "%y%V"), "week2" = format(as.Date(arrival), "%Y-wk%V")) %>% 
    group_by(week1, week2) %>%
    summarise(av_weight = weighted.mean(av_weight, weight = pigs), farm_name = paste(farm_name,collapse = "\n" ), pigs= sum(pigs)) %>%
    ungroup() %>%
    arrange(desc(week1)) %>% 
    select("nursery" = farm_name, "date" = week2, "av weight" = av_weight, pigs, "week" = week1)
  wds_pander$week = nrow(wds_pander):1
  wds_pander$date2 = as.Date(paste0(wds_pander$date,4),"%Y-wk%W%u")
  z=ggplot(wds_pander, aes(x = week, y = pigs, text = date2)) + geom_point() + geom_smooth(aes(group=1),fill = "blue") + 
    #scale_x_date(date_breaks = "3 months", date_labels = "%b %y") + scale_y_continuous(limits = c(2, #NA)) +
    theme(axis.text.x = element_text(angle = 45)) +
    scale_x_continuous(breaks = wds_pander$week, labels = wds_pander$date) + 
    labs(title = paste0("Total pigs weaned ",input$farms_qvr))
  ggplotly(z, tooltip = c("date2", "pigs"))
    })

  output$script_table = spitOutScriptTable(0,0)
  output$script_table2 = spitOutScriptTable(1,0)
  output$script_table3 = spitOutScriptTable(1,1, TRUE)
  
  output$script_byFarm = DT::renderDT({
    validate(
      need(length(input$farm_table_row_last_clicked) != 0, "to see list of scripts select a farm"
    )
    )
    wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame()
    #var_names = wds_farmList[input$farm_table_row_last_clicked,"name"]
    var_name = wds_farmList %>% slice(as.numeric(input$farm_table_row_last_clicked)) %>% pull(name)
    #var_name = "Banham "
    #var_title = paste0("In feed medication ", var_name)
    var_scripts_byFarm = prepareScripts(var_approved = 1, var_mailed = 1) %>% filter(name  == var_name) %>% 
      mutate("total_mgs" = inclusion*concentration*feed_qty1) %>% 
      select(date, product,total_mgs,active) %>% datatable(rownames = F, caption = paste0("In feed medication ", var_name), options = list(scrollY = "500",
                                                                               scrollX = TRUE,
                                                                               fillContainer = T,
                                                                               class = "display",
                                                                               paging = FALSE,
                                                                               initComplete = JS("function(settings, json) {",
                                                                                                 "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                               )), escape = FALSE, selection = 'multiple')
  })
  output$script_byFarm2 = DT::renderDT({
    var_farmName = input$farms_qvr
    var_dateA =  input$ARP_date_range[2]
    var_dateB =  input$ARP_date_range[1]
    var_scripts_byFarm = prepareScripts(var_approved = 1, var_mailed = 1) %>% filter(name  == var_farmName) %>% 
      mutate("total_kgs" = inclusion*feed_qty1/1000) %>%
      data.frame() %>% 
      filter(date < var_dateA & date > var_dateB) %>%
      #select(product, feed_qty1, total_kgs/1000, total_mgs,active, disease) %>% data.frame() %>%
      select(product, feed_qty1, total_kgs, disease) %>%
      group_by(product, disease) %>% summarise("total kgs product"=sum(total_kgs), "total tonnes feed" = sum(feed_qty1))
    var_scripts_byFarm
  }, caption = 'In feed medication', escape = FALSE, selection = 'single', options = list(scrollY = "400",
                                                                                          scrollX = TRUE,
                                                                                          fillContainer = T,
                                                                                          class = "display",
                                                                                          paging = FALSE,
                                                                                          initComplete = JS("function(settings, json) {",
                                                                                                            "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                          )), rownames = FALSE)
  
  output$pharmacy_byFarm2 = DT::renderDT({
    var_farmID = getFarmID(input$farms_qvr)
    var_dateA =  input$ARP_date_range[2]
    var_dateB =  input$ARP_date_range[1]
    var_pharmacy_byFarm =suppressWarnings(tbl(pool, "pharmacy"))  %>% filter(farm_id == var_farmID) %>% 
        #data.frame() %>%
        filter(date<var_dateA & date>var_dateB) %>%
        select(product_id, quantity, disease) %>% 
        left_join(suppressWarnings(tbl(pool, "products")) %>% select(id, product), by = c("product_id" = "id")) %>%
        select(-product_id) %>%
      data.frame() %>%
        #mutate(product = paste(product, batch_number, sep = " ")) %>% 
        #select(date, quantity, product, farm_id, CIA, expiry) %>% 
        group_by(product,disease) %>% summarise("total"=sum(quantity))
      var_forcyl = var_pharmacy_byFarm %>% filter(product == "Forcyl") %>% data.frame()
      var_forcyl_bottles = var_forcyl %>% pull(total)
      var_forcyl_disease = paste(var_forcyl %>% pull(disease), collapse = " and")
      #print(head(var_pharmacy_byFarm))
      var_pharmacy_byFarm
  }, caption = 'Medication dispensed', escape = FALSE, selection = 'single', options = list(scrollY = "400",
                                                                                            scrollX = TRUE,
                                                                                            fillContainer = T,
                                                                                            class = "display",
                                                                                            paging = FALSE,
                                                                                            initComplete = JS("function(settings, json) {",
                                                                                                              "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                            )), rownames = FALSE)

  
  ################renderUI
  #output$farms_delivery = renderUI({
  #pickerInput(
    #inputId = "farms_delivery",
    #label = "Select/deselect all options", 
    #choices = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% pull(name),
    #options = list(
      #`actions-box` = TRUE,
      #`live-search`=TRUE), 
    #multiple = TRUE
 # )
 # })
  
  output$pharmacy_byFarm = DT::renderDT({
    validate(
      need(length(input$farm_table_row_last_clicked) != 0, "to see list of dispensed POMs  select a farm"
      )
    )
    wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame()
    var_farm = wds_farmList %>% slice(as.numeric(input$farm_table_row_last_clicked)) 
    var_farmID = var_farm %>% pull(farm_id)
    var_farm = var_farm %>% pull(name)
    var_pharmacy_byFarm =suppressWarnings(tbl(pool, "pharmacy"))  %>% filter(farm_id  == var_farmID) %>% 
      left_join(suppressWarnings(tbl(pool, "products")) %>% select(id, product), c("product_id" = "id")) %>%
      select(date, product, quantity) %>%
      data.frame() %>% datatable(caption = paste0('Medication dispensed ',var_farm), escape = FALSE, selection = 'single', options = list(scrollY = "400",
                                                                                          scrollX = TRUE,
                                                                                          fillContainer = T,
                                                                                          class = "display",
                                                                                          paging = FALSE,
                                                                                          initComplete = JS("function(settings, json) {",
                                                                                                            "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                        )), rownames = FALSE)
  })
  #output$products_pharmacy = renderUI({
    ##req(credentials()$user_auth)
    #selectInput("products_pharmacy","products",c("",suppressWarnings(tbl(pool, "products")) %>% pull(product)))
  #})
  
  #output$addProduct_pharmacy = renderUI({
    #if (input$chbx_addProduct ==T) {
      #textInput("addProduct","add New Product")
    #}
  #})
  
  #output$addProduct_type_pharmacy = renderUI({
    #if (input$chbx_addProduct ==T) {
      #selectInput("sb_productType","what is it?",suppressWarnings(tbl(pool, "products")) %>% pull(type) %>% unique())
    #}
  #})

  #output$addBN_pharmacy = renderUI({
      #if (input$chbx_addBN == T) {
        #validate(
        #  need(input$products_pharmacy!= "","please choose product")
        #)  
      #textInput("addBN","batch number")
     # }
    #})
  
  observe({
    if (length(input$chbx_addBN) > 0) {
    if (input$chbx_addBN == T) {
      validate(
        need(input$products_pharmacy!= "","please choose product")
      )
      shinyjs::show("addBN")
      shinyjs::show("addBN_Btn")
    } else {
      shinyjs::hide("addBN")
      shinyjs::hide("addBN_Btn")
    }
  }
  })
  
  #output$addBN_pharmacy_Btn = renderUI({
    #if (input$chbx_addBN ==T) {
    #actionButton("addBN_Btn", "add")
    #}
  #})
  
  
  

  
  #output$addProduct_pharmacy_Btn = renderUI({
    #if (input$chbx_addProduct ==T) {
      #actionButton("addProduct_Btn", "add")
    #}
  #})
  
  
  
 # output$BN_pharmacy = renderUI({
  #  input$addBN_Btn
  #  input$edit_BN_table_cell_edit
   # tb_products = suppressWarnings(tbl(pool, "products"))
   # tb_batchNumbers = suppressWarnings(tbl(pool, "batchNumbers")) %>% left_join(tb_products, by = c("product_id" = "id")) %>% filter(product == local(input$products_pharmacy), retired == 0) %>% pull("batch_number")
   # selectInput("BN_pharmacy","batch numbers",c("",tb_batchNumbers))
  #})
  
  observe({
    input$products_pharmacy
    input$addBN_Btn
    input$edit_BN_table_cell_edit
    tb_products = suppressWarnings(tbl(pool, "products"))
    tb_batchNumbers = suppressWarnings(tbl(pool, "batchNumbers")) %>% left_join(tb_products, by = c("product_id" = "id")) %>% filter(product == local(input$products_pharmacy), retired == 0) %>% pull("batch_number")
    updateSelectInput(session, inputId = "BN_pharmacy", choices = c("",tb_batchNumbers))
  })
  
  
  output$farm_table = spitOutFarmTable() 
  
  observeEvent(input$farm_table_cell_edit, {
    row <- input$farm_table_cell_edit$row
    clmn <- input$farm_table_cell_edit$col
    value <- input$farm_table_cell_edit$value
    var_farms = generateFarmTable() %>% data.frame()
    var_id <- var_farms %>% slice(row) %>% pull(farm_id)
    var_column = names(var_farms)[clmn + 1]
    if (var_column %in% c("name", "postcode", "slap_mark", "cph", "assurance_number", "delivery_code", "contact", "tel1", "tel2", "address", "current", "type", "email", "pigs_sold")) {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE farmList set ", var_column, " = '", value, "' WHERE farm_id = ", var_id)
      dbSendQuery(conn, sql)
      poolReturn(conn)
    }
  })
  
  #output$QVR_upload = renderUI({
    #req(input$QVR_RW,input$QVR_breeding,input$QVR_growers,input$QVR_finishers, input$QVR_farmer )
    #actionButton("QVR_write", "up load",style = "color:white;background-color: orange;")
    #  })
  
  
  # farm selection boxes

  #output$farms_medication2 = renderUI({
    ##req(credentials()$user_auth)
    #var_choices = unique(c(wds_poars$Name, wds_script$Farm))
    #selectInput("farms_medication2","client number look up",choices = var_choices, multiple = TRUE)
  #)
  
  
  output$table_crownMilling = DT::renderDT({
    input$table_crownMilling_cell_edit
    mm = prepareScripts(TRUE,TRUE) %>% 
      filter(mill == "Crown Milling, Green Farm, Edge Green, Kenninghall, Norwich",date<input$ARP_date_range[2] & date>input$ARP_date_range[1]) %>% 
      select(ref_id, date, name, product, active, feed_qty1)
  datatable(mm, editable = T, rownames = F, caption = "Crown milling deliveries for selected quarters ")
  })
  
  observeEvent(input$table_crownMilling_cell_edit, {
    row <- input$table_crownMilling_cell_edit$row
    clmn <- input$table_crownMilling_cell_edit$col
    value <- input$table_crownMilling_cell_edit$value
    var_scripts = prepareScripts(TRUE,TRUE) %>% 
      filter(mill == "Crown Milling, Green Farm, Edge Green, Kenninghall, Norwich",date<input$ARP_date_range[2] & date>input$ARP_date_range[1]) %>% 
      select(ref_id, date, name, product, active, feed_qty1)
    var_id <- var_scripts %>% slice(row) %>% pull(ref_id)
    var_column = names(var_scripts)[clmn + 1]
    if (var_column == "feed_qty1") {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE scripts_peddars set ", var_column, " = '", value, "' WHERE ref_id = ", var_id)
      dbSendQuery(conn, sql)
      poolReturn(conn)
    }
    
  })
  
  
  
  #observe ({
    ##req(credentials()$user_auth)
    #mm = suppressWarnings(tbl(pool, "farmList"))%>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name)
    #output$farms_qvr = renderUI({
      #selectInput("farms_qvr","farm for veterinary health plan",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name))
    #})
    #output$farms_source = renderUI({
      #selectInput("farms_source","source farms",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name), multiple = T)
    #})
    #output$farms_source2 = renderUI({
      #selectInput("farms_source2","source farms",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name), multiple = T)
    #})
    #output$farms_BPHS = renderUI({
      #selectInput("farms_BPHS","farms for abattoir surveillance",choices = mm,multiple=TRUE)
    #})
    #output$farms_invoices = renderUI({
      #selectInput("farms_invoices","farms",choices = mm, multiple = T)
    #})
    #output$farms_salmonella = renderUI({
      #selectInput("farms_salmonella","farm for salmonella",choices = mm, selected = "Farm 1",multiple=TRUE)
    #})
    #output$farms_medication = renderUI({
      ##req(credentials()$user_auth)
      #var_choices = tbl(pool,"farmList") %>% distinct() %>% pull(name)
      #unique(c(wds_poars$Name, wds_script$Farm))
      #selectInput("farms_medication","farms medication",choices = mm, multiple = TRUE)
    #})
  #})
  
  #output$quarters_qvr = renderUI({
    #selectInput("quarters_qvr","quarters_qvr",choices = wds_qvr[,"quarters"], multiple = F, selected = 1)
  #})
  
  #output$table_farmDetails = DT::renderDT({
    ##req(credentials()$user_auth)
    #validate(
      #need(nrow(var_farmDetails())!= 0, "Please select a disease")
   # )
    #var_farmDetails()
  #})
  
  
 # output$btn_importPOARs = renderUI({
   # inFile <- input$file1
   # if (!is.null(inFile)) {
   #   wdsFoo = read.csv(inFile$datapath)
    #  if (names(wdsFoo)[4] == "POARRecNo") {
    #    actionButton("import_poars","Import poars")
    #  }}
  #})
  
 #output$btn_importAny = renderUI({
   # actionButton("import_any","Import Any Table")
  #}) 
  
  #output$chbx_importAny = renderUI({
   # checkboxInput ("write_or_append","Append", TRUE)
  #})
  
  #output$btn_importScripts = renderUI({
   # inFile <- input$file1
    #if (!is.null(inFile)) {
    #  wdsFoo = read.csv(inFile$datapath)
     # if (names(wdsFoo)[2] == "VWDRecNo") {
      #  actionButton("import_scripts","Import scripts")
      #}}
  #})
  
  #output$BR_barChart = renderPlotly({
    ##req(credentials()$user_auth)
    #inFile <- file_input()
    #validate(
     # need(!is.null(inFile) || !is.null(input$Thumb_row_last_clicked), "no csv uploaded")
    #)
   # if (!is.null(input$Thumb_row_last_clicked)) {
      #wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>% select(farm_id,name,slap_mark) %>% collect()
      #wds_haemocue = suppressWarnings(tbl(pool, "haemocue")) %>% collect()
      #wds_collection = wdsCollection() %>% pull(id)
      #filter_id = wds_collection[as.numeric(input$Thumb_row_last_clicked)]
      #wdsFoo = wds_haemocue %>% filter(collection_ID == filter_id) %>%
        #select(result, age, type) %>% data.frame()
    #} else {
      #wdsFoo = data.frame(read.csv(inFile$datapath))
    #}
    #wdsFoo$id = 1:nrow(wdsFoo)
    #if (input$chbxHaemocue == "sensible") {
     # z = ggplot(data = wdsFoo, aes(x=as.numeric(age), y = as.numeric(result)))
     # z = z + 
        #geom_bar(stat = "identity", position = position_dodge(preserve = "single"), aes(group=factor(id), fill = as.factor(type)), colour = "white", width = 0.9, alpha = 0.75) + 
        #geom_hline(yintercept = 90, colour = "red") + 
        #geom_hline(yintercept = 110, colour = "green") + 
        #labs(title = paste0("Haemoglobin levels  ",input$farms_qvr), caption = "values below the red line are anaemic, above the green line are good,\n and between the lines are intermediate", y = "haemoglobin", x = "age of pig") + 
        #scale_x_continuous(limits = c(7, 31), breaks = c(7,14,21,28), labels = c(7,14,21,28)) + 
        #expand_limits(x = c(7, 36)) + 
        #scale_fill_manual(values=c("blue","black","brown","grey","orange","green","light blue", "pink","light green"),name="Iron") + 
        #theme_bw()
    #} else {       
      #wdsFoo = wdsFoo[order(as.integer(wdsFoo$age)),]
      #wdsFoo$age_factor = factor(paste0(wdsFoo$age, " days"),levels = unique(paste0(wdsFoo$age, " days")), ordered = T)
      #z = ggplot(data = wdsFoo, aes(x= age_factor, y = as.numeric(result) ))
      #z = z + geom_col(aes(group=factor(id), fill = as.factor(type)), position = position_dodge(preserve =  "single"), width = 0.9, colour = "white") + 
        #facet_grid(.~ age_factor, scales = "free_x") +
        #geom_hline(yintercept = 90, colour = "red") + 
        #geom_hline(yintercept = 110, colour = "green") + 
        #labs(title = paste0("Haemoglobin levels  ",input$farms_qvr), caption = "values below the red line are anaemic, above the green line are good,\n and between the lines are intermediate", y = "haemoglobin", x = "age of pig") + 
        #scale_fill_manual(values=c("blue","black","brown","grey","orange","green","light blue", "pink","light green"),name="Iron") + 
        #expand_limits(y = 0) + 
        #xlab(NULL) +
        #theme_bw()
   # }
    #ggplotly(z)
  #})
  
  

  output$batch_tableResult <- renderText({
    validate(
      need(!is.null(input$batch_table_rows_selected[length(input$batch_table_rows_selected)]), "no batches are selected")
    )
      var_batches = prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted)) %>% slice(as.numeric(input$batch_table_rows_selected)) %>% pull(id)
      paste0("batch(es) ",paste0(var_batches, collapse = " and ")," are selected.")
  })
  
  observe({
    validate(
      need(!is.null(input$batch_table_rows_selected[length(input$batch_table_rows_selected)]), "no batches are selected")
    )
    var_batch = prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted)) %>% data.frame() %>% arrange(desc(date)) %>% slice(as.numeric(input$batch_table_row_last_clicked)) %>% pull(id)
  output$batch_problemsResult <- renderText({
    paste0("disease problems recorded for batch ",var_batch)
  })
  output$batch_tailsResult <- renderText({
    paste0("damaged tails recorded for batch ",var_batch)
  })
  output$cbgResultDisease <- renderText({
    paste(input$cbgProblems, collapse ="|")
  })
  output$cbgResultTails <- renderText({
    paste(input$cbgTails, collapse ="|")
  })
  })
  
  
  output$pharmacy_tableResult <- renderText({
    validate(
      need(!is.null(input$pharmacy_table_rows_selected[length(input$pharmacy_table_rows_selected)]), "no check-outs are selected")
    )
    var_row = input$pharmacy_table_rows_selected
    var_farm = input$farms_pharmacy
    if (var_farm != "") {
      wds_phar = preparePharmacy7() %>% filter(name == var_farm) %>% arrange(desc(id)) %>% select(-product_id)
    } else {
      wds_phar =preparePharmacy7() %>% arrange(desc(id)) %>% select(-product_id)
    }
    var_check_out = wds_phar  %>% filter(row_number() == var_row) %>% pull(id)
    
    #var_batch = prepareBatches(input$farms_qvr) %>% data.frame() %>% arrange(desc(date)) %>% slice(as.numeric(input$batch_table_rows_selected)) %>% pull(id)
    paste0("check-out IDs ",paste0(var_check_out, collapse = " and ")," are selected.")
  })
  
  output$cbgTrainingResult <- renderText({
    paste(input$cbgTraining, collapse ="|")
  })
  
  #output$cbgQVR <- renderUI({
   # checkboxGroupButtons(
     # inputId = "cbgQVR",
     # label = "",
     # choices = c("under_my_care", 
     #             "witnessed", "reviewed-VHP", "no_pain_or_distress","supplementary_rearing","tail_docking","teeth_reduction","disease_charter","ARP","RUMA"),
     # #selected = var_selected,
     # status = "primary",
     # checkIcon = list(
    #    yes = icon("ok", 
     #              lib = "glyphicon"),
       # no = icon("remove",
      #            lib = "glyphicon"))
    #)
   # })
    
  #output$Pauls <- renderText({
   # paste("Add imported summary", "data to database", sep="\n")
  #})
  
  #output$health_status2 <- renderUI({
   # HTML(input$farms_qvr)
  #})

  #output$health_status <- renderText({
    #input$addToComments
    #var_slapMark = getSlap(input$farms_qvr)
    #wds_Health = suppressWarnings(tbl(pool, "HealthStatus")) %>% filter (slap_mark == var_slapMark) %>% data.frame()
    #wds_Health[is.na(wds_Health)] <- ""
    #paste(paste0("Slap - ", wds_Health[,"slap_mark"]),paste0("PRRS - ", wds_Health[,"PRRS"]), paste0("Mycoplasma - ", wds_Health[,"Mycoplasma"]), paste0("APP - ", wds_Health[,"APP"]), paste0("Influenza - ", wds_Health[,"Influenza"]), wds_Health[,"Other"], paste0("pig free nights - ", wds_Health[,"Pig.Free.Nights"]),wds_Health[,"Comments"],sep="\n")
  #})
  
  output$downloaded_sections <- renderText({
    var_sections = c("VHP", "Vaccine", "Staff","Scripts", "ARP", "Fieldsman","Appendix", "Prescriptions", "Delivery Note", "Source Data", "Tails")
    var_what = c(input$include_VHP,input$include_vaccSchedule, input$include_training, input$include_headedLetter, input$include_ARP, input$include_fieldReport,input$include_appendix, input$include_headedLetter2, input$cbxDeliveryNote, input$cbx_source, input$include_TBR)
    strwrap(paste(var_sections[var_what],collapse=", "),120)
  })
  
 # observe ({
    #output$vaccine_table = DT::renderDT({
     # validate(
        #need((input$farms_medication != "") & (input$include_Med == T) & ((input$quarters_med != "")), "You must have a farm and quarter(s) selected")
      #)
      #x = wds_poars %>% filter(Name == input$farms_medication, Quarters %in% input$quarters_med, type == "Vaccine") %>% select(Name,product,Qty) %>% group_by(Name, product) %>% summarise("Qty"=sum(Qty)) %>%
       # dplyr::arrange(desc(product))}, rownames = FALSE, options = list(initComplete = JS(
          #"function(settings, json) {",
         # "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});",
         # "}")
       # ), caption = "Vaccines")
 # })

  #output$Go <- renderUI({
  #  validate(
  #    need((input$visits != "") || ((input$addVisit == TRUE) & input$farms_qvr!= ""), "You must have a visit selected or have checked 'add consultation', on VHP tab")
  #  )
  #  actionButton("goButton", "Add Visit",style = "color:white;background-color: blue;")
  #})
  
  observe({
    if (length(input$visits) + length(input$addVisit) + length(input$farms_qvr) > 0) {
    if (input$addVisit == TRUE & input$farms_qvr!= "") {
      shinyjs::show("goButton")  
    } else {
      shinyjs::hide("goButton") 
    }
  }
    })
  
  #output$vet_VHP <- renderUI({
    #textInput("vet_VHP",label="veterinarian",var_vetDetails()[1,1])
  #})
  
  #output$farmer_VHP <- renderUI({
    #textInput("farmer_VHP",label="farmer",var_farmerDec()[1,1])
  #})
  
  #output$visits = renderUI({
    #wds_VHP = prepareVHP() %>% select(id, name) %>% data.frame()
    #selectInput("visits","visits",choices=rev(as.character(na.omit(wds_VHP$id[wds_VHP$name == input$farms_qvr[1]]))),multiple=TRUE)
  #})
  #wds_VHP = prepareVHP() %>% select(id, name) %>% data.frame() %>% filter(name == input$farms_qvr)
  
  #observeEvent(input$update_visits,{
    #conn <- poolCheckout(pool)
    #var_farm = isolate(input$farms_qvr)
    #var_farmID = getFarmID(var_farm)
    #nn = paste0(" AND name = '",var_farm,"'")
    #print(nn)
    #sql = sprintf("SELECT  t2.date, t2.type, t3.name
                #FROM visits t2
                #JOIN farmList t3 on t3.farm_id = t2.farm_id
                #WHERE vet_code = 'Peddars' %s
                #ORDER BY date DESC", nn)
    #var_choices = dbGetQuery(conn, sql) %>% mutate(id = paste0(name, type, date)) %>% pull(id)
    #poolReturn(conn)
    #updateSelectInput(session, inputId = "visits", choices = var_choices)
    #updateSelectInput(session, inputId = "visits", choices = var_choices)
    #updateSelectInput(session, "vet_responsible", selected = suppressWarnings((tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(vet_id))[1])
  #})
  
  observe({
    #input$farms_qvr
    if (length(input$farms_qvr) != "0") {
      if (input$farms_qvr != "") {
    conn <- poolCheckout(pool)
    var_farm = input$farms_qvr
    #var_farmID = getFarmID(var_farm)
    nn = paste0(" AND name = '",var_farm,"'")
    #print(nn)
    sql = sprintf("SELECT  t2.date, t2.type, t3.name
                FROM visits t2
                JOIN farmList t3 on t3.farm_id = t2.farm_id
                WHERE vet_code = 'Peddars' %s
                ORDER BY date DESC", nn)
    #print(sql)
    var_choices = dbGetQuery(conn, sql) %>% mutate(id = paste0(name, type, date)) %>% pull(id)
    #var_choices = prepareVHP() %>% filter(farm_id == var_farmID) %>% pull(id)
    #print(var_choices)
    #print(class(var_choices))
    #print(nchar(paste(var_choices, collapse ="")))
    poolReturn(conn)
    #updateSelectInput(session, "visits", choices=rev(prepareVHP() %>% select(name, id) %>% filter(name == input$farms_qvr) %>% pull(id)))
    updateSelectInput(session, inputId = "visits", choices = var_choices)
    #print(var_choices1)
    #print(1)
    updateSelectInput(session, "vet_responsible", selected = suppressWarnings((tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(vet_id))[1])
    #print(suppressWarnings(tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(vet_id))
    #print(2)
      }}
    })

  observe({
  if (length(input$farms_script) != "0") {
    if (input$farms_script != "") {
      var_farm = input$farms_script
      updateSelectInput(session, "vet_responsible_script", selected = suppressWarnings((tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(vet_id))[1])
    }}
})
  
  
  
  
  
  output$newsLetter = DT::renderDT(data.frame(suppressWarnings(tbl(pool, "standardSystems"))), rownames= FALSE)
  
  
  #getQVRs = function ()
  #{
  #conn <- poolCheckout(pool)
  #if (input$include_all_farms == F) {
    #var_next = "AND on_to_next = 0"
  #} else {
    #var_next = ""
  #} 
  #sql = sprintf("SELECT t1.id, t2.name, t2.farm_id,  t1.vet_id, t4.vet_name, t1.quarter, t1.date, t1.completed, t1.posted, t1.emailed 
             # FROM farmList t2  
             # LEFT JOIN qvrList t1 on t2.farm_id = t1.farm_id
              #LEFT JOIN vets t3 on t3.vet_id = t1.vet_id
             # LEFT JOIN vets t4 on t4.vet_id = t2.vet_id
             # WHERE t2.vet_code = 'Peddars' AND t2.current = 1 %s
             # ORDER BY id DESC", var_next)
  #res <- dbSendQuery(conn, sql)
  #poolReturn(conn)
  #df <- dbFetch(res, n = -1) %>% data.frame
  #dbClearResult(res)
  #dbDisconnect(conn)
  #return(df)
  #}
  
  
  
  
  
  
  #output$qvrList = DT::renderDT({
    #input$refreshQVRs
    #input$qvrList_cell_edit
    #mm = getQVRs() 
    #names(mm)[5:4] = c("vet_responsible","vet_done")
    # formatStyle can't cope with length 0
    #aa = which(mm$completed > 0)
    #if (length(which(mm$completed > 0)) > 0) {
      #aa = which(mm$completed > 0)
    #} else {
      #aa = 1
    #}
    #mm %>% select(-3) %>% datatable(editable = T, rownames = F, options = list(scrollY = "500",
                                                                     #scrollX = TRUE,
                                                                     #fillContainer = T,
                                                                     #class = "display",
                                                                     #paging = FALSE,
                                                                     #initComplete = JS("function(settings, json) {",
                                                                              #         "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                     #)), escape = FALSE, selection = 'multiple') %>%
      #formatStyle(0, target = "row", backgroundColor = styleRow(aa,"yellow"))
    #})
  
  #observeEvent(input$qvrList_cell_edit,{
    #row <- isolate(input$qvrList_cell_edit$row)
    #clmn <- isolate(input$qvrList_cell_edit$col)
    #value <- isolate(input$qvrList_cell_edit$value)
    #df = getQVRs()
    #var_id <- df[row,1]
    #var_farmID <- df[row,3]
    #var_column = names(df)[clmn+2]
    # if id is null will add farm id and quarter which must be unique
    #if (!is.na(var_id)) {
      #if (var_column %in% c("vet_id","emailed","completed", "date", "posted", "quarter" )) {
        #conn <- poolCheckout(pool)
        #sql = paste0("UPDATE qvrList set ", var_column, " = '", value, "' WHERE id = ", var_id)
        #dbSendQuery(conn, sql)
        #poolReturn(conn)
      #}
    #} else {
      #mmm = data.frame("farm_id" = var_farmID,"quarter" = isolate(input$qvr_quarter))
      #dbWriteTable(pool, name = 'qvrList', value = mmm, overwrite = FALSE, append = TRUE, row.names = FALSE)
    #}
  #}) 
  
  #observeEvent(input$deleteQVR_request,{
    #delete_id = getQVRs() %>% slice(as.numeric(input$qvrList_rows_selected)) %>% pull(id)
    #if (length(delete_id) > 0) {
      #showModal(modalDialog(
        #title = "Delete QVR request",
        #paste0("You are about to permanently delete qvr request", delete_id ),
        #footer = tagList(
          #modalButton("Dismiss"),
          #actionButton("ok20", "OK",style = "color:white;background-color: red;")
        #)
      #))
      #observeEvent(input$ok20,{
        #conn <- poolCheckout(pool)
        #dbSendQuery(conn, paste0("DELETE FROM qvrList WHERE id = ", delete_id))
        #poolReturn(conn)
        #removeModal()
      #},ignoreInit = TRUE)
    #}
  #},ignoreInit = TRUE)
  
  
 getSowList = function () {
   conn <- poolCheckout(pool)
   if (input$include_all_sows == F) {
     var_next = " AND current = 1 AND culled = 0"
   } else {
     var_next = ""
   }
   var_farmID = getFarmID(input$farms_qvr)
   sql = sprintf("SELECT t1.id, t2.id AS 'sow_id', t2.sow_code, type, batch, served, location, services, NIP, BA, BD, mummies, weaned, culled, comments
              FROM sow_performance t1
              RIGHT JOIN sow_list t2 ON t1.sow_id = t2.id
              WHERE farm_id = %s %s 
              ORDER BY id DESC", var_farmID, var_next)
   res <- dbSendQuery(conn, sql)
   #poolReturn(conn)
   df <- dbFetch(res, n = -1) %>% data.frame()
   dbClearResult(res)
   dbDisconnect(conn)
   return(df)
 }
 
 hideBoxes = function () {
   shinyjs::hide("date_script")
   shinyjs::hide("sb_feed")
   shinyjs::hide("feedQty_script")
   shinyjs::hide("pigNumbers_script")
   shinyjs::hide("farms_script")
   shinyjs::hide("cbxDeliverElsewhere")
   shinyjs::hide("rbtn_script")
   shinyjs::hide("farms_script_delivery")
   shinyjs::hide("manufacturer_script")
 }
 

   showBoxes = function () {
     shinyjs::show("date_script")
     shinyjs::show("sb_feed")
     shinyjs::show("feedQty_script")
     shinyjs::show("pigNumbers_script")
     shinyjs::show("farms_script")
     shinyjs::show("cbxDeliverElsewhere")
     shinyjs::show("rbtn_script")
     shinyjs::show("farms_script_delivery")
     shinyjs::show("manufacturer_script")
   }

   
   observe({
     if(length(creds_reactive()$admin) >0) {
     if(creds_reactive()$admin) {
       shinyjs::show("chbx_includeDeleted2")
     }
   }
   })
   
 observe({
   if(length(input$chbx_addProduct) > 0) {
   if(input$chbx_addProduct == T) {
     shinyjs::show("addProduct")
     shinyjs::show("addProduct_Btn")
     shinyjs::show("sb_productType")
     shinyjs::show("addWD")
     shinyjs::show("addPack")
   } else {
     shinyjs::hide("addProduct")
     shinyjs::hide("addProduct_Btn")
     shinyjs::hide("sb_productType")
     shinyjs::hide("addWD")
     shinyjs::hide("addPack")
   }
   }
 })
 
 observeEvent(input$action_add_feed, {
    #print(1)
   if (input$new_feed_mill != ""){
      #print(2)
      var_mill = data.frame("mill" = input$new_feed_mill)
      #print(var_mill)
      dbWriteTable(pool, name = 'feed_mills', value = var_mill, overwrite = FALSE, append = TRUE, row.names = FALSE)
   }
   #print(2)
    df = data.frame("feed" = input$new_feed, "type" = input$new_feed_type)
    dbWriteTable(pool, name = 'feedList', value = df, overwrite = FALSE, append = TRUE, row.names = FALSE)
    updateSelectInput(session,"sb_feed", choices = c("",suppressWarnings(tbl(pool, "feedList")) %>% pull(feed)))
    updateSelectInput(session, "manufacturer_script", choices = c("",suppressWarnings(tbl(pool, "feed_mills")) %>% pull(mill)))
    
 })
 
 
 
 
 observe({
   if(length(input$add_feed) > 0) {
     if (input$add_feed == T ) {
       #showBoxes
       shinyjs::show("new_feed")
       shinyjs::show("new_feed_type")
       shinyjs::show("action_add_feed")
       shinyjs::show("new_feed_mill")
     } else {
       shinyjs::hide("new_feed")
       shinyjs::hide("new_feed_type")
       shinyjs::hide("action_add_feed")
       shinyjs::hide("new_feed_mill")
     }
   }
 })
   
   
   
 observe({
   if(length(input$two_POMs) > 0) {
   if (input$two_POMs == T ) {
     shinyjs::show("POM_number")
     if (length("input$POM_number") > 0) {
       if (input$POM_number == 2) {
         hideBoxes()
       } else {
         showBoxes() 
       }
     }
   } else if (length("input$POM_number") > 0) {
     shinyjs::hide("POM_number")
   }
   }
 }) 
 
 observe({
   if (length(input$script_table_row_last_clicked) > 0){
     #print(length(isolateinput$script_table_row_last_clicked))
     #print(input$script_table_row_last_clicked)
   shinyjs::toggle("addScript")
   }
 })
 
 
 
 
 observe({
   if (is.null(input$sow_code) || input$sow_code == "") {
     shinyjs::hide("addSow")
   } else {
     shinyjs::show("addSow")
     shinyjs::show("batch_id")
     shinyjs::show("sow_location")
     shinyjs::show("week_id")
   }
   if(length(input$sowList_rows_selected) == 0) {
     shinyjs::hide("nextServices")
   } else {
     shinyjs::show("nextServices")
     shinyjs::show("batch_id")
     shinyjs::show("sow_location")
     shinyjs::show("week_id")
   }
   if (length(input$sowList_rows_selected) == 0 & (is.null(input$sow_code) || input$sow_code == "")) {
     shinyjs::hide("batch_id")
     shinyjs::hide("sow_location")
     shinyjs::hide("week_id")
   }
 })
 #onclick("sow_code", show(id = "addSow"))
 
  spitOutSowList = function () {
  DT::renderDT({
    input$refreshSows
    #input$sowList_cell_edit
    #hide(id = "addSow")
    df = getSowList() %>% select(c(-1,-2)) %>% data.frame()
    #mm = df %>% select(-1) 
    if (sum(df$culled) > 0) {
      aa = which(df$culled > 0)
    } else {
      aa = 1
    }
    df %>% datatable(editable = T, rownames = F, options = list(scrollY = "500", 
                                                                scrollX = TRUE,
                                                                autoWidth = TRUE,
                                                                #fixedColumns = list(leftColumns = 1),
                                                                fillContainer = T,
                                                                class = "display",
                                                                paging = FALSE,
                                                                initComplete = JS("function(settings, json) {",
                                                                                                 "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                  )), escape = FALSE, selection = 'multiple') %>% 
    formatStyle(0, target = "row", backgroundColor = styleRow(aa,"yellow"))
  })
  }
  
  output$sowList = spitOutSowList()
  
  
  
  output$sowList_selected = renderText({ 
  df = getSowList()
    if (length(input$sowList_rows_selected) > 0) {
    var_sows = df %>% slice(input$sowList_rows_selected) %>% pull(sow_code)
    var_sows = var_sows = paste0(var_sows, collapse = ", ")
    var_prefix = "S"
  } else {
    var_sows = ""
    var_prefix = "No s"
  }
    paste0(var_prefix, "ow(s) ", var_sows, " have been selected")
  })
  
  
  observeEvent(input$sowList_cell_edit, {
    df = getSowList()
    row <- input$sowList_cell_edit$row
    clmn <- input$sowList_cell_edit$col
    value <- input$sowList_cell_edit$value
    var_id <- df[row,1]
    var_sowID <- df[row,2]
    var_column = names(df)[clmn+3]
    if (!is.na(var_id)) {
    if (var_column %in% c("type","batch", "served", "location","batch", "services", "NIP","BA","BD", "mummies", "weaned", "comments" )) {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE sow_performance set ", var_column, " = '", value, "' WHERE id = ", var_id)
      dbSendQuery(conn, sql)
      poolReturn(conn)
    } else if (var_column == "culled"){
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE sow_list set culled = '", value , "' WHERE id = ", var_sowID)
      dbSendQuery(conn, sql)
      poolReturn(conn)
      output$sowList = spitOutSowList()
    }
    } else if (var_column == "served") {
      #var_sow_id = suppressWarnings(tbl(pool,"sow_list")) %>% filter(sow_code == var_sow,farm_id == var_farmID, culled == 0) %>% pull(id)
      df = data.frame("sow_id" = var_sowID, "served" = value)
      dbWriteTable(pool, name = 'sow_performance', value = df, overwrite = FALSE, append = TRUE, row.names = FALSE)
      output$sowList = spitOutSowList()
    }
  })

  observeEvent(input$nextServices,{
    # uses the sow performance ids to retrieve sow ids their batch and type adds week and farm id from input boxes
    df = getSowList()
    #conn <- poolCheckout(pool)
    rows <- input$sowList_rows_selected
    df = df %>% slice(rows)
    var_ids = df %>% pull(id) 
    var_ids = paste0(var_ids, collapse = ",")
    df = df %>% group_by(sow_id) %>% filter(id == max(id)) %>% ungroup() %>% select(sow_id, type, batch)
    #sow_codes = df %>% pull(sow_code)
    var_farmID = getFarmID(input$farms_qvr)
    #df_sow_ids = tbl(pool, "sow_list") %>% filter(sow_code %in% sow_codes, farm_id == var_farmID)
    #df = df %>% left_join(tbl(pool, "sow_list") %>% filter(farm_id == var_farmID),copy = T, by = c("sow_id" = "id")) %>% data.frame()
    sow_ids = data.frame(df, "served" = input$week_id, "location" = input$sow_location)
    if (input$batch_id != "") {
      df = data.frame(df %>% select(sow_id, type), "batch" = input$batch_id)
    }
    if (input$week_id != "") {
      sql = paste0("UPDATE sow_performance SET current = 0 WHERE id IN (", var_ids, ")")
      conn <- poolCheckout(pool)
      dbSendQuery(conn, sql)
      poolReturn(conn)
      dbWriteTable(pool, name = 'sow_performance', value = sow_ids, overwrite = FALSE, append = TRUE, row.names = FALSE)
      output$sowList = spitOutSowList()
      }
  })
  
  observeEvent(input$addSow,{
    #conn <- poolCheckout(pool)
    var_farmID = getFarmID(input$farms_qvr)
    var_sow = input$sow_code
    var_week = input$week_id
    var_already = suppressWarnings(tbl(pool,"sow_list")) %>% filter(sow_code == var_sow,farm_id == var_farmID, culled == 0) %>% data.frame()
    if (nrow(var_already) == 0) {
    df = data.frame("farm_id" = var_farmID, "sow_code" = var_sow)
    # write sow but check first
      showModal(modalDialog(
        title = "Add Sow",
        paste0("you are about to add sow ", var_sow, " to ", input$farms_qvr),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("ok21", "OK")
        )
      ))
      observeEvent(input$ok21,{
        dbWriteTable(pool, name = 'sow_list', value = df, overwrite = FALSE, append = TRUE, row.names = FALSE)
        if (var_week != "") {
          var_sow_id = suppressWarnings(tbl(pool,"sow_list")) %>% filter(sow_code == var_sow,farm_id == var_farmID, culled == 0) %>% pull(id)
          df = data.frame("sow_id" = var_sow_id, "served" = var_week, "location" = input$sow_location, "batch" = input$batch_id)
          dbWriteTable(pool, name = 'sow_performance', value = df, overwrite = FALSE, append = TRUE, row.names = FALSE)
          output$sowList = spitOutSowList()
        }
        removeModal()
      }, ignoreInit = TRUE)
    }
    #if (var_week != "") {
      #var_sow_id = suppressWarnings(tbl(pool,"sow_list")) %>% filter(sow_code == var_sow,farm_id == var_farmID, culled == 0) %>% pull(id)
      #df = data.frame("sow_id" = var_sow_id, "served" = var_week, "location" = input$sow_location, "batch" = input$batch_id)
      #print(df)
      
      # if a week has been added write it in
      #showModal(modalDialog(
        #title = "Add service record",
        #paste0("you are about to add sow ", var_sow, " to week ", var_week, " service record" ),
        #footer = tagList(
          #modalButton("Cancel"),
          #actionButton("ok22", "OK")
        #)
      #))
      #observeEvent(input$ok22,{
        #print(22)
        #print(df)
        #dbWriteTable(pool, name = 'sow_performance', value = df, overwrite = FALSE, append = TRUE, row.names = FALSE)
        #output$sowList = spitOutSowList()
        #removeModal()
      #}, ignoreInit = TRUE)      
      #}
    #dbWriteTable(pool, name = 'sow_performance', value = df, overwrite = FALSE, append = TRUE, row.names = FALSE)
  })
  
  #observeEvent(input$nextQVRs, {
    #df = getQVRs()
    #var_ids = df[input$qvrList_rows_selected,] %>% pull(id) 
    #var_ids = var_ids[!is.na(var_ids)]
    #var_ids = paste0(var_ids, collapse = ",")
    #mmm = df %>% slice(input$qvrList_rows_selected) %>% pull(farm_id)
    #mmm = data.frame("farm_id" = mmm,"quarter" = input$qvr_quarter)
    #dbWriteTable(pool, name = 'qvrList', value = mmm, overwrite = FALSE, append = TRUE, row.names = FALSE)
    #print(var_ids)
    #if (length(var_ids) > 0) {
      #sql = paste0("UPDATE qvrList set on_to_next = 1 WHERE id IN (", var_ids,")")
      #print(sql)
      #conn <- poolCheckout(pool)
      #dbSendQuery(conn, sql)
      #poolReturn(conn)
    #}
  #})
  
  output$downloadReport <- downloadHandler(
    filename = function() {
      if (input$include_headedLetter2 == T) {
        var_row = isolate(input$prescription_table_row_last_clicked)
        wds_prescription =  reactive(tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>% slice(var_row)) 
        var_name = wds_prescription() %>% pull(name)
        var_prescriptionID = wds_prescription() %>% pull(id)
        var_prescriptionDate = wds_prescription() %>% pull(date)
        #var_extraDetails = suppressWarnings(tbl(pool,"farmList")) %>% select (name, cph, slap_mark, postcode, assurance_number)
        #var_selectedQVR = var_selectedQVR %>% left_join(var_extraDetails, by = "slap_mark") %>% slice(input$QVRs_byFarm_row_last_clicked)      
        paste0('Prescription_', var_name,"-",var_prescriptionID, ", ",var_prescriptionDate,'.pdf'
        )
      } else if (input$include_VHP == FALSE & input$include_headedLetter == FALSE) {
        paste0('Report_',gsub(" ","",input$visits),'.pdf'
        )
      } else if (input$include_headedLetter == TRUE){
        var_scripts = prepareScripts(var_approved = 1, var_mailed = 0) %>% data.frame()
        var_selected = as.numeric(input$script_table2_rows_selected)
        var_scripts = var_scripts %>% slice (var_selected)
        paste0('script_',gsub(" ","",var_scripts$name),"-",gsub(" ","",var_scripts$ref_id),'.pdf'
        )
    } else {
      paste0('VHP_',gsub(" ","",input$visits),'.pdf'
      )}
    },
    #filename = "report.pdf",
    content = function(file) {
      saveVHP()
      #saveSalmonella()
      showModal(modalDialog("Downloading...", easyClose = TRUE, footer=NULL))
      on.exit(removeModal())
      src <- normalizePath('report.Rmd')
      
      # temporarily switch to the temp dir, in case you do not have write
      # permission to the current working directory
      owd <- setwd(tempdir())
      on.exit(setwd(owd))
      file.copy(src, 'report.Rmd')
      
      library(rmarkdown)
      out <- render('report.Rmd', pdf_document()
      )
      file.rename(out, file)
      removeModal()
    })

  output$downloadReport2 <- downloadHandler(
    filename = function() {
        var_scripts = prepareScripts(var_approved = 1, var_mailed = 0) %>% data.frame()
        var_selected = as.numeric(input$script_table2_rows_selected)
        var_scripts = var_scripts %>% slice (var_selected)
        paste0('script_',gsub(" ","",var_scripts$name),"-",gsub(" ","",var_scripts$ref_id),'.pdf'
        )
    },
    #filename = "report.pdf",
    content = function(file) {
      showModal(modalDialog("Downloading...", easyClose = TRUE, footer=NULL))
      on.exit(removeModal())
      src <- normalizePath('report.Rmd')
      
      # temporarily switch to the temp dir, in case you do not have write
      # permission to the current working directory
      owd <- setwd(tempdir())
      on.exit(setwd(owd))
      file.copy(src, 'report.Rmd')
      library(rmarkdown)
      out <- render('report.Rmd', pdf_document()
      )
      file.rename(out, file)
      removeModal()
    })
  
  output$downloadReport3 <- downloadHandler(
    filename = function() {
      var_fm =  input$fieldsman     
      var_date = format(today(),"%d%b%y")
      paste0('fieldreport_',gsub(" ","",var_fm),"-", var_date,'.pdf'
      )
    },
    #filename = "report.pdf",
    content = function(file) {
      showModal(modalDialog("Downloading...", easyClose = TRUE, footer=NULL))
      on.exit(removeModal())
      src <- normalizePath('report.Rmd')
      
      # temporarily switch to the temp dir, in case you do not have write
      # permission to the current working directory
      owd <- setwd(tempdir())
      on.exit(setwd(owd))
      file.copy(src, 'report.Rmd')
      library(rmarkdown)
      out <- render('report.Rmd', pdf_document()
      )
      file.rename(out, file)
      removeModal()
    })
  
  
  output$duplicateScript <- downloadHandler(
    filename = function() {
      var_scripts = prepareScripts(var_approved = 1, var_mailed = 1) %>% data.frame()
      var_selected = as.numeric(input$script_table3_rows_selected)
      var_scripts = var_scripts %>% slice (var_selected)
      paste0('script_',gsub(" ","",var_scripts$name),"-",gsub(" ","",var_scripts$ref_id),'.pdf'
      )
    },
    #filename = "report.pdf",
    content = function(file) {
      showModal(modalDialog("Downloading...", easyClose = TRUE, footer=NULL))
      on.exit(removeModal())
      src <- normalizePath('report.Rmd')
      
      # temporarily switch to the temp dir, in case you do not have write
      # permission to the current working directory
      owd <- setwd(tempdir())
      on.exit(setwd(owd))
      file.copy(src, 'report.Rmd')
      library(rmarkdown)
      out <- render('report.Rmd', pdf_document()
      )
      file.rename(out, file)
      removeModal()
    }) 
  
  output$deliveryNote <- downloadHandler(
    filename = function() {
      var_rows_note = as.numeric(input$pharmacy_table_rows_selected) 
      #x = preparePharmacy() 
      if (local(input$farms_pharmacy) != "") {
        x = preparePharmacy7() %>% filter(name == local(input$farms_pharmacy)) %>% arrange(desc(id)) %>% filter(row_number() %in% var_rows_note) 
        x_product_id = x %>% pull(product_id)
        #%>% select(-product_id)
      } else {
        x = preparePharmacy7() %>% arrange(desc(id)) %>% filter(row_number() %in% var_rows_note)
        x_product_id = x %>% pull(product_id)
      }
      x = x %>% filter(row_number() %in% var_rows_note) %>% select("farm" = name, product, wd, batch_number, expiry, quantity, disease)
      #for (i in 1:length(var_rows_note)) {
      if (length(var_rows_note) == 1) {
        var_instructions = input$textDelivery
        wds_delivery = data.frame("product_id" = x_product_id, "instructions" = var_instructions)
        dbWriteTable(pool, name = 'delivery_instructions', value = wds_delivery, overwrite = FALSE, append = TRUE, row.names = FALSE)
      }
      #mutate(wd = paste0(wd, " days"))
      var_name_note = x %>% pull(farm)
      paste0('delivery_note_', var_name_note[1], '_', format(today(),"%d %b %y"), '.pdf'
      )
    },
    #filename = "report2.pdf",
    content = function(file) {
      showModal(modalDialog("Downloading...", easyClose = TRUE, footer=NULL))
      on.exit(removeModal())
      src <- normalizePath('report2.Rmd')
      
      # temporarily switch to the temp dir, in case you do not have write
      # permission to the current working directory
      owd <- setwd(tempdir())
      on.exit(setwd(owd))
      file.copy(src, 'report2.Rmd')
      library(rmarkdown)
      out <- render('report2.Rmd', pdf_document()
      )
      file.rename(out, file)
      removeModal()
    }) 
  
  

  #output$downloadReportBtn = renderUI({
   # validate(
    #  need(input$visits != "" & !is.null(input$investigating_veterinarian), "please select a visit and ensure a vet is selected")
    #)
    #downloadButton('downloadReport')
  #})
  
  
  observe({
    if (length(input$visits) + length(input$investigating_veterinarian) > 0) {
    if (input$visits != "" & !is.null(input$investigating_veterinarian)) {
      shinyjs::show("downloadReport")
    } else {
      shinyjs::hide("downloadReport")
    }
    }
  })
  
  
  
  
  
  #output$downloadReportBtn2 = renderUI({
    #validate(
     # need(input$include_headedLetter == TRUE & !is.null(input$investigating_veterinarian), "please check include and ensure a veterinarian is selected")
    #)
    #validate(
     # need(!is.null(input$script_table2_row_last_clicked) & input$cbx_duplicate_script == FALSE, "please select script")
    #)
    #downloadButton('downloadReport2',style = "color:white;background-color: green;")
  #})
  
  #output$downloadReportBtn3 = renderUI({
   # validate(
    #  need(input$include_fieldReport, "check box")
    #)
   # downloadButton('downloadReport3', "download", style = "color:white;background-color: green;")
  #})
  
  observe({
    if (length(input$include_fieldReport) > 0) {
      if (input$include_fieldReport == T) {
        shinyjs::show("downloadReport3") 
      } else {
        shinyjs::hide("downloadReport3")
      
      }
    }
  })
  
  
  
  
  
  
  #output$deleteScriptButton <- renderUI({
    #validate(
     # need(!is.null(input$script_table_rows_selected), "choose script")
    #)    
    #actionButton("deleteScriptButton", "Delete Script", style = "color:white;background-color: red;")
  #})
  
  #output$script_load_Btn <- renderUI({
    #validate(
     # need(!is.null(input$script_table3_rows_selected), "choose approved and mailed script to pre load selection boxes")
   # )    
    #actionButton("script_load", "load script", style = "color:white;background-color: orange;")
  #})
  
  #output$deleteScriptButton2 <- renderUI({
    #validate(
    #  need(!is.null(input$script_table3_rows_selected), "choose approved and mailed script")
    #)    
    #actionButton("deleteScriptButton2", "Delete Approved Script", style = "color:white;background-color: red;")
  #})
  
  observe({
      if(!is.null(input$script_table3_rows_selected)) {
          shinyjs::show("script_load")
          shinyjs::show("deleteScriptButton2")
          shinyjs::show("resolveScript")
        } else {
          shinyjs::hide("script_load")
          shinyjs::hide("deleteScriptButton2")
          shinyjs::hide("resolveScript")
      }
    })
  
  
  observe({
    if (length(input$include_headedLetter) * length(input$investigating_veterinarian) *length(input$cbx_duplicate_script) > 0) {
      if (input$include_headedLetter == TRUE & !is.null(input$script_table3_rows_selected) & input$cbx_duplicate_script == TRUE & !is.null(input$investigating_veterinarian)) {
        shinyjs::show("duplicateScript") 
      } else {
        shinyjs::hide("duplicateScript") 
        }
    }
  })
  
  
  
  
  
  #output$deleteEventButton <- renderUI({
    #validate(
    #  need(input$chbx_addEvent == T, "")
    #)    
    #actionButton ('deleteEvent','delete', style = "color:white;background-color: orange;")
  #})
  
  #output$recalculateEvent <- renderUI({
    #validate(
      #need(input$chbx_addEvent == T, "")
    #)    
    #actionButton ('recalculateEvent', 'recalculate')
  #})
  
  
  #output$deleteVisitButton <- renderUI({
    #actionButton("deleteVisit", "Delete Visit",style = "color:white;background-color: orange;")
  #})
  
  #output$deleteVisitButton2 <- renderUI({
    #actionButton("deleteVisit2", "Delete Visit",style = "color:white;background-color: orange;")
  #})
  
  #output$softDeleteExaminationButton <- renderUI({
    #validate(
      #need(!is.null(input$table_LastReported_rows_selected), "choose examination")
    #) 
    #actionButton("softDeleteFarmButton", "Soft Delete Examination")
  #})
  
  #output$table_LastReported = DT::renderDT({
    #input$import_BPHS_Pauls
    #input$import_BPHS
    #input$deleteFarmButton
    #input$chbx_last_abattoir
    #if (input$chbx_last_abattoir == TRUE) {
      #makeLastReported()
    #}
  #}, selection = 'single', rownames= FALSE)
  
  #output$products_medication = renderUI({
    #wds_poars = tbl(pool, "products") %>% pull(product)
    #selectInput("products_medication","products_medication",choices = wds_poars, multiple = TRUE)
  #})
  
  #output$quarters_MB = renderUI({
    #selectInput("quarters_MB","quarters_MB",choices = levels(wds_poars$Quarters), multiple=TRUE)
  #})
  
  #output$sl_variable_lab = renderUI ({
    #inFile <- input$file1
    #if (!is.null(inFile)) {
      #wdsFoo = read.csv(inFile$datapath)
      #if (length(names(wdsFoo)) >= 4) {
        #names(wdsFoo)= c("label","group","variable","value")
        #selectInput("sl_variable_lab","measure variables",choices=levels(wdsFoo$group),selected=levels(wdsFoo$group),multiple=TRUE)
      #}
    #}
  #})
  
  #output$rbtn_source = renderUI({
    #radioButtons("rbtn_source","source",choices = c("QVR"="QVR","import"="import"))
  #})
  
  #output$who_tag = renderUI({
    #if (length(input$insertBtn) > 0) {
      #if (input$insertBtn > 0) {
        #selectizeInput("tag",label = "Who tag", choices = c(1:isolate(input$insertBtn)), multiple = T)
      #}
    #}
  #})
  
  #output$who_euth = renderUI({
    #if (length(input$insertBtn) > 0) {
      #if (input$insertBtn > 0) {
        #selectizeInput("euth",label = "Who euthanaisa", choices = c(1:isolate(input$insertBtn)), multiple = T)
      #}
    #}
  #})
  
  #output$who_dock = renderUI({
    #if (length(input$insertBtn) > 0) {
      #if (input$insertBtn > 0) {
        #selectizeInput("dock",label = "Who teeth and tail", choices = c(1:isolate(input$insertBtn)), multiple = T)
      #}
    #}
  #})
  
  #output$salmonella_tally = DT::renderDT({
    #if (whatFile() == "salmonella") {
      #mm = tbl(pool,"salmonella") %>% select(months,month) %>% group_by(months,month) %>% tally() %>% data.frame() %>% filter(months > (max(months) - 7)) %>% arrange(desc(months)) %>% select(month, "farms" = n)
    #}
  #}, rownames = FALSE, options = list(dom = 't', initComplete = JS(
    #"function(settings, json) {",
    #"$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});",
    #"}")
  #), caption = "Summary last 12 months")
  
  #output$salmonella = renderPlot({
    ##req(credentials()$user_auth)
    #if (input$chbx_include_salmonellaBoxPlot == TRUE) {
     # wds_plot = prepareSalmonella() %>% 
        #select(slap_mark,salmonella,name,quarter) %>% data.frame() %>% group_by(slap_mark,name,quarter) %>% 
        #summarise(salmonella=mean(salmonella, na.rm = TRUE)) %>%
        #filter(quarter %in% input$quarters_salmonella)
      #myFarm = filter(wds_plot, name %in% input$farms_salmonella)
      #z=ggplot(wds_plot, aes(x=quarter,y=salmonella))
      #if (length(input$farms_salmonella)==1) {
        #z=z+geom_boxplot(outlier.size=0, aes(group = quarter)) +geom_point(data = myFarm, aes(colour = factor(round(salmonella,2)))) +labs(x="",y = "proportion positive") + scale_colour_brewer(palette="Set1",name = "") + ggtitle(bquote('surface of'~.(input$quarters_salmonella) ~ m^{2}))
        #z = z + theme(plot.title = element_text(size = rel(0.5)),axis.text = element_text(size = rel(0.5)),axis.title = element_text(size = rel(0.5)),legend.title = element_text(size = rel(0.5)),legend.text = element_text(size = rel(0.5)))
      #} else {
        #z=z+geom_boxplot(outlier.size=0, aes(group = quarter)) +geom_point(data = myFarm, aes(colour = factor(name)),size = 4) +
          #labs(x="",y = "proportion positive") + scale_colour_brewer(palette="Set1",name = "farms") + ggtitle(bquote('surface of'~.(input$quarters_salmonella) ~ m^{2}))
        #z = z + theme(plot.title = element_text(size = rel(0.5)),axis.text = element_text(size = rel(0.5)),axis.title = element_text(size = rel(0.5)),legend.title = element_text(size = rel(0.5)),legend.text = element_text(size = rel(0.5)))
        #z = z + theme(axis.ticks = element_blank(), axis.text.x = element_blank(), plot.title = element_text(size = rel(0.5)),axis.text = element_text(size = rel(0.5)),axis.title = element_text(size = rel(0.5)),legend.title = element_text(size = rel(0.5)),legend.text = element_text(size = rel(0.5)))
      #}  
      #print(z)
    #}
  #})
  
  #output$salmonella2 = renderPlotly({
    ##req(credentials()$user_auth)
    #if (input$chbx_include_salmonellaTimeline == TRUE) {
      #wds_plot = prepareSalmonella() %>% 
        #select(slap_mark, salmonella, name, quarter, date) %>% 
        #data.frame() %>%
        #na.omit(cols=c("salmonella", "quarter")) %>% 
        #filter(as.character(date)<as.character(input$daterange[2]) &  as.character(date)>as.character(input$daterange[1])) %>% 
        #mutate(date = as.Date(date), trend = as.character(ifelse(!as.character(name) %in% input$farms_salmonella, "industry", as.character(name))), salmonella = round(salmonella,2))
      #if (input$rbtn_salmonellaGrouping == "all") {
        #wds_plot$trend[(wds_plot$name %in% input$farms_salmonella)] = "my farms"
      #}
      #wds_plot$trend = factor(wds_plot$trend)
      #myFarm = filter(wds_plot, name %in% input$farms_salmonella)
      #z=ggplot(wds_plot, aes(date,y=salmonella)) + geom_hline(yintercept = 0.5, colour="grey", linetype = "longdash")
      #if (length(input$farms_salmonella)==1) {
        #z=z+geom_smooth(data = wds_plot, aes(x=date,y=salmonella, group = trend, linetype = trend, color = trend ), method = "glm", formula = y ~ ns(x,input$bendy), se = input$se)  +
          #geom_point(data = myFarm, aes(colour = "proportion positive"),size = 4) + 
          #scale_colour_brewer(palette="Set1",name = input$farms_salmonella) + scale_linetype_manual(name = "trend", values = c(1, 2)) + 
          #ggtitle("Timeline of salmonella scores") +labs(y = "proportion positive", x = "date") + ylim(-0.01,1.01) +
          #scale_x_date()
      #} else {
        #z=z+geom_smooth(data = wds_plot, aes(x=date, y=salmonella, group = trend, linetype = trend, colour = trend), method = "glm", formula = y ~ ns(x,input$bendy), se = input$se)  + 
          #scale_linetype_manual(values=c(1:3,1:3,1:3,1:3), label = function(x) abbreviate(x, minlength=10)) + 
          #scale_color_manual(values=c("red","red","red","lime green","lime green","lime green","blue","blue","blue","black","black","black"), label=function(x) abbreviate(x, minlength=10)) + 
          #ggtitle("Timeline of salmonella scores") +labs(y = "proportion positive", x = "quarters") + ylim(-0.01,1.01)
      #}
      #if (input$chbx_addPoints == TRUE) 
      #{ 
        #z = z + geom_point(data = wds_plot[wds_plot$trend != "industry",], aes(shape = trend, text = paste('farm: ', name)), size = 4) + 
          #scale_shape_discrete(solid=F)
      #}
      #if (input$chbx_addEvent == T & !is.null(isolate(input$events_rows_selected))) {
        #Farm = getFarmID(isolate(input$farms_qvr))
        #events = tbl(pool, "farm_events") %>% 
          #select(id, farm_id, date, event) %>% 
          #filter (farm_id %in% Farm) %>% 
          #data.frame() %>% arrange(desc(id)) %>%
          #mutate(date = as.Date(date))
        #s = isolate(input$events_rows_selected)
        #z = z + geom_vline(data = events[s,], aes(xintercept = date, colour = event)) + geom_label_repel(data = events[s,], aes(x = date, y = 0.2, label = event, colour = event),fill = NA) +
          #scale_colour_manual(values = c("red", "dark blue", "dark green", "black", "purple", "brown", "gray", "lime green"),name = NULL) + 
          #guides(linetype=FALSE) +
          #coord_cartesian(ylim=c(-0.1, 0.71))
      #}
      #if (input$annotation_sal==TRUE) {
      #wdsFoo = data.frame(input$foo, row.names = NULL)
      #names(wdsFoo)=c("label","group","variable","value")
      #wdsFoo$value=as.Date(as.character(wdsFoo$value))
      #wdsFoo$label=paste0(as.character(wdsFoo$label)
      #wdsFoo$variable=as.character(wdsFoo$variable)
      #wdsFoo$group=as.Date(as.character(wdsFoo$group))
      #z = z + geom_vline(xintercept = as.numeric(wdsFoo$value),colour = "red", linetype = 'longdash') + 
      # geom_label(data = wdsFoo, aes(x = group,y = as.numeric(variable),label = label),hjust=0, vjust=0, fill = "navy blue", color = "white") + 
      #  expand_limits(x = (max(wdsFoo$group)+30))
      #}
      #Z<-a+stat_smooth(aes(group = 1), se=isolate(input$confidence),method = "glm", formula = y ~ ns(x,isolate(var_bendy())), na.rm = TRUE)+labs(title = paste0("distribution of ",wdsMean$variable), x = isolate(var_timespan()), y = "proportion") + theme(axis.text.x = element_text(angle = -45, vjust=0))
      #ggplotly(z)
      #output$downloadSalmonellaTL <- downloadHandler(
        #filename =  'MyShinySalnonella.png',
        #content = function(file) {
          #ggsave(file, plot = z, device = "png")
        #}
      #)
      #gp = ggplotly(z + theme(legend.title=element_blank()) ,tooltip=c("x", "y", "text"))
      #gp
    #}
  #})
  #output$salmonellaTable = DT::renderDT({
      #wds_plot = prepareSalmonella() %>% 
        #select(slap_mark, salmonella, name, quarter, date) %>% 
        #data.frame() %>%
        #na.omit(cols=c("salmonella", "quarter")) %>% 
        #filter(quarter %in% input$quarters_salmonella, name %in% input$farms_salmonella) %>% 
        #arrange(name, desc(date)) %>%
        #mutate(date = format(as.Date(date),"%b %y"), salmonella = round(salmonella,2)) %>%
        #select(name, date, salmonella) %>%
        #data.frame()
      #names(wds_plot)= c("farm","date","score")
      #wds_plot
      #print(kable(x, row.names=FALSE, caption = salmonella scores))
  #},rownames= FALSE)
  
  #output$foo = DT::renderDT({
    #renderFoo()
  #},rownames= FALSE)
  
  #output$QVRs_byFarm = DT::renderDT({
    #suppressWarnings(tbl(pool,"QVRs")) %>% collect() %>% filter(slap_mark %in% getSlap(input$farms_qvr)) %>% data.frame() %>% arrange(desc(visit_on))
  #},selection = 'single', escape = FALSE,rownames= FALSE)
  
  #output$diseaseStatus <- renderUI({
    #wds_diseaseStatus <- prepareDiseaseStatus() %>% select(attribute,value) %>% data.frame() 
    #if (input$rbtn_status == "select") {
      #selectInput("diseaseStatus","Disease Status",choices = wds_diseaseStatus[wds_diseaseStatus$attribute == "diseaseStatus", "value"])
    #} else {
      #textInput("diseaseStatus","Disease Status")
    #}
  #})
  
  #output$status_attribute <- renderUI({
    #selectInput("status_attribute","What",choices = c("Disease Status" = "diseaseStatus", "Health Program" = "healthProgram"))
  #}) 
  
  #output$status_name <- renderUI({
    #var_nameList = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% pull(name) %>% unique()
    #selectInput(
      #"status_name","Farm Name",
      #choices = var_nameList, multiple = TRUE)
  #})
  
  #output$table_status = DT::renderDT({
    #if (input$chbx_show_DS == TRUE) {
      #wds_diseaseStatus <- prepareDiseaseStatus() %>% data.frame()
      #wds_diseaseStatus
    #} else
      #NULL
  #},filter = 'top')
  
  #output$exportDiseaseStatus <- downloadHandler(
    #filename = "wds_comparison.csv",
    #content = function (file){
      #write.csv(myout(), file,
                #row.names = FALSE)
    #}
  #)
  
  
  samsout = reactive ({
    date1 = local(input$disp_date)[1]
    date2 = local(input$disp_date)[2]
    var_pharmacy_byFarm =suppressWarnings(tbl(pool, "pharmacy"))  %>% 
      data.frame() %>%
      filter(date >= date1 & date < date2, deleted == 0) %>%
      select(farm_id, product_id, quantity, disease) %>% 
      left_join(suppressWarnings(tbl(pool, "products")) %>% select(id, "product" = stupid_name, pack_size, type, MA), by = c("product_id" = "id"), copy = T) %>% filter(type == "antibiotic") %>%
      select(-product_id) %>%
      filter(product != "Intra Dysovinal",product != "Intra Aqua Acid 225L") %>%
      left_join(suppressWarnings(tbl(pool, "farmList")) %>% select(farm_id, name, cph, "pig_type" = type), by = "farm_id", copy = T) %>%
      group_by(name, pack_size, product, disease, cph, MA, pig_type) %>% summarise("total"=sum(quantity))
    var_pharmacy_byFarm = var_pharmacy_byFarm %>% filter(total != 0, !name %in% c("Robs Van","Iains Van", "PAs Van", "Petes Van", "Marks Van", "Steves Van", "Oakleigh Cattle")) %>%
      mutate(pig_type = ifelse(pig_type == 1, "Finisher 13 weeks to finish", ifelse(pig_type %in% c(2,5), "Breeding pigs (sows, boars, gilts)","weaner/grower 5-12 weeks"))) %>%
      ungroup() %>% data.frame() %>% mutate("total_volume" = pack_size*total) %>% select(cph, MA, product, pack_size ,total,total_volume, disease, pig_type, name)
    names(var_pharmacy_byFarm) = c("Holding number", "MA number", "Medicine/product", "Unit quantity", "Number of units", "total volume", "Primary reason for treatment","Pig type", "Farm Name")
    return(var_pharmacy_byFarm)
  })
  
  
  samsout2 = reactive ({
    date1 = local(input$disp_date)[1]
    date2 = local(input$disp_date)[2]
    var_scripts_byFarm = prepareScripts(var_approved = 1, var_mailed = 1, var_cph = 1) %>% 
      mutate("total_kgs" = inclusion*feed_qty1/1000) %>%
      filter(date<date2 & date>=date1) %>%
      select(name, cph, product, authorisation_num, feed_qty1, total_kgs, disease, type) %>% data.frame() %>%
      filter(product != "PigZin Premix") %>% 
      group_by(name, cph, product, authorisation_num, disease, type) %>% summarise("total kgs product"=sum(total_kgs), "total kgs feed" = sum(feed_qty1) * 1000) %>%
      mutate("total kgs product" = ifelse(product %in% c("Trimediazine 15 Premix","Sulfoprim 15%"), `total kgs product`/2,`total kgs product`),"total kgs feed" = ifelse(product %in% c("Trimediazine 15 Premix","Sulfoprim 15%"), `total kgs feed`/2,`total kgs feed`),
           type = ifelse(type %in% c(3,4),"Finisher 13 weeks to finish", ifelse(type %in% c(5,6,7), "Breeding pigs (sows, boars, gilts)","weaner/grower 5-12 weeks"))) %>%
    ungroup() %>% data.frame()
  return(var_scripts_byFarm)
  })
  
  
  beasout = reactive ({
    x <- suppressWarnings(tbl(pool,"pharmacy")) %>% 
      data.frame() %>% 
      filter(from == "Pharmacy", deleted == 0, date >= input$disp_date[1], date < input$disp_date[2]) %>% 
      left_join(suppressWarnings(tbl(pool, "products")) %>% select(id, product), copy = T, by = c("product_id" = "id")) %>% 
      select(-product_id) %>%
      mutate(product = paste(product, batch_number, sep = " ")) %>% 
      select(date, quantity, product, farm_id) %>% 
      left_join(suppressWarnings(tbl(pool, "farmList")) %>% 
      select(farm_id, name), copy = T, by = "farm_id") %>% 
      select(-farm_id) %>%
      #select(product, quantity, date, name) %>% 
      group_by(product, date, name) %>% #data.frame() %>%
      summarise("quantity" = sum(quantity, na.rm = T)) %>%
      ungroup() %>%
      select(product, quantity, date, name)
    names(x) = c("Product Description", "Quantity", "Date booked out of stock", "Location")
    return(x)
  })
  
  zoesout = reactive ({
    var_farm = suppressWarnings(tbl(pool, "farmList")) %>% 
      filter(vet_code == "Peddars") %>% 
      select(farm_id, name) %>% 
      data.frame()
    #print(var_farm)
    var_BN = suppressWarnings(tbl(pool, "batchNumbers")) %>% 
      select(batch_number, price) %>% 
      data.frame()
    #print(var_BN)
    var_price_by_farm = suppressWarnings(tbl(pool, "pharmacy")) %>% 
      data.frame() %>%
      filter(date >= input$disp_date[1], date < input$disp_date[2], deleted == 0) %>%
      select(farm_id, date, quantity, batch_number) %>% 
      left_join(var_BN, copy = T, by = "batch_number") %>%
      left_join(var_farm, copy = T, by = "farm_id") %>%
      mutate(cost = quantity*price) %>% group_by(name) %>% summarise(cost = sum(cost, na.rm = T))
    return(var_price_by_farm)
  })
  
  output$downloadBea <- downloadHandler(
    filename = "beas_spreadsheet.csv",
    content = function (file) {
      write.csv(beasout(), file,
                row.names = FALSE)
    }
  )
  
  
  output$downloadSam <- downloadHandler(
    filename = "sams_spreadsheet.csv",
    content = function (file) {
      write.csv(samsout(), file,
                row.names = FALSE)
    }
  )
  
  output$downloadSam2 <- downloadHandler(
    filename = "sams_spreadsheet_feed.csv",
    content = function (file) {
      write.csv(samsout2(), file,
                row.names = FALSE)
    }
  )
  
  
  
  output$downloadZoe <- downloadHandler(
    filename = "zoes_spreadsheet.csv",
    content = function (file) {
      write.csv(zoesout(), file,
                row.names = FALSE)
    }
  )
  
  #output$fileUploaded <- reactive({
    #return(var_group() == TRUE)
  #})
  
  #outputOptions(output, 'fileUploaded', suspendWhenHidden=FALSE)
  
  #output$quarters_salmonella = renderUI({
    #wds_salmonella = prepareSalmonella() %>% pull(quarter) %>% unique()
    #selectInput("quarters_salmonella","quarters salmonella",choices= wds_salmonella, multiple=TRUE)
  #})
  
  #output$quarters_BPHS = renderUI({
    #input$import_BPHS
    #input$import_BPHS_Pauls
    #mm = suppressWarnings(tbl(pool, "examinations")) %>% collect()
    #mm = mm %>% arrange(desc(DateAssessed)) %>% pull(DateAssessed) 
    #mm = mm %>% as.Date() %>% cut("quarter") %>% unique() %>% as.Date() %>% format(format = "%b-%y")
    #selectInput("quarters_BPHS","quarters abattoir surveillance",choices= mm,multiple=TRUE)
  #})
  
  #observeEvent(c(input$import_BPHS,input$import_BPHS_Pauls){
    #updateSelectInput(session, "quarters_BPHS", choices = suppressWarnings(tbl(pool, "examinations")) %>% pull(DateAssessed) %>% as.Date() %>% cut("quarter") %>% unique() %>% as.Date()  %>% format(format = "%b-%y") ,selected = )
  #})
  
  
  #output$diseases_BPHS = renderUI({
    #selectInput ("diseases_BPHS","slaughter lesions",choices = c("ProportionPL", "ProportionEP", "ProportionPC", "ProportionEP10", "ProportionAPP", "retained", "ProportionMS", "ProportionViral", "AvEP","tails"), multiple = TRUE)
  #})
  
  #output$update_BPHSSelect = renderUI({
    #inFile <- input$file1
    #if (!is.null(inFile)) {
      #actionButton("update_BPHSSelect", "transfer farm names csv file to abattoir farms")
    #}
  #})
  
  
  #output$Btn_importRos = renderUI({
    #inFile <- input$file1
    #if (!is.null(inFile)) {
      #actionButton("import_Ros", "Import health data")
    #}
  #}) 
  
  ## observe the button being pressed
  #observeEvent(input$showRTFarms, {
      #shinyjs::toggle("RTBox_outer")
  #})
  
  #observeEvent(input$showSlaughterSummary, {
    #shinyjs::toggle("showSlaughterSummaryBox_outer")
  #})
  
  #observeEvent(input$showBiocheckFarms, {
    #shinyjs::toggle("BiocheckBox_outer")
  #})
  
  #observeEvent(input$addHerd,{
    #validate(
      #need(input$farms_medication != "","")
    #)
    #var_ClientAccNo = preparePOARs() %>% filter(Name == input$farms_medication) %>% pull(ClientAccNo) %>% unique()
    #mm = suppressWarnings(tbl(pool, "pigNums")) %>% select(ClientAccNo, Year) %>% filter(ClientAccNo == var_ClientAccNo, Year == input$yearHerdSize) %>% data.frame() %>% nrow()  
    #if (mm == 1) {
      #conn <- poolCheckout(pool)
      #sql = paste0('UPDATE pigNums set PigsSold = ', input$pigsSold,  ' WHERE ClientAccNo= ', var_ClientAccNo, ' AND Year= ',input$yearHerdSize)
      #dbSendQuery(conn, sql)
      #poolReturn(conn)
    #} else {
      #var_value = data.frame("ClientAccNo" = var_ClientAccNo, "Year" = input$yearHerdSize, "PigsSold" = input$pigsSold)
      #dbWriteTable(pool, name = 'pigNums', value = var_value, overwrite = FALSE, append = TRUE, row.names = FALSE)
    #}
  #},ignoreInit = TRUE)
  
 # observeEvent(input$addAccNo,{
  #  validate(
  #    need(nchar(input$txtClientNumber) > 1,"no client number")
   # )
   # if (isolate(input$farms_qvr != "")) {
   # var_name = input$farms_qvr
    #} else {
    #var_name = input$farms_medication  
    #}
    #var_accNum = suppressWarnings(tbl(pool, "farmList")) %>%  filter(vet_code == "Peddars") %>% filter(name == var_name) %>% pull(client_number)
    #if (!is.na(var_accNum)) {
      #if (var_accNum != "") {
      #var_accNumPhrase = paste0(" this farm already has an accNum ",var_accNum)
     # } else {
     # var_accNumPhrase = " "
     # }
    #showModal(modalDialog(
     # title = "Add account number",
      #paste0("you are about to add account number ", input$txtClientNumber, " to ", var_name, var_accNumPhrase),
     # footer = tagList(
      #  modalButton("Dismiss"),
       # actionButton("ok5", "OK",style = "color:white;background-color: red;")
      #)
    #))
    #observeEvent(input$ok5,{
      #isolate({
        #conn <- poolCheckout(pool)
        #sql = paste0('UPDATE farmList set client_number = ', input$txtClientNumber,  ' WHERE name = "', var_name, '"')
        #dbSendQuery(conn, sql)
        #poolReturn(conn)
        #output$table_clientNumber = renderTable ({
          #mm = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name == input$farms_qvr) %>% select(name, slap_mark, client_number)
        #},rownames = FALSE)
        #removeModal()
      #})
      #},ignoreInit = TRUE)
  #},ignoreInit = TRUE)
  

  
  ##### working variables and datasets

  observeEvent(input$reset, {
    #input$file1 <- NULL
    reset('inFile')
    shinyjs::show("import_beas")
  },ignoreInit = TRUE)
  
  sketch = htmltools::withTags(table(
    class = 'display',
    thead(
      tr(
        th(rowspan = 2, 'ID'),
        th(rowspan = 2, 'Date'),
        th(rowspan = 2, 'Farm'),
        th(rowspan = 2, 'Type'),
        th(rowspan = 2, 'Laboratory'),
        th(rowspan = 2, 'Description'),
        th(rowspan = 2, 'Tests'),
        th(rowspan = 2, 'Comments'),
        th(colspan = 2, 'Fee')
      ),
      tr(
        th(rowspan = 1, 'Lab'),
        th(rowspan = 1, 'Post')
      )
    )
  ))
  
  #observeEvent(input$farms_qvr,{
    ##req(credentials()$user_auth)
    #if (!is.nuvll(input$farms_qvr)) {
    #output$Louise = renderDT({
      #mm = getLouise()
      #validate(
        #need(!is.null(mm),"farm selected has had no lab submissions")
      #)
      #mm}, container = sketch, selection = 'single', rownames = FALSE, options = list(dom = 't', initComplete = JS(
        #"function(settings, json) {",
        #"$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});",
        #"}"), autoWidth = TRUE, scrollX=TRUE, scrollY = TRUE,  ordering=F))
    #}
  #},ignoreInit = TRUE)
  
  User = reactive({
    varUsername <- reactive({
      session$user
      })
    
    if (is.null(varUsername())) {
      User = "BQP"
      } else {
        User = varUsername()
        }
    User
    })

  #var_action_points = reactive({
    #var_action_points = character()
      #if (input$insertAP > 0) {
      #for (i in 0:input$insertAP) {
        #var_hello = input[[paste0("ap", i+1)]]
        #if (i == 0) {
          #var_action_points = data.frame("AP" = var_hello, row.names = NULL)
          #var_action_points$AP = as.character(var_action_points$AP)
        #} else {
          #var_action_points = rbind(var_action_points, var_hello, make.row.names = FALSE)
        #}
      #}
      #names[var_action_points] = "AP"
        #var_action_points = var_action_points[var_action_points$AP!="",]
      #} else if (length(input$visits) > 0) {
        #wds_VHP = prepareVHP()
        #if (input$visits %in% wds_VHP$id) {
          #var_action_points = wds_VHP[wds_VHP$id == input$visits,"input_actions1"]
          #var_action_points = gsub("\\|",", ",var_action_points)
        #}
      #}
    #data.frame(var_action_points, row.names = NULL)
  #})
  
  #var_training = reactive({
    #var_training = character()
    #if (input$insertBtn > 0) {
      #for (i in 0:input$insertBtn) {
        #var_hello = input[[paste0("smber", i+1)]]
        #if (i == 0) {
          #var_training = data.frame("smber" = var_hello, row.names = NULL)
          #var_training$smber = as.character(var_training$smber)
        #} else {
          #var_training = rbind(var_training, var_hello, make.row.names = FALSE)
        #}
      #}
      #names[var_action_points] = "AP"
      #var_training = var_training[var_training$smber!="",]
    #} else if (length(input$visits) > 0) {
      #wds_VHP = prepareVHP()
      #if (input$visits %in% wds_VHP$id) {
        #var_training = wds_VHP[wds_VHP$id == input$visits,"input_actions2"]
        #var_training = gsub("\\|",", ",var_training)
      #}
    #}
    #data.frame(var_training, row.names = NULL) 
  #})
  

    #var_movements = reactive ({ 
      #if (input$include_qvr == T) {
      #wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% data.frame()
        #var_movements = distinct(wds_farmList[wds_farmList$cph %in% unlist(strsplit(gsub("\\|","B",wds_qvr_farms()[i,"source_farms"]),"B")),c("name","postcode","assurance_number")])
      #if (!is.null(getSourceFarms())) {
        #var_movements = wds_farmList %>% filter (assurance_number %in% unlist(strsplit(gsub("\\|","B",getSourceFarms()[1,3]),"B"))) %>% select (name, postcode, assurance_number) %>% distinct()
        #if (nrow(var_movements) > 0) {
        #var_movements = cbind(var_movements, getSourceFarms()[1,"quarters"], input$farms_qvr)
       # }
       # } else {
      #}
      #}
     #if (length(names(var_movements))==5) {
       # names(var_movements) = c("source name", "source postcode", "source assurance number","quarter","farm name")
     # }
     # var_movements
    #})
    
    #var_farmDetails = reactive({
      #if (input$include_qvr == T) {
       # validate(
        #need(input$farms_qvr!= "" & input$quarters_qvr!= "","select a valid farm and quarter")
      #)
      #if (!is.null(getSourceFarms())) {
        #print(11)
        #var_sourceFarms = data.frame(getSourceFarms())
        #print("var_sourceFarms")
        #print(class(var_sourceFarms))
        #print(var_sourceFarms)
        #var_farmDetails = suppressWarnings(tbl(pool,"farmList")) %>% data.frame() %>% inner_join(var_sourceFarms, by = "slap_mark") %>% 
         # collect() %>% select(name, postcode, cph, slap_mark, assurance_number, visit_on, quarters, comments)  %>% 
          #mutate(certBody = input$rbtn_Cert) %>% mutate(cph = "NA")
        #print(var_farmDetails)
       # } else {
        #var_farmDetails = wds_qvr_farms() %>%  select(name, postcode, cph, slap_mark, assurance_number, visit_on, quarters, comments) %>% mutate(cph = "NA") %>% mutate(certBody = input$rbtn_Cert)
        #var_farmDetails = wds_qvr2()[wds_qvr2()[,"name"] %in% input$farms_qvr & wds_qvr2()[,"quarters"] %in% input$quarters_qvr,c("name","postcode","cph", "slap_mark","assurance_number","visit_on","comments")]
        # clean up comments 
        #var_farmDetails[,"comments"] = gsub("\n",". ",var_farmDetails[,"comments"])
        #var_farmDetails[,"comments"] = gsub("\\.\\s+\\.",".",var_farmDetails[,"comments"])
        #var_farmDetails[,"comments"] = gsub("\\.\\.",".",var_farmDetails[,"comments"])
        #for (i in 1:nrow(var_farmDetails)) {var_farmDetails$comments[i]= paste(str_break(var_farmDetails$comments[i]),collapse="\n  ")}
        #var_farmDetails[,"comments"] = gsub("\n\\s+","\n  ",var_farmDetails[,"comments"])
        #var_farmDetails[var_farmDetails$comments =="","comments"]="no comments"
        #}
        # var_farmDetails = paste(var_farmDetails$name," ",var_farmDetails$postcode, ", slap mark - ",var_farmDetails$slap_mark, var_farmDetails$assurance_number, var_farmDetails$cph, var_farmDetails$quarters, "\n ",var_farmDetails$comments,"\n","\n",collapse="")
        #names(var_farmDetails)= c("name","postcode","cph", "slap mark","assurance number","quarter","comments")
        #var_farmDetails$cph= "NA"
        #var_farmDetails = data.frame(var_farmDetails,"certBody"=input$rbtn_Cert)
       #var_farmDetails$visit_on = getQuarters(var_farmDetails$visit_on)
      #data.frame(var_farmDetails, row.names = NULL)
      #}
      #  })
    
    #var_vetDetails = reactive({
        #print(12)
        #var_vetDetails = wds_qvr_farms()[,c("vet_name", "vet_practice", "vet_pvs_number", "vet_rwo_training_certificate","quarters")]
        #setnames(var_vetDetails,1:5,c("vet name", "vet practice", "pvs number", "rwo training","quarter"))
        #var_vetDetails
        #var_vet = input$investigating_veterinarian
        #if (var_vet == "Iain Mortimer BVSc., MRCVS."){
         # var_PVS = 153
        #} else if (var_vet == "Steve Youngs BVSc., CERTCHP, MRCVS"){
         # var_PVS = 13195
        #} else if (var_vet == "Peter Anderson B VET MED, MRCVS."){
        #  var_PVS = 13119
        #}
        #var_vetDetails = data.frame("vet name" = var_vet, "vet practice" = "Peddars Veterinary Services", "pvs number" = var_PVS , "rwo training" = input$chbx_rw)
        #var_vetDetails
    #})
    
   
    
     #var_stockDetails = reactive({
      #if (input$include_qvr == T) {
        #if (!is.null(getSourceFarms())) {
          #var_stockDetails = data.frame(getSourceFarms()) %>% 
            #mutate (quarter = factor(format(cut(as.Date(as.character(visit_on)),"quarters"),format = "%b %y"))) %>% 
            #select("breeding stock" = number_breeding, "nursery" = number_nursery_grower,"finishing 50 -" = number_finishers_lt_50kg, "finishing 50 +" = number_finishers_gte_50kg, "indoors/outdoors" = "indoors", "quarter" = quarters)
        #} else {
        #var_stockDetails = wds_qvr_farms()[,c("number_breeding", "number_nursery_grower", "number_finishers_lt_50kg", "number_finishers_gte_50kg", "indoors","quarters")]
        #names(var_stockDetails) =c("breeding stock", "nursery","finishing 50 -", "finishing 50 +","indoors","outdoors","quarter")
        #var_stockDetails = wds_qvr_farms() select([,c("number_breeding", "number_nursery_grower", "number_finishers_lt_50kg", "number_finishers_gte_50kg", "indoors", "outdoors","quarters")]
        #var_stockDetails = wds_qvr_farms() %>% select("breeding stock" = number_breeding, "nursery" = number_nursery_grower,"finishing 50 -" = number_finishers_lt_50kg, "finishing 50 +" = number_finishers_gte_50kg, indoors, outdoors,"quarter" = quarters)
        #}
        #var_stockDetails
      #}
    #})
    
    #var_farmerDec = reactive ({
      #if (input$include_qvr == T) {
      #if (!is.null(getSourceFarms())) {
       # var_farmerDec = getSourceFarms() %>%
          #mutate (quarters = factor(format(cut(as.Date(as.character(visit_on)),"quarters"),format = "%b %y"))) %>%
          #select("farmer name" = farmer_name, "quarter" = quarters) %>% data.frame(row.names = NULL) %>% 
          #mutate("aknowledged on line" = "True", "farm" = input$farms_qvr)
        #var_farmerDec
      #} else {
        #var_farmerDec = wds_qvr_farms() %>% select("farmer name" = farmer_name , "aknowledged on line" = farmer_declaration, "farm" = name, "quarter" = quarters) %>% data.frame(row.names = NULL)
        #var_farmerDec
      #}
      #}
    #})
    
    #var_vetDec_details = reactive({
      #if (input$include_qvr == T) {
      #validate(
        #need(nrow(wds_qvr_farms()) >= 0,"no qvr visit recorded 2")
      #)
        #var_vetDec_details = data.frame()
        #aa = c("I confirm that the pigs on these premises are under my care.", 
             # "I have completed this Red Tractor Pigs Veterinary Report on the basis of my knowledge of the unit and using information supplied by the producer or his representative. Having made due enquiries, I believe that the information is currently accurate.",
              #"I have reviewed and am satisfied with the provision and management of hospital pens on this farm", 
              #"The standard of management of supplementary rearing accommodation on this unit is appropriate (where applicable)",
              #"No evidence of unnecessary pain or distress was found.", 
              #"I confirm that I have seen the movement records and the medicine administration records, and on the evidence available, that these are being completed diligently by the farm staff and that they are up to date", 
              #"That where pigs or semen have been bought from non-assured sources, either from within the UK or from overseas, I have seen evidence of the derogation granted by the Certification Body. ",                
              #"Having reviewed the history, I recommend that the farm performs teeth reduction.", 
              #"Having reviewed the history, I recommend that the farm performs teeth reduction.", 
              #"Antibiotics prescribed for use on this unit are in accordance at all times with the Pig Veterinary TRUE SocietyÃ¢ÂÂs (PVS) Prescribing Principles for Antimicrobials, which reflect RUMA guidelines",
              #"The RW findings have been discussed and the VHP updated or amended if appropriate", 
              #"Number of pigs assessed for Real Welfare in the last quarter", 
              #"I recommend unconditional continuing scheme registration"
              #)
        #for (i in 1:length(aa)) {
         #   aa[i] = paste0(str_break(aa[i],89L),collapse="\n")
          #  aa[i] =paste0(aa[i],collapse="\n")}
        #var_vetDec_details = data.frame(aa, stringsAsFactors = F)
        #names(var_vetDec_details)[20:34] = aa
        #var_vetDec_details = var_vetDec_details[,-c(23,25,30,31)]
        #var_vetDec_details = var_vetDec_details %>% select(1:19,26,20:25,27:39) %>% select(1:21,23,22,24:39) %>% select(1:24,26,25,27:39) %>% select(1:26,30,27:29,31:39)
        #var_vetDec_details[var_vetDec_details$vet_declaration_12 == "","vet_declaration_12"]= "NA"
        #var_vetDec_details = melt(var_vetDec_details, id.vars = c("name","quarters"), measure.vars = 20:30)
        #var_vetDec_details$value[var_vetDec_details$value==2] = "NA"
        #var_vetDec_details$value[var_vetDec_details$value==1] = "TRUE"
        #var_vetDec_details$value[var_vetDec_details$value==0] = "FALSE"
        #names(var_vetDec_details) = c("farm","quarter","declaration"," ")
        #var_vetDec_details = var_vetDec_details[,c(3,4)]
        #var_vetDec_details = var_vetDec_details %>% mutate("result" = "TRUE")
        #var_vetDec_details[12,2] = getSourceFarms() %>% pull(real_welfare) %>% as.character()
        #if(getSourceFarms()[1,"type"] == "sow" ) {
          #var_vetDec_details[8:9,"result"] = "NA"
        #}
        #var_vetDec_details
      #}
      #})
    #var_vetDec_confirmation = reactive({
     # if (input$include_qvr == T) {
        #if (!is.null(getSourceFarms
        #var_vetDec_confirmation = wds_qvr_farms()
        #var_vetDec_confirmation[var_vetDec_confirmation[,"vet_declaration"] == 1,"vet_declaration"] = "TRUE"
        #var_vetDec_confirmation[,"continue_assured"] = factor(var_vetDec_confirmation[,"continue_assured"],levels = c(1,2,3), labels = c("unconditional continuing scheme registration","conditional continuing scheme registration because of the non-conformance(s)","suspension from the scheme"))
        #var_vetDetails = data.frame("vet name" = var_vet, "vet practice" = "Agrihealth Veterinary Services", "pvs number" = var_PVS , "rwo training" = input$chbx_rw)
        
        
        #var_vetDec_confirmation =
            #data.frame("vet" = "Iain Mortimer","practice" = "Agrihealth Veterinary Services","recommendation"= "continue_assured", "acknowledged on line" =   "TRUE","visit date" = getSourceFarms()[,"visit_on"], row.names = NULL)
            #data.frame("vet" = paste0(var_vetDetails() %>% pull(1) %>% as.character(),"\n", var_vetDetails() %>% pull(2) %>% as.character()," (", var_vetDetails() %>% pull(3) %>% as.character(), ")"),"recommendation"= "continue_assured", "acknowledged on line" =   "TRUE","visit date" = getSourceFarms()[,"visit_on"], row.names = NULL) 
            #data.frame("vet" = paste0(var_vetDetails() %>% pull(1) %>% as.character()),"recommendation"= "continue_assured", "acknowledged on line" =   "TRUE","visit date" = getSourceFarms()[,"visit_on"], row.names = NULL) 
        
          #print(var_vetDec_confirmation)
       # var_vetDec_confirmation
      #}
    #})

    #var_farms = reactive ({
        #wds_comments = unique(wds[wds$visits %in% input$surveillance,c("name","postcode", "slap_mark","date","comments")])
        #wds_comments[,"comments"] = gsub("\n",". ",wds_comments[,"comments"])
        #wds_comments[,"comments"] = gsub("\\.\\s+\\.",".",wds_comments[,"comments"])
        #wds_comments[,"comments"] = gsub("\\.\\.",".",wds_comments[,"comments"])
        #for (i in 1:length(wds_comments[,1])) {
            #wds_comments$comments[i]= paste(str_break(wds_comments$comments[i]),collapse="\n  ")
        #}
        #wds_comments[,"comments"] = gsub("\n\\s+","\n  ",wds_comments[,"comments"])
        #wds_comments[wds_comments$comments=="","comments"]="no comments"
        #var_farms = paste(wds_comments$name," ",wds_comments$postcode, ", slap mark - ",wds_comments$slap_mark, " on ", wds_comments$date)
        #var_farms
        #})

    #var_farms_table = reactive ({
        #var_table = wds %>% filter(visits %in% input$surveillance) %>% select("farm name" = name,"visit date" = date, "clinical sign" variable, text, farm_section, comments) %>% arrange(name,as.character(date),variable,text,farm_section)
        #names(var_table)=c("farm name","visit date","clinical sign","concern","section","commentS")
        #var_table
    #})

    #var_those = reactive({
      #if (input$include_qvr == T) {
      #var_those = t(data.frame(input$vet_VHP,input$farmer_VHP, row.names = NULL))
      #var_those
      #}
    #})
    
    
  #output$plot_PHS_source = renderPlot({
      ##req(credentials()$user_auth)
    #input$cbx_source
    #validate(
        #need (input$cbx_source == TRUE, "one doesn't = 2") )
      #prepareBatches_source <- function (var_farm) {
        #conn <- poolCheckout(pool)
        #mm = paste0("WHERE t2.approved = ",var_approved, " AND t2.mailed = ",var_mailed)
        #sql = paste0("SELECT t1.id, t2.name, t3.name AS 'source', t1.date, t1.pigs, t1.av_weight, t1.mortality 
                #FROM batch_peddars t1
                #JOIN farmList t2 on t1.farm_id = t2.farm_id
                #JOIN farmList t3 on t1.source_id = t3.farm_id
                #WHERE t3.name = '",var_farm,"'")
        #wds_batches = dbGetQuery(conn, sql)
        #poolReturn(conn)
        #wds_batches 
      #}
      #var_batches = prepareBatches_source(input$farms_qvr)
      #conn <- poolCheckout(pool)
      #sql = sprintf("SELECT t2.examination_id, t2.DateAssessed, t1.name, t2.normal, t2.EP0, t2.Country
                #FROM examinations t2
                #JOIN farmList t1 on t1.farm_id = t2.farm_id
                #WHERE t2.Country = 'UK'"
      #)
      #var_exams = dbGetQuery(conn, sql) %>% collect() 
      #poolReturn(conn)
      #farms_examined = left_join(var_batches, var_exams, by = "name") %>% filter(as.Date(DateAssessed) < (as.Date(date) + (32*7)), as.Date(DateAssessed) > (as.Date(date) + (16*7))) %>%
        #select(examination_id, name, DateAssessed)
      #wdsMonthTotals = suppressWarnings(tbl(pool, "BPHS_pig")) %>% 
        #group_by (examination_id, quarters) %>%
        #summarise(epLungs=sum(EP>0), plLungs=sum(PL>0), pcLungs=sum(PC>0), ppcLungs=sum(PPC>0), ppaLungs=sum(PPA>0), msLungs = sum(MS >0), viralLungs=sum(Viral>0), retainedLungs=sum(retained>0),ep10Lungs=sum(ep10>0),TotalEP=sum(EP),pigs_examined=n(),pl2lungs =  sum(PL>1), tails =  sum(Tail>0)) %>% 
        #mutate(ProportionEP = epLungs/(pigs_examined-retainedLungs),ProportionPL = plLungs/(pigs_examined-retainedLungs), ProportionAPP = (ppaLungs + ppcLungs)/(pigs_examined-retainedLungs), ProportionMS = msLungs/pigs_examined, ProportionEP10 = ep10Lungs/(pigs_examined-retainedLungs), ProportionPC = pcLungs/(pigs_examined-retainedLungs), ProportionViral = viralLungs/(pigs_examined-retainedLungs), retained = retainedLungs/pigs_examined, AvEP = TotalEP/(pigs_examined-retainedLungs), ProportionPL2 = pl2lungs/(pigs_examined-retainedLungs), tails = tails/pigs_examined, pigs = pigs_examined) %>%
        #select(examination_id, quarters, ProportionPL, ProportionEP, ProportionPC, ProportionEP10, ProportionAPP, retained, ProportionMS, ProportionViral, AvEP, ProportionPL2, pigs, tails) %>% 
        #collect() %>% 
        #inner_join(farms_examined, by = "examination_id") 
      #wds_plot_BPHS_date = wdsMonthTotals %>% ungroup() %>% select(name, DateAssessed, quarters,ProportionPL, ProportionEP, ProportionPC, ProportionEP10, ProportionAPP, retained, ProportionMS, ProportionViral, AvEP, ProportionPL2, tails)
      #fmt_dcimals <- function(decimals=0){
        #function(x) format(x,nsmall = decimals,scientific = FALSE)
      #}
      ####### Benchmark
      #if (input$include_BPHS_benchmark==TRUE) {
        # add group
        #if (length(input$diseases_BPHS) > 1) {
          #wds_plot_BPHS_mean = data.frame(wds_plot_BPHS_date, row.names = NULL)[,input$diseases_BPHS] %>% 
            #summarise_all(funs(mean(., na.rm = TRUE)))
          #wds_plot_BPHS_mean_melt = data.frame(melt(wds_plot_BPHS_mean, measure.vars = input$diseases_BPHS))
        #} else {
          #wds_plot_BPHS_mean = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS],na.rm = TRUE)
          #wds_plot_BPHS_mean_melt = data.frame("variable" = input$diseases_BPHS, value = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS]),na.rm = TRUE , row.names = NULL)
        #}
        
        # now have a pure molten dataframe variable diseases and values
        # convert variable to factor
        #wds_plot_BPHS_mean_melt$variable = droplevels(factor(wds_plot_BPHS_mean_melt$variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP","tails"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP","tails"), ordered = T))
        #wds_plot_BPHS_date = arrange(wds_plot_BPHS_date, DateAssessed)
        # add a grouping variable which is farm or group of farms imported 
        #wds_plot_BPHS_date = convertToGroup(wds_plot_BPHS_date, input$chbx_groupByQuarters)
        
        #validate(
        #need(sum(as.numeric(wds_plot_BPHS_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,input$diseases_BPHS)) > 0,"select a valid farm and quarter")
        #)
        # find max for each disease    
        #df_max = ungroup(wds_plot_BPHS_date) %>% 
          #filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS) %>% 
          #select(match(input$diseases_BPHS,names(wds_plot_BPHS_date))) %>% 
          #melt(measure.vars = input$diseases_BPHS) %>% 
          #group_by(variable) %>% 
          #summarise_all(funs(max(., na.rm = TRUE)))
        #names(df_max)[2] = "Max"
        #dat = ungroup(wds_plot_BPHS_date) %>% filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS) %>% 
          #group_by(group, quarters) %>% 
          #select(group, quarters, match(input$diseases_BPHS,names(wds_plot_BPHS_date))) %>%
          #summarise_all(funs(mean(., na.rm = TRUE))) %>% 
          # melt 
          #melt(id.vars = c("group","quarters")) %>%
          # add in maxwhich is also molten
          #left_join(df_max, by = "variable") %>%
          #mutate(variable = droplevels(factor(variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP", "tails"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP", "tails"), ordered = T))) %>%
          #mutate(group = factor(group)) %>%
          #mutate(quarters = droplevels(factor(quarters, levels = unique(wds_plot_BPHS_date$quarters), ordered = TRUE)))
        #dat$quarters = droplevels(factor(dat$quarters, levels = levels(wds_plot_BPHS_date$quarters), ordered = TRUE))
        #dat[is.na(dat)] = 0
  
        #dat.all = rbind(dat, cbind(expand.grid(group=levels(dat$group), quarters=levels(dat$quarters), variable=levels(dat$variable)), value=NA, Max = NA, row.names = NULL), make.row.names = FALSE)
        #dat.all = expand(dat,group,quarters,variable)
        #dat.all$group = factor(dat.all[,"group"], levels = unique(dat.all[,"group"]))
        #dat.all = dat
        #str_sub("Rsdrr,Andrsn \n 08Feb18", -7,-1)
        #convert_to_date = function (x) {
          #as.Date(str_sub(x, -7,-1), "%d%B%y")
        #}
        #wds_plot_BPHS_date = wdsMonthTotals %>% data.frame() %>% mutate(quarters = factor(quarters,levels = unique(quarters[order(as.character(DateAssessed))]), ordered = TRUE))
        #wds_plot_BPHS_melt_date = melt(wds_plot_BPHS_date, id.vars = c("name", "quarters","DateAssessed"))
        # add group 
        #if (length(input$diseases_BPHS) >1) {
          #wds_plot_BPHS_mean = data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS] %>% summarise_each(funs(mean(., na.rm = TRUE)))
          #wds_plot_BPHS_mean_melt = data.frame(melt(wds_plot_BPHS_mean))
        #} else {
          #wds_plot_BPHS_mean = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS],na.rm = TRUE)
          #wds_plot_BPHS_mean_melt = data.frame("variable" = input$diseases_BPHS, value = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS]),na.rm = TRUE)
        #}
        #wds_plot_BPHS_mean_melt$variable = droplevels(factor(wds_plot_BPHS_mean_melt$variable, levels = c("ProportionPL","ProportionPL2", "ProportionPC","ProportionAPP","retained","ProportionMS","ProportionViral", "ProportionEP", "ProportionEP10","AvEP","tails"), labels = c("pleurisy","severe pleurisy", "pericarditis", "APP", "retained", "LWS","Scared", "MP", "severe MP","Av MP", "tails"), ordered = TRUE))
        #wds_plot_BPHS_date = arrange(wds_plot_BPHS_date, DateAssessed)
        #wds_plot_BPHS_date = convertToGroup(wds_plot_BPHS_date, input$chbx_groupByQuarters)
        #if (length(input$diseases_BPHS) >1) {
          #df_max = melt(data.frame(wds_plot_BPHS_date)[wds_plot_BPHS_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,input$diseases_BPHS] %>% summarise_each(funs(max(., na.rm = TRUE))))
        #} else {
          #df_max = data.frame("variable" = input$diseases_BPHS, "value" = max(data.frame(wds_plot_BPHS_date)[wds_plot_BPHS_melt_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,input$diseases_BPHS],na.rm = TRUE))  
        #}
        #wds_plot_BPHS_mean_farm = wds_plot_BPHS_date[wds_plot_BPHS_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,] %>% 
          #group_by(group, quarters) %>%
          #summarise_each(funs(mean(., na.rm = TRUE))) %>%
          #ungroup()
        #wds_plot_BPHS_mean_farm = wds_plot_BPHS_mean_farm %>% arrange(desc(DateAssessed))
        #wds_plot_BPHS_mean_farm = wds_plot_BPHS_mean_farm[,c("group","quarters",input$diseases_BPHS)]
        #dat = melt(wds_plot_BPHS_mean_farm, id.vars = c("group","quarters")
        #names(df_max)[2] = "Max"
        #dat = merge(dat,df_max)
        #dat$variable = droplevels(factor(dat$variable, levels = c("ProportionPL","ProportionPL2", "ProportionPC","ProportionAPP","retained","ProportionMS","ProportionViral", "ProportionEP", "ProportionEP10","AvEP", "tails"), labels = c("pleurisy","severe pleurisy", "pericarditis", "APP", "retained", "LWS","Scared", "MP", "severe MP","Av MP", "tails"), ordered = TRUE))
        #dat = dat %>% mutate(group = factor(group), ordered = TRUE)
        #dat$group = factor(dat$group)
        #dat$quarters = droplevels(factor(dat$quarters, levels = levels(wds_plot_BPHS_date$quarters), ordered = TRUE))
        #dat.all = rbind(dat, cbind(expand.grid(group=levels(dat$group), quarters=levels(dat$quarters), variable=levels(dat$variable)), value=NA, Max = NA))
        #dat.all$group = factor(dat.all[,"group"], levels = unique(dat.all[,"group"]))
        #convert_to_date = function (x) {
          #as.Date(str_sub(x, -7,-1), "%d%B%y")
        #}
        #if ("AvEP" %in% input$diseases_BPHS) {
          #legend_position = ifelse(length(input$diseases_BPHS)<2,"right","none")
          #var_width = ifelse(length(unique(dat.all)) == 1,0.25,ifelse(length(unique(dat.all)) == 2,0.5,0.9))
          #ggAv = ggplot(dat.all[dat.all$variable == "Av MP",], aes(x=group, y= value, group = quarters, fill = quarters, ymax = 1.2 * value, width = var_width)) + 
            #geom_bar(stat="identity", position = "dodge",na.rm = TRUE) +
            #scale_colour_brewer(palette="Set1") + labs(x="",y="score\n", colour = "") +
            #facet_grid(variable~.,scales = "free_y") +
            #geom_hline(data=wds_plot_BPHS_mean_melt[wds_plot_BPHS_mean_melt$variable == "Av MP",],aes(yintercept=value),colour = "red") +
            #geom_text(data=dat.all[dat.all$variable == "Av MP",],aes(x=group,y=value,label=round(value,2)),vjust=-0.5, position = position_dodge(0.9),size=3,angle = 45) +
            #geom_rect(data = dat.all[dat.all$variable == "Av MP",], aes(xmin = as.numeric(group) - 0.5, xmax = as.numeric(group) + 0.5,
                                                                        #ymin = 0, ymax = 1.2 * Max), colour = "black", alpha = 0)
          
          #ggAv = ggAv + facet_grid(variable~.,scales = "free_y") +
            #theme_bw() + guides(Fill = FALSE) +
            #theme(strip.text.y = element_text(size = 13), strip.background = element_rect(fill = "light blue"),axis.text.x = element_text(angle = -30,hjust=0,vjust=1), legend.position = legend_position) + 
            #labs(title ="") +
            #guides(colour = (length(input$diseases_BPHS)) > 1) +
            #theme(plot.caption = element_text(face="italic", color="dark blue")) + 
            #scale_y_continuous(limits = c(0, NA), labels = fmt_dcimals(1))
        #}
        #wds_plot_BPHS_mean_melt = wds_plot_BPHS_mean_melt[wds_plot_BPHS_mean_melt$variable != "Av MP",]
        #wds_plot_BPHS_mean_melt$variable = droplevels(wds_plot_BPHS_mean_melt$variable)
        #dat.all = dat.all[dat.all$variable != "Av MP",]
        #dat.all$variable = droplevels(dat.all$variable)  
        #legend_position = ifelse(length(input$diseases_BPHS)<2,"right","none")
        #legend_position = ifelse((length(input$diseases_BPHS)+length(input$quarters_BPHS))<3,"right","top")
        #var_width = ifelse(length(unique(dat.all$group)) == 1,0.25,ifelse(length(unique(dat.all$group)) == 2,0.5,0.9))
          #ggZ = ggplot(dat.all, aes(x=group, y= value, group = quarters, fill = quarters, ymax = 1.2 * value, width = var_width)) + 
          #geom_bar(data = dat.all, stat="identity", position = "dodge",na.rm = TRUE) +
          #facet_grid(variable~.,scales = "free_y") +
          #geom_hline(data=wds_plot_BPHS_mean_melt,aes(yintercept=value),colour = "red") +
          #geom_text(data=dat.all,aes(x=group,y=value,label=percent(round(value,2))),vjust=-0.5, position = position_dodge(0.9),size=3,angle = 45) +
          #geom_rect(data = dat.all, aes(xmin = as.numeric(group) - 0.5, xmax = as.numeric(group) + 0.5,
                                        #ymin = 0, ymax = 1.2 * Max), colour = "black", alpha = 0)
        
        #ggZ = ggZ + scale_colour_brewer(palette="Set1") + labs(x="",y="", colour = "") +
          #theme_bw() +
          #theme(strip.text.y = element_text(size = 13), strip.background = element_rect(fill = "light blue"),axis.text.x = element_text(angle = -45,hjust=0), legend.position = legend_position) + 
          #labs(title ="Abattoir scores\n",subtitle = paste("Abattoir scores for quarter indicated, the horizontal red line represents the mean \nabattoir scores from ",format(input$population_BPHS[1], format = "%b %Y"),  " to ", format(input$population_BPHS[2], format = "%b %Y"))) +
          #theme(plot.subtitle = element_text(face="italic", color="dark blue"), plot.caption = element_text(face="italic", color="dark blue")) + 
          #scale_y_continuous(limits = c(0, NA),labels = percent) #+
        #if ("AvEP" %in% input$diseases_BPHS) {
          #bonus = ifelse(length(input$diseases_BPHS) <4,1,ifelse(length(input$diseases_BPHS) <7,2,3))
        #} else {
          #bonus = 0
        #}
        #var_total = 3*length(input$diseases_BPHS)+bonus
        #b = matrix(rep(1, var_total*10),ncol=10)
        #b[(var_total-bonus):var_total,] = 2
        #if ("AvEP" %in% input$diseases_BPHS) {
          #ggZ = ggZ + theme(axis.text.x=element_blank())
          #grid.arrange(ggZ, ggAv, ncol = 20, 
                       #layout_matrix = b)
        #} else {
          #print(ggZ)
        #}
      #} 
   # })

    
######## Add Event
  observeEvent(input$addEvent,{
    var_Table = generateFarmTable()
    var_farmID = var_Table[input$farm_table_rows_selected,"farm_id"]
    var_date = input$eventDate
    var_event = input$eventDescr
    wds_event= data.frame(var_farmID, var_date, var_event)
    names(wds_event) = c("farm_id", "date", "event")
    dbWriteTable(pool, name = 'farm_events', value = wds_event, overwrite = FALSE, append = TRUE, row.names = FALSE)
  },ignoreInit = TRUE)
  
######## events 
  observeEvent(input$addBN_Btn,{
    var_products = input$products_pharmacy
    var_ID = tbl(pool, "products") %>% filter(product == var_products) %>% pull(id)
    var_BN = input$addBN
    wds_BN = data.frame("product_id" = var_ID, "batch_number" = var_BN)
    dbWriteTable(pool, name = 'batchNumbers', value = wds_BN, overwrite = FALSE, append = TRUE, row.names = FALSE)
  },ignoreInit = TRUE)
  
  observeEvent(input$new_vet,{
  conn <- poolCheckout(pool)
  sql = paste0('UPDATE farmList set vet_id = "', input$vet_responsible,  '" WHERE name = "', input$farms_qvr, '"')
  dbSendQuery(conn, sql)
  poolReturn(conn)
  },ignoreInit = TRUE)
  
  
  
  observeEvent(input$addProduct_Btn,{
    var_type = input$sb_productType
    var_product = input$addProduct
    var_pack = input$addPack
    var_WD = input$addWD
    wds_product = data.frame("product" = var_product, "pack_size" = var_pack, "type" = var_type, "wd" = var_WD )
    dbWriteTable(pool, name = 'products', value = wds_product, overwrite = FALSE, append = TRUE, row.names = FALSE)
    updateSelectInput(session,"products_pharmacy", choices = c("",suppressWarnings(tbl(pool, "products")) %>% pull(product)))
    },ignoreInit = TRUE)
  
  observe({
    if(length(input$infeed_script) > 0) {
    var_product = suppressWarnings(tbl(pool, "inFeed")) %>% filter(product == local(input$infeed_script)) %>% pull(id)
    if(length(var_product) > 0) {
    var_scriptInclusion = suppressWarnings(tbl(pool, "scripts_peddars")) %>% filter(product_id == var_product) %>% pull(inclusion)
    updateNumericInput(session,"inclusion_script", value = var_scriptInclusion[length(var_scriptInclusion)])
    }}
    })
  
  observe({
    input$addScript
    if(length(input$infeed_script) > 0 & length(input$farms_script) > 0 & length(input$sb_feed) > 0) {
      var_product_id = suppressWarnings(tbl(pool, "inFeed")) %>% filter(product == local(input$infeed_script))  %>% pull(id)
      var_farm_id = suppressWarnings(tbl(pool, "farmList")) %>% filter(name == local(input$farms_script)) %>% pull(farm_id)
      var_feed_id = suppressWarnings(tbl(pool, "feedList")) %>% filter(feed == local(input$sb_feed)) %>% pull(id) 
      if(length(var_farm_id) > 0 & length(var_product_id) > 0 & length(var_feed_id) > 0) {
        var_disease = suppressWarnings(tbl(pool, "scripts_peddars")) %>% filter(farm_id == var_farm_id, product_id == var_product_id, feed_id == var_feed_id) %>% pull(disease)
        var_length = length(var_disease) - 1
        if (var_length > 0) {
        updateSelectInput(session, "disease_script", selected = var_disease[var_length])
        }
      }}
  })
  
  
  observe({
    if (length(input$product_prescription) > 0) {
      if (input$product_prescription != "") {
    input$product_prescription
    var_product = input$product_prescription
    var_productID = tbl(pool, "products") %>% filter(product == var_product) %>% pull(id)
    var_details = tbl(pool, "prescription_details") %>% data.frame() %>% filter(product_id == as.integer(var_productID))
    var_dosage = var_details %>% arrange(desc(prescriptionID)) %>% pull(dosage)
    var_instructions = var_details %>% arrange(desc(prescriptionID)) %>% pull(instructions)
    updateTextInput(session,"dosage_prescription", value = var_dosage[1])
    updateTextInput(session,"instructions_prescription", value = var_instructions[1])
      }
    }
  })
  
  
  observeEvent(input$deletePrescription,{
    if (length(input$prescription_table_rows_selected) > 0) {
      mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>% slice(as.integer(input$prescription_table_rows_selected)) %>% pull(id)
      conn <- poolCheckout(pool)
      dbSendQuery(conn, paste0("DELETE FROM prescriptions WHERE id = ", mm))
      poolReturn(conn)
 output$prescription_table = renderDT({
       mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>%
       datatable(mm, rownames = FALSE, selection = 'single', editable = TRUE, 
                 options = list(scrollY = FALSE,scrollX = FALSE,fillContainer = T,class = "display",searching = FALSE,paging = FALSE)) %>%
         formatStyle('name',  color = 'red', fontWeight = 'bold')
     })
    }
  })
  
  observeEvent(input$prescription_table2_cell_edit, {
    var_row <- input$prescription_table2_cell_edit$row
    var_clmn <- input$prescription_table2_cell_edit$col
    var_value <- input$prescription_table2_cell_edit$value
    var_row_prescription = input$prescription_table_rows_selected
    var_prescriptionID = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>% slice(var_row_prescription) %>% pull(id)
    var_name = c("product", "pack_size", "concentration", "quantity", "dosage", "wd", "instructions")[var_clmn +1]
    if (length(input$prescription_table_rows_selected) > 0) {
      var_prescriptionDetailID = tbl(pool, "prescription_details")  %>% filter(prescriptionID == var_prescriptionID) %>% data.frame() %>%
      slice(var_row) %>% pull(id)
    if (var_name %in% c("dosage","instructions","quantity")) {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE prescription_details set ", var_name," = '", var_value, "' WHERE id = ", var_prescriptionDetailID)
      dbSendQuery(conn, sql)
      poolReturn(conn)
    }
    }
  })
  
  
  
  
  observeEvent(input$prescription_table_cell_edit, {
    var_row <- input$prescription_table_cell_edit$row
    var_clmn <- input$prescription_table_cell_edit$col
    var_value <- input$prescription_table_cell_edit$value
    #var_row_prescription = input$prescription_table_rows_selected
    var_prescriptionID = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>% slice(var_row) %>% pull(id)
    var_name = tbl(pool, "prescriptions") %>% colnames() 
    var_name = var_name[var_clmn +1]
    if (var_clmn %in%  c(1:3, 5)) {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE prescriptions set ", var_name," = '", var_value, "' WHERE id = ", var_prescriptionID)
      dbSendQuery(conn, sql)
      poolReturn(conn)
  }
  })
  
  
  
  
  
  
  
  
  observeEvent(input$refreshPrescriptionTable,{
    output$prescription_table = renderDT({
      mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>%
      datatable(mm, rownames = FALSE, selection = 'single', editable = TRUE, 
                options = list(scrollY = FALSE,scrollX = FALSE,fillContainer = T,class = "display",searching = FALSE,paging = FALSE)) %>%
        formatStyle('name',  color = 'red', fontWeight = 'bold')
    })
    })
  
  
  observeEvent(input$retirePrescription,{
    if (length(input$prescription_table_rows_selected) > 0) {
      mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>% slice(as.integer(input$prescription_table_rows_selected)) %>% pull(id)
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE prescriptions set created = 1 WHERE id = ",mm)
      dbSendQuery(conn, sql)
      poolReturn(conn)
      output$prescription_table = renderDT({tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id))}, 
                                           rownames = FALSE, selection = 'single', editable = TRUE, 
                                           options = list(scrollY = FALSE,scrollX = FALSE,fillContainer = T,class = "display",searching = FALSE,paging = FALSE), caption = "prescription not sent")
      output$prescription_table3 = renderDT({
        mm = tbl(pool, "prescriptions") %>% filter(created == 1) %>% data.frame() %>% arrange(desc(id)) 
        datatable(mm,rownames = FALSE, selection = 'single', options = list(scrollY = FALSE, scrollX = TRUE, fillContainer = T, class = "display", 
                                                                            searching = TRUE,paging = FALSE, 
                                                                            initComplete = JS("function(settings, json) {",
                                                                                              "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")
        ), caption = htmltools::tags$caption("Prescription history", style="color:blue; font-weight: bold; font-size:150%")) %>%
          formatStyle('name',  color = 'red', fontWeight = 'bold')})
    }
  })
  
  
  
  
  observe({
    if(length(input$sb_feed) > 0) {
      var_feedID = suppressWarnings(tbl(pool, "feedList")) %>% filter(feed == local(input$sb_feed)) %>% pull(id)
      if(length(var_feedID) > 0) {
        var_scriptManufacturer = suppressWarnings(tbl(pool, "scripts_peddars")) %>% filter(feed_id == var_feedID) %>% pull(mill)
        updateSelectInput(session,"manufacturer_script", selected = var_scriptManufacturer[length(var_scriptManufacturer)])
      }}
  })
  
  #observeEvent(input$import_toSlaughter,{
    #inFile <- input$file1
    #if (!is.null(inFile)) {
      #wds_transfers = read.csv(inFile$datapath, stringsAsFactors = FALSE) %>% mutate(slap_mark = as.integer(gsub('[a-zA-Z]', '', slap_mark))) %>% 
        #data.frame() %>% mutate(date = as.Date(as.character(date),format = "%Y- %m- %d")) %>% 
        #group_by(date, slap_mark) %>% mutate("pigs" = sum(pigs, na.rm = T)) %>%
        #ungroup()
      #wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>%  filter(vet_code == "Peddars") %>% 
        #select(farm_id, slap_mark, client_number) %>% data.frame()
    #}
    #wds_toSlaughter = left_join(wds_toSlaughter, wds_farmList, by = c("slap_mark" = "client_number"), copy = T) %>% select(date, farm_id, pigs)
    #wds_killed = suppressWarnings(tbl(pool, "toSlaughter"))
    #wds_toAdd = wds_toSlaughter %>% anti_join(wds_killed, by = c(date, slap_mark, ))
    #wds_toUpdate = wds_toSlaughter %>% inner_join(wds_killed, by = c(date, slap_mark))
    #dbWriteTable(pool, name = 'toSlaughter', value = wds_toAdd, overwrite = F, append = T, row.names = FALSE)
  #},ignoreInit = TRUE)
  

  #observeEvent(input$import_transfers,{
   # inFile <- input$file1
    #if (!is.null(inFile)) {
    ## read in csv group by date and source and recipient, format date and remove false data
      #wds_transfers = read.csv(inFile$datapath, stringsAsFactors = FALSE) %>% filter(slap_mark_1 != "B", slap_mark_1 != "MISC", slap_mark_1 != "whit", slap_mark_2 != "MISC", slap_mark_2 != "whit", slap_mark_2 != "", slap_mark_1 != "") %>%
       # data.frame() %>%
       # filter(slap_mark_1 != slap_mark_2)
        #wds_transfers = wds_transfers %>% mutate(slap_mark_1 = ifelse(slap_mark_1 == "Whit", 999, slap_mark_1), slap_mark_2 = ifelse(slap_mark_2 == "Whit", 999,slap_mark_2)) %>%
         # mutate(slap_mark_2 = as.integer(gsub('[a-zA-Z]', '', slap_mark_2)), slap_mark_1 = as.integer(gsub('[a-zA-Z]', '', slap_mark_1)), pigs = as.numeric(pigs), av.weight = as.numeric(av.weight)) %>%
          #filter(slap_mark_1 != "", slap_mark_2  != "")
        #wds_transfers$date = as.Date(as.character(wds_transfers$date),format = "%Y- %m- %d")
      #wds_transfers = wds_transfers %>% group_by(slap_mark_2, slap_mark_1, date) 
    # account for funniness of Agrosoft and ensure blanks aren't counted
      #wds_transfers = wds_transfers %>% mutate(slap_mark_1 = ifelse(slap_mark_1 == 4023,402,slap_mark_1), slap_mark_2 = ifelse(slap_mark_2 == 4023,402,slap_mark_2))
     # wds_transfers = wds_transfers %>% summarise(pigs_tot = sum(pigs,na.rm = TRUE), av.weight = round(weighted.mean(av.weight, pigs, na.rm = TRUE), 2)) %>%
       # ungroup()
    ## bring in farm_ids
     # wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>%  filter(vet_code == "Peddars") %>% 
       # select(farm_id, client_number) %>% data.frame() 
    #join transers and farm list to bring in farm_ids for source
     # wds_transfers = left_join(wds_transfers,  wds_farmList, by = c("slap_mark_1" = "client_number"), copy = T)
    #farms on transfer list not on farmList wds_NAs
      #wds_NAs = wds_transfers %>% filter(is.na(farm_id)) %>% select ("source slap not in farm list" = slap_mark_1) %>% unique()
      #wds_transfers = wds_transfers  %>% select(date, farm_id, "pigs" = pigs_tot, slap_mark_2, "av_weight" = av.weight) %>%
      #rename("source_id"  =  farm_id)
    #now bring in farm_id for recipient
      #wds_transfers = wds_transfers %>% left_join(wds_farmList, by = c("slap_mark_2" = "client_number"), copy = T) 
      #wds_NAs_source = wds_transfers %>% filter(is.na(farm_id)) %>% select("recipient slap not in farm list" = slap_mark_2) %>% unique()
     # wds_transfers = wds_transfers %>% 
      #select(farm_id, date, source_id, pigs, av_weight) %>% filter(!is.na(farm_id) & !is.na(source_id)) %>% mutate(pigs = as.integer(pigs)) 
      #wds_batches_tot = suppressWarnings(tbl(pool, "batch_peddars")) %>% data.frame() %>% mutate(date = as.Date(as.character(date),format = "%Y- %m- %d")) 
      #wds_batches = wds_batches_tot %>% select(farm_id, date, source_id, id)
      #wds_not_transfers = wds_transfers %>% inner_join(wds_batches, by = c("farm_id", "date", "source_id"), copy = T)
      #wds_transfers = wds_transfers %>% anti_join(wds_batches, by = c("farm_id", "date", "source_id"), copy = T) %>% data.frame()
    ## add new transfers
      #dbWriteTable(pool, name = 'batch_peddars', value = wds_transfers, overwrite = F, append = T, row.names = FALSE)
    ## add comment to new transfers
      #if (nrow(wds_transfers)>0) {
       # aa = (wds_batches %>% pull(id) %>% max()) +1
        #bb = (wds_batches %>% pull(id) %>% max()) + nrow(wds_transfers)
        #wds_add = data.frame("batch_id" = aa:bb, "date" = today(), "comment" = "added from agrosoft")
      #dbWriteTable(pool, name = 'batch_comments', value = wds_add, overwrite = F, append = T, row.names = FALSE)
      #}
    ## Update transfers already there and resurrect 
      #wds_updated = wds_not_transfers %>% anti_join(wds_batches_tot, by = c("id", "pigs", "av_weight")) %>% unique()
      #sql = paste0('UPDATE batch_peddars set pigs = ', wds_updated$pigs,', deleted = 0, av_weight = ',wds_updated$av_weight,' WHERE id = ', wds_updated$id)
      #if (nrow(wds_updated)>0) {
        #for (i in 1:length(sql)) {
        #conn <- poolCheckout(pool)
        #dbSendQuery(conn, sql[i])
       # poolReturn(conn)
      #}
    ##  add comment for farms 
      #wds_updated = data.frame("batch_id" = wds_updated$id, "date" = today(), "comment" = "modified from agrosoft")
      #if (nrow(wds_updated)>0) {
      #dbWriteTable(pool, name = 'batch_comments', value = wds_updated, overwrite = F, append = T, row.names = FALSE)
     # }
     # }
    #output$NAfarms = renderDT({
     # wds_NAs
    #},caption = "transfers without a correct source farm client number (slap_mark_1)", rownames = FALSE)
    #output$NAsources = renderDT({
    #  wds_NAs_source
    #},caption = "transfers without a correct client number (slap_mark_2)", rownames = FALSE)
    #output$notTransfers = renderDT({
     # wds_not_transfers
    #},caption = "transfers not added", rownames = FALSE)
    #output$transfers = renderDT({
     # wds_transfers
   # },caption = "transfers added", rownames = FALSE)
    #output$transfers_ammended = renderDT({
      #wds_updated
    #},caption = "batches updated", rownames = FALSE)
   # }
  #},ignoreInit = TRUE)

  
###########  
  observeEvent(input$import_sams,{
    inFile <- input$file1
    if (!is.null(inFile)) {
      ## read in csv group by date and source and recipient, format date and remove false data
      num_rec = suppressWarnings(tbl(pool, "pharmacy")) %>% tally() %>% pull(n)
      mm = read.csv(inFile$datapath, stringsAsFactors = FALSE) %>% data.frame() %>% select(1:3)
      names(mm) = c("product","MA","stupid_name")
      #var_products = 
      #var_products = suppressWarnings(tbl(pool, "products")) %>% pull(product)
      for (i in 1:nrow(mm)) {
        # for each product on the csv import, nn product in csv import, mm product list
        nn = mm %>% slice(i)
        var_product = nn$product
        var_MA = nn$MA
        var_stupid = nn$stupid_name
        # is nn in csv list
        conn <- poolCheckout(pool)
        sql = paste0("UPDATE products SET MA = '", var_MA, "' , stupid_name = '", var_stupid, "' WHERE product = '",  var_product, "'")
        dbSendQuery(conn, sql)
        poolReturn(conn)
      }
    }
  }) 
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  ############
  observeEvent(input$import_beas,{
    inFile <- input$file1
    if (!is.null(inFile)) {
      shinyjs::hide("import_beas")
      ## read in csv group by date and source and recipient, format date and remove false data
      num_rec = suppressWarnings(tbl(pool, "pharmacy")) %>% tally() %>% pull(n)
      mm = read.csv(inFile$datapath, stringsAsFactors = FALSE) %>% data.frame() %>% select(1:4)
  names(mm) = c("product","quantity","date","farm")
  var_products = suppressWarnings(tbl(pool, "products")) %>% pull(product)
  for (i in 1:length(var_products)) {
    # for each product on the csv import, nn product in csv import, mm product list
    nn = var_products[i]
    #print(nn)
    # is nn in csv list
    var_grep = grepl(nn, mm$product)
    #print(var_grep)
    if (sum(var_grep) > 0) {
      var_matching = mm[grepl(nn, mm$product),]
      #print(var_matching)
      for (k in 1:nrow(var_matching)) {
        var_productID = suppressWarnings(tbl(pool, "products")) %>% select(product, id) %>% filter(product == nn) %>% pull(id)
        var_farm = var_matching %>% slice(k) %>% pull(farm)
        var_farmID = suppressWarnings(tbl(pool, "farmList")) %>% select(name, farm_id) %>% data.frame() %>% filter(name == var_farm) %>% pull(farm_id)
        var_qty = var_matching %>% slice(k) %>% pull(quantity)
        #print(var_farmID)
        if(length(var_farmID) == 0) {
          next
        }
        var_BN = var_matching %>% slice(k) %>% pull(product) 
        var_BN = str_replace(var_BN,paste0(nn, " "),"")
        var_date = var_matching %>% slice(k) %>% pull(date)
        df = data.frame("date"= var_date, "from" = "Pharmacy","farm_id" = var_farmID,"product_id" = var_productID, batch_number = var_BN, "quantity" = var_qty,"user" = "bea@peddarspigs.co.uk")
        dbWriteTable(pool, name = 'pharmacy', value = df, overwrite = FALSE, append = TRUE, row.names = FALSE)
      }
    }
  }
  #refresh pharmacy table
  output$pharmacy_byFarm2 = DT::renderDT({
    
    var_farmID = getFarmID(input$farms_qvr)
    var_dateA =  input$ARP_date_range[2]
    var_dateB =  input$ARP_date_range[1]
    var_pharmacy_byFarm =suppressWarnings(tbl(pool, "pharmacy"))  %>% filter(farm_id == var_farmID) %>% 
      filter(date<var_dateA & date>var_dateB) %>%
      select(product_id, quantity, disease) %>% 
      left_join(suppressWarnings(tbl(pool, "products")) %>% select(id, product), by = c("product_id" = "id")) %>%
      select(-product_id) %>%
      data.frame() %>%
      #mutate(product = paste(product, batch_number, sep = " ")) %>% 
      #select(date, quantity, product, farm_id, CIA, expiry) %>% 
      group_by(product,disease) %>% summarise("total"=sum(quantity))
    var_forcyl = var_pharmacy_byFarm %>% filter(product == "Forcyl") %>% data.frame()
    var_forcyl_bottles = var_forcyl %>% pull(total)
    var_forcyl_disease = paste(var_forcyl %>% pull(disease), collapse = " and")
    #print(head(var_pharmacy_byFarm))
    var_pharmacy_byFarm
  }, caption = 'Medication dispensed', escape = FALSE, selection = 'single', options = list(scrollY = "400",
                                                                                            scrollX = TRUE,
                                                                                            fillContainer = T,
                                                                                            class = "display",
                                                                                            paging = FALSE,
                                                                                            initComplete = JS("function(settings, json) {",
                                                                                                              "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                            )), rownames = FALSE)
  
  
  
  
  
  output$records_sent_pharmacy <- renderText({ 
    paste0("You have sent ",suppressWarnings(tbl(pool, "pharmacy")) %>% tally() %>% pull(n) - num_rec," records")
  })
    }
  },ignoreInit = TRUE)
  
  observe({
    if (length(input$in_or_out) != 0) {
    if (isolate(input$in_or_out) == "pigs_out") {
      updateNumericInput(session,"source_pigs", label = "pigs sold")
      updateNumericInput(session,"source_wieght", label = "average weight sold")
      updateAirDateInput(session,"dateIn",label = "date sold")
      shinyjs::hide("farms_fieldsman")
      shinyjs::hide("farms_source2")
    } else if (isolate(input$in_or_out) == "pigs_in") {
      updateNumericInput(session,"source_pigs", label = "number of pigs delivered")
      updateNumericInput(session,"source_wieght", label = "average weight")
      updateAirDateInput(session,"dateIn",label = "date delivered")
      shinyjs::show("farms_fieldsman")
      shinyjs::show("farms_source2")
    } else if  (isolate(input$in_or_out) == "pigs_inout") {
      updateNumericInput(session,"source_pigs", label = "number of pigs delivered")
      updateNumericInput(session,"source_wieght", label = "average weight")
      updateAirDateInput(session,"dateIn",label = "date delivered")
      shinyjs::show("farms_fieldsman")
      shinyjs::hide("farms_source2")
    }
    }
  })
  
  
  #observeEvent(input$import_salmonella,{
    ##req(credentials()$user_auth)
    #inFile <- input$file1
    #if (!is.null(inFile)) {
    #wds_salmonella_new = read.csv(inFile$datapath, stringsAsFactors = FALSE)
    #wds_salmonella = drop_read_csv("csvs4VHPs/wds_salmonella2.csv", stringsAsFactors = FALSE)
    #print(head(wds_salmonella_new))
    #wds_salmonella = prepareSalmonella()  %>% data.frame() %>% collect()
    #var_totSal = suppressWarnings(tbl(pool, "salmonella")) #%>% tally() %>% collect()
    #var_totSal = var_totSal %>% collect() %>% tally() %>% pull(n)
    #var_newSal = nrow(wds_salmonella_new)
    #wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>%  filter(vet_code == "Peddars")  %>% 
      #select(slap_mark, name) %>%
      #collect()
    #wds_salmonella$date = as.Date(wds_salmonella$date, format = "%Y-%m-%d")
    #minYear = min(year(wds_salmonella$date))
    #wds_salmonella$Herdowner = substr(as.character(wds_salmonella$Herdowner),1,20)
    #wds_salmonella$months = (year(wds_salmonella$date)-minYear)*12 + month(wds_salmonella$date)
    #wds_salmonella_new = anti_join(wds_salmonella_new, wds_salmonella, by = c("slap_mark", "date")) %>% filter(slap_mark %in% (wds_farmList %>% pull(slap_mark)))
    #if (nrow(wds_salmonella_new) > 0) {
    #print(head(wds_salmonella_new))
    #wds_salmonella_new = wds_salmonella_new %>% mutate(date = as.Date(date, format = "%Y- %m- %d")) %>%
      #left_join(select(wds_farmList, slap_mark, name), by = "slap_mark") %>%
      #mutate(month = cut(date,"month")) %>%
      #mutate(month = factor(format(as.Date(month),format = "%b-%y"))) %>% 
      #mutate(quarter = as.factor(format(as.Date(cut(date,"quarter")),format = "%b-%y"))) %>%
      #mutate(months = as.numeric((year(date)-2010)*12 + as.numeric(month(date))))
    #left_join(select(wds_salmonella, slap_mark, date, name), by = c("slap_mark","date"), copy = T) 
      #wds_salmonella_new = left_join(wds_salmonella_new,unique(wds_salmonella[,c(1,2)]))
    #if (nrow(wds_salmonella_new) > 0) {}
    #wds_salmonella = filter(wds_salmonella, !is.na(salmonella)) %>% mutate(maxMonths = 0,maxMonths_but1 = 0)
    #for(i in 1:(select(wds_salmonella,slap_mark) %>% distinct() %>% nrow())) {
      #current_slap_mark = (select(wds_salmonella,slap_mark) %>% distinct())[i,1]
      #current_max = (filter(wds_salmonella,slap_mark == current_slap_mark) %>% summarise(max(months, na.rm = TRUE)))[1,1]
      #current_salmonella = (filter(wds_salmonella, slap_mark == current_slap_mark, months == current_max))[1,"salmonella"]
      #current_max_but1 = (filter(wds_salmonella,slap_mark == current_slap_mark, months != current_max) %>% summarise(max(months, na.rm = TRUE)))[1,1]
      #current_salmonella_but1 = (filter(wds_salmonella, slap_mark == current_slap_mark, months == current_max_but1))[1,"salmonella"]
      #wds_salmonella = wds_salmonella %>% filter select(slap_mark)
      #wds_salmonella = mutate(wds_salmonella, maxMonths = (ifelse(slap_mark == current_slap_mark,current_salmonella,maxMonths))) %>%
        #mutate(maxMonths_but1 = ifelse(slap_mark == current_slap_mark,current_salmonella_but1,maxMonths_but1))
      #}
      #wds_salmonella = wds_salmonella %>% select(slap_mark, maxMonths, maxMonths_but1) %>% distinct() %>% na.omit()
      #wds_newfarms = wds_salmonella_new %>% select(slap_mark,date) %>% anti_join(wds_salmonella, by = "slap_mark") 
      #wds_newfarms = wds_salmonella_new %>% left_join(select(wds_farmList, slap_mark,name), copy = T)
      
      #wds_salmonella_new = wds_salmonella_new %>% left_join(wds_salmonella, by = "slap_mark")  %>% mutate(salmonella =(salmonella - 0.2*maxMonths - 0.2*maxMonths_but1)/0.6)
      #wds_salmonella_new = select(wds_salmonella_new, slap_mark, Herdowner = name, date, salmonella, month, quarter, months )
      #arbitrary.numbers <- 0:12/12
      #numbers <- wds_salmonella_new$salmonella
      #numbers2=ifelse(numbers < 0, 0, numbers)
      #numbers2=ifelse(numbers2 >= 1, 0.9999, numbers2)
      #wds_salmonella_new$salmonella = ifelse(numbers2-arbitrary.numbers[findInterval(numbers2,arbitrary.numbers)]<arbitrary.numbers[findInterval(numbers2,arbitrary.numbers)+1]-numbers2,arbitrary.numbers[findInterval(numbers2,arbitrary.numbers)],arbitrary.numbers[findInterval(numbers2,arbitrary.numbers)+1])
      #if (nrow(wds_salmonella_new[is.na(wds_salmonella_new$Herdowner),])>0) {
        #wds_salmonella_new = rbind(wds_salmonella_new,wds_salmonella_reallyNew, make.row.names = FALSE)
      #}
      #dbDisconnect(con)
      #write.csv(rbind(wds_salmonella,wds_salmonella_new),"wds_salmonella2.csv",row.names = FALSE)
      #drop_upload('wds_salmonella2.csv',dest = "csvs4VHPs",dtoken = readRDS("droptoken.rds") )
      #if (nrow(wds_newfarms) >0) {
      #dbWriteTable(pool, name = 'new_farms_salmonella', value = wds_newfarms, overwrite = TRUE, append = FALSE, row.names = FALSE)
      #}
      #dbWriteTable(pool, name = 'salmonella', value = wds_salmonella_new, overwrite = FALSE, append = TRUE, row.names = FALSE)
      #}
    #}
      #var_toAddSal = nrow(wds_salmonella_new)
      #var_nowSal = suppressWarnings(tbl(pool, "salmonella")) %>% collect() %>% tally() %>% pull(n)
      #output$records_sent_sal <- renderText({ 
        #paste0("You have sent ",var_toAddSal," records")
      #}) 
      #output$records_added_sal <- renderText({ 
        #paste0("You have added ",var_nowSal - var_totSal," records")
      #})
      #output$salmonella_tally = DT::renderDT({
        #if (whatFile() == "salmonella") {
          #mm = tbl(pool,"salmonella") %>% select(months,month) %>% group_by(months,month) %>% tally() %>% data.frame() %>% filter(months > (max(months) - 7)) %>% arrange(desc(months)) %>% select(month, "farms" = n)
        #}
      #}, rownames = FALSE, options = list(dom = 't', initComplete = JS(
        #"function(settings, json) {",
        #"$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});",
        #"}")
      #), caption = "Summary last 12 months")
    #}
      #output$quarters_salmonella = renderUI({
        #wds_salmonella = prepareSalmonella() %>% pull(quarter) %>% unique()
        #selectInput("quarters_salmonella","quarters salmonella",choices= wds_salmonella, multiple=TRUE)
      #})
      #},ignoreInit = TRUE)
  
  observeEvent(input$import_any,{
    inFile <- input$file1
    if (!is.null(inFile)) {
      if (!is.null(input$txt_table_name)) {
        if (input$write_or_append ==T) {
          var_table_name =  input$txt_table_name 
          wds_old = suppressWarnings(tbl(pool, var_table_name)) %>% select(1,2) %>% collect()
          wds_toBeAdded = read.csv(inFile$datapath, stringsAsFactors = FALSE)
          wds_toBeAdded = wds_toBeAdded %>% anti_join(wds_old)
          dbWriteTable(pool, name = var_table_name, value = wds_toBeAdded, overwrite = F, append = T, row.names = FALSE)
          } else {
            var_table_name =  input$txt_table_name 
            #wds_old = suppressWarnings(tbl(pool, var_table_name)) %>% select(1,2) %>% collect()
            wds_toBeAdded = read.csv(inFile$datapath, stringsAsFactors = FALSE)
            #wds_toBeAdded = wds_toBeAdded %>% anti_join(wds_old)
            dbWriteTable(pool, name = var_table_name, value = wds_toBeAdded, overwrite = T, append = F, row.names = FALSE)
          }
      }
    }
  },ignoreInit = TRUE)

  #fnct_batchTable <- function () {
    #var_multiple = input$multiple_batches
    #mm = prepareBatches(input$farms_qvr, input$chbx_includeDeleted) %>% data.frame()
    #names(mm) = c("Batch","Farm", "Source Farm", "arrival", "no. pigs", "average weight","mortality" )
    #return(mm)
  #} 
  
  #observeEvent(input$deleteBatch) {
    #last_clicked
  #}
  
  observeEvent(input$addBatch,{
    # add pigs to pigs_out when they are sold
    var_date = input$dateIn
    var_pigNos = input$source_pigs
    var_avWeight = input$source_weight
    #var_name = input$
    #print(var_row)
    ###### pigs in
    ######## pigs out and in
     #if (isolate(input$in_or_out) == "pigs_inout") {
       #var_row = isolate(input$field_report_row_last_clicked)
       #if (!is.null(isolate(input$field_report_row_last_clicked))) {
         #wds_field_report = reactive(createFieldReport(input$fieldsman, input$chbx_includeDeleted2, FALSE))
         #wds_field_report %>% slice(var_row)
         # batch id
         #var_id = wds_field_report %>% pull(id)
         #var_date_in = wds_field_report %>% pull(date)
         #var_date_out = wds_field_report %>% pull(date)
         #var_weight_in = wds_field_report %>% pull(av_weight)
         #var_weight_out = wds_field_report %>% pull(av_weight)
         #source_id = 
       #}
       #wds_batch = data.frame("batch_id" = var_id, "date" = var_date, "pigs" = var_pigNos, "av_weight" = var_avWeight/0.746) # anti_joi
       ################
       #dbWriteTable(pool, name = 'pigs_out', value = wds_batch, overwrite = FALSE, append = TRUE, row.names = FALSE)     
     #}
      #### pigs out
    if (isolate(input$in_or_out) == "pigs_out"||isolate(input$in_or_out) == "pigs_inout") {
      # find batch and group id
      
      #start.time <- Sys.time()
      
        var_row = isolate(input$field_report_row_last_clicked)
        if (!is.null(isolate(input$field_report_row_last_clicked))) {
        #wds_field_report_reactive = reactive(createFieldReport(input$fieldsman, isolate(input$chbx_includeDeleted2), FALSE)) 
        wds_field_report = var_batches_reactive() %>% slice(var_row)
        # batch id
        var_id = wds_field_report %>% pull(id)
        var_date_in = wds_field_report %>% pull(date)
        var_weight_in = wds_field_report %>% pull(av_weight)
        var_source = wds_field_report %>% pull(name)
        #var_pigs_in = wds_field_report %>% pull(pigs)
        # var_group_id
        var_group_id = tbl(pool, "grouping") %>% filter(batch_id == var_id) %>% pull(group_id)
        # batch grouped
        if (length(var_group_id) > 0) {
          var_batch_ids = tbl(pool, "grouping") %>% filter(group_id == var_group_id) %>% 
            inner_join(select(tbl(pool,"batch_peddars"), id, deleted), by = c("batch_id" = "id")) %>% 
            filter(deleted == 0) %>% pull(batch_id)
        } else {
          var_batch_ids = var_id
        }
        df_pigs_out = tbl(pool, "pigs_out") %>% 
          filter(batch_id %in% var_batch_ids) %>% group_by(batch_id) %>% 
          summarise("pigs_out" = sum(pigs)) %>% 
          select("id" = batch_id, pigs_out)
        #print(df_pigs_out)
        #df_pigs_out = df_pigs_out %>% mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out))
        #print(df_pigs_out)
        #num_pigs = wds_field_report %>% filter(id %in% var_batch_ids) %>% left_join(df_pigs_out) %>% mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out)) %>% arrange(desc(id)) %>% mutate(pigs = pigs - missing - pigs_out) %>% pull(pigs) 
        num_pigs_reactive = reactive(tbl(pool, "batch_peddars") %>% 
                                       filter(id %in% var_batch_ids) %>% 
                                       left_join(df_pigs_out) %>% 
                                       mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out)) %>% 
                                       mutate(pigs = pigs - mortality - transfers - pigs_out) %>% 
                                       select(id, pigs)) 
        #num_pigs = num_pigs_reactive()
        #num_pigs_sold = tbl(pool, "batch_peddars") %>% filter(id %in% var_batch_ids) %>% arrange(desc(id)) %>% pull(pigs_sold)
        var_pigs = num_pigs_reactive() %>% pull(pigs)
        tot_pigs = var_pigs %>% sum()
        var_num_id = num_pigs_reactive() %>% pull(id)
        n2 = length(var_num_id)
        #print(n2)
        #if (n2 != 0){
        var_pigs_left = tot_pigs - var_pigNos
        var_remainder = 0
        if (n2 > 1) {
        for (i in 1:n2) {
          nn = (var_pigNos* var_pigs[i]/tot_pigs) + var_remainder
          if (i == n2) {
            mm = round(nn + var_remainder)
          } else {
            mm = trunc(nn + var_remainder)
          }
          var_remainder = nn - mm + 0.0001
          if(isolate(input$in_or_out) == "pigs_out" ) {
          wds_batch = data.frame("batch_id" = var_num_id[i], "date" = var_date, "pigs" = mm, "av_weight" = var_avWeight/0.746)
          } else if (isolate(input$in_or_out) == "pigs_inout" ) {
            wds_batch = data.frame("batch_id" = var_num_id[i], "date" = var_date, "pigs" = mm, "av_weight" = var_avWeight)
            }
          dbWriteTable(pool, name = 'pigs_out', value = wds_batch, overwrite = FALSE, append = TRUE, row.names = FALSE)
        }
        } else {
          if(isolate(input$in_or_out) == "pigs_out" ) {
            wds_batch = data.frame("batch_id" = var_id, "date" = var_date, "pigs" = var_pigNos, "av_weight" = var_avWeight/0.746)
          } else if (isolate(input$in_or_out) == "pigs_inout" ) {
            wds_batch = data.frame("batch_id" = var_id, "date" = var_date, "pigs" = var_pigNos, "av_weight" = var_avWeight)
          }
        #wds_batch = data.frame("batch_id" = var_id, "date" = var_date, "pigs" = var_pigNos, "av_weight" = var_avWeight/0.746) # anti_joi
        ################
        dbWriteTable(pool, name = 'pigs_out', value = wds_batch, overwrite = FALSE, append = TRUE, row.names = FALSE)
        }
        #end.time <- Sys.time()
        #time.taken <- round(end.time - start.time,2)
        #print(time.taken)
        var_message = paste0("added ", n2, " lots of pigs sold, batches ",paste(var_batch_ids, collapse = ", "))
        var_ADG = (var_avWeight - var_weight_in)/as.numeric(as.Date(var_date) - as.Date(var_date_in))
        if (var_ADG > 1.3 || var_ADG < 0.5 || var_pigs_left < 0) {
          var_colour = "red"
          var_addon = ", please check batch is right"
        } else {
          var_colour = "green"
          var_addon = ""
        }
        var_message = paste0("added ", n2, " lots of pigs sold, batches ",paste(var_batch_ids, collapse = ", ")," with ADG about ", round(var_ADG,3), " and approximately ", var_pigs_left, " pigs left on farm", var_addon)
        show_alert(
          title = "Attention",
          text = var_message,
          type = NULL,
          btn_labels = "Ok",
          btn_colors = var_colour,
          html = FALSE,
          closeOnClickOutside = TRUE,
          showCloseButton = FALSE,
          width = NULL,
          session = shiny::getDefaultReactiveDomain()
        )
      }
    }
    ###### pigs in
    if (isolate(input$in_or_out) == "pigs_in"||isolate(input$in_or_out) == "pigs_inout") {
      #wds_already = suppressWarnings(tbl(pool, "batch_peddars")) %>% 
      #select(farm_id, date, source_id) %>% data.frame %>% 
      #mutate(date = as.Date(date))
      if (isolate(input$in_or_out) == "pigs_in") {
        var_source = input$farms_source2
      }
      var_farmID = suppressWarnings(tbl(pool, "farmList")) %>% 
        filter(vet_code == "Peddars") %>% 
        filter(name == local(input$farms_fieldsman)) %>% 
        pull(farm_id)
      var_sourceID = suppressWarnings(tbl(pool, "farmList")) %>% 
        filter(vet_code == "Peddars") %>% filter(name == var_source) %>% 
        pull(farm_id)
      wds_batch = data.frame("farm_id" = var_farmID, "date" = var_date, "source_id" = var_sourceID,"pigs" = var_pigNos, "av_weight" = var_avWeight) #%>% 
      #anti_join(wds_already, by =c("farm_id","date","source_id"))
      var_message = paste0(var_farmID," ",var_date," ", var_sourceID," ")
      dbWriteTable(pool, name = 'batch_peddars', value = wds_batch, overwrite = FALSE, append = TRUE, row.names = FALSE)
    }
    dt1_search <- reactive({
      input$field_report_state$search$search
    })
    rv$result = var_message
    if (isolate(input$in_or_out) != "pigs_out") {
      var_name = input$farms_fieldsman
    } else {
      var_name = var_source
    }
    if (dt1_search() != "") {
      updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
    } else {
      updateSearch(proxyFieldReport, keywords = list(global = var_name)) 
      }
   },ignoreInit = TRUE)
  
  #output$add_mortality = renderUI({
    #validate(
      #need(!is.null(input$batch_table_rows_selected[length(input$batch_table_rows_selected)]), "please select batch")
    #)
    #var_mortality = prepareBatches(input$farms_qvr, input$chbx_includeDeleted) %>% slice(input$batch_table_rows_selected) %>% pull(mortality)
    #var_mortality = sum(var_mortality)
    #numericInput("add_mortality", "mortality",var_mortality)
    #})

    #if (input$add_mortality >= 0) {
      #input$batch_table_rows_selected
      #n = length(input$batch_table_rows_selected)
      #s = trunc(x/n)
      #n2 = var_mortality - trunc(var_mortality/n) * n
      #if (n2 != 0){
      #for (i in 1:n2) {
        #conn <- poolCheckout(pool)
        #sql = paste0('UPDATE batch_peddars set mortality = ', trunc(var_mortality/n) +1 , ' WHERE id = ', var_batchID[i])
        #dbSendQuery(conn, sql)
        #poolReturn(conn)
      #}
      #}
      #for (i in (n2+1):n) {
        #conn <- poolCheckout(pool)
        #sql = paste0('UPDATE batch_peddars set mortality = ', trunc(var_mortality/n), ' WHERE id = ', var_batchID[i])
        #dbSendQuery(conn, sql)
        #poolReturn(conn)
      #}
      #output$batch_table = DT::renderDT({
        #mm = prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted))  %>% data.frame()
        #names(mm) = c("Batch","Farm", "Source Farm", "arrival", "no. pigs", "average weight", "mortality")
        #mm
      #}, caption = 'Batches', escape = FALSE, selection = list(mode = "multiple", selected = NULL,target = "row"), options = list(scrollY = "200",
                                                                                   #scrollX = TRUE,
                                                                                   #fillContainer = T,
                                                                                   #class = "display",
                                                                                   #paging = FALSE,
                                                                                   #initComplete = JS("function(settings, json) {",
                                                                                                     #"$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                   #)), rownames = FALSE)
    #}
  
  observeEvent(input$addPharmacy,{
    var_farm = input$farms_pharmacy
    var_from = input$from_pharmacy
    var_products = input$products_pharmacy
    var_Qty = input$dispQty
    # Launch sweet alert confirmation
      ask_confirmation(
        inputId = "myconfirmation",
        text = tags$span(
          tags$h3("Please read",
                  style = "color: steelblue;"),
          tags$br(),
          paste0("Are you sure you want to take ",input$dispQty," of ",var_products," from "), tags$h3(var_from, style = "color: red;"), " to ", tags$h3(var_farm, style = "color: LimeGreen;"),
          tags$br(), 
          icon("thumbs-up")
        ),
        html = TRUE
        )
      shinyjs::show("addPharmacy")
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  observeEvent (input$myconfirmation,{
    var_date = input$dispDate
    var_farmID = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name == local(input$farms_pharmacy)) %>% pull(farm_id)
    var_from = input$from_pharmacy
    var_products = input$products_pharmacy
    var_product_id = suppressWarnings(tbl(pool, "products")) %>% filter(product == var_products) %>% pull(id)
    var_BN  = input$BN_pharmacy
    var_Qty = input$dispQty
    var_user = reactiveValuesToList(res_auth)$user #input$user_pharmacy
    var_disease = input$disease_pharmacy
    wds_pharmacy = data.frame("date" = var_date,"from" = var_from, "farm_id" = var_farmID, "product_id" = var_product_id,"batch_number"= var_BN,"quantity"= var_Qty, "user" = var_user, "disease" = var_disease) 
    if (var_BN != "" & isTRUE(input$myconfirmation)) {
    dbWriteTable(pool, name = 'pharmacy', value = wds_pharmacy, overwrite = FALSE, append = TRUE, row.names = FALSE)
    # refresh pharmacy table
    }
    rv$result_pharmacy = paste(wds_pharmacy,collapse = ",")
  },ignoreInit = TRUE)
    
  observeEvent(input$batch_table_cell_edit, {
    row <- input$batch_table_cell_edit$row
    clmn <- input$batch_table_cell_edit$col
    value <- input$batch_table_cell_edit$value
    var_batches = prepareBatches(isolate(input$farms_qvr), isolate(input$chbx_includeDeleted))  %>% data.frame()
    var_id <- var_batches[row,1]
    var_column = names(var_batches)[clmn]
    if (var_column == "deleted") {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE batch_peddars set ", var_column, " = ", value, " WHERE id = ", var_id)
      dbSendQuery(conn, sql)
      poolReturn(conn)
    }
  })
  
  observeEvent(input$pharmacy_table_cell_edit, {
    row <- input$pharmacy_table_cell_edit$row
    clmn <- input$pharmacy_table_cell_edit$col
    value <- input$pharmacy_table_cell_edit$value
    var_farm = input$farms_pharmacy
    if (var_farm != "") {
      wds_phar = preparePharmacy7() %>% filter(name == var_farm) %>% arrange(desc(id)) %>% select(-product_id) %>% data.frame()
    } else {
      wds_phar =preparePharmacy7() %>% arrange(desc(id)) %>% select(-product_id) %>% data.frame()
    } 
    var_id <- wds_phar[row,1]
    var_column = names(wds_phar)[clmn+1]
    if (names(wds_phar)[clmn+1] == "from") {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE pharmacy set `", var_column, "` = '", value, "' WHERE id = ", var_id)
      dbSendQuery(conn, sql)
      poolReturn(conn)
    } else if (names(wds_phar)[clmn+1] == "name") {
      value = getFarmID(value)
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE pharmacy set farm_id = '", value, "' WHERE id = ", var_id)
      dbSendQuery(conn, sql)
      poolReturn(conn)
    }
  })
  
  output$script_tobeSubmitted = renderText({ 
    var_date = input$date_script
    var_farmName = input$farms_script
    var_feedName = input$sb_feed
    var_productName = input$infeed_script
    var_Qty = input$feedQty_script
    var_refID = input$ref_id_script
    var_instructions = input$instructions_script
    var_manufacturer = input$manufacturer_script
    var_inclusion = input$inclusion_script
    var_pigNumbers = input$pigNumbers_script
    if (var_refID == 0) {
      if (input$two_POMs == T ) {
        var_scriptDescription = paste0("A new script containing  the first of 2 POMs will be created for ", var_Qty, " tonnes of ", var_feedName, " with " , var_inclusion, " grams of ",var_productName, " for ", var_farmName, " to be milled at ",var_manufacturer )
      } else { 
        var_scriptDescription = paste0("A new script containing  a single POM will be created for ", var_Qty, " tonnes of ", var_feedName, " with " , var_inclusion, " grams of ",var_productName, " for ", var_farmName, " to be milled at ",var_manufacturer)
      }
    } else {
      var_scriptDescription = paste0("The following in feed antibiotic will be added to script ref_id: ", var_refID,", ", var_inclusion, " grams of ",var_productName)
    }
    var_scriptDescription
  })
  
  
  observe ({
    input$in_or_out
    input$field_report_row_last_clicked
    validate(
      need(length(isolate(input$field_report_row_last_clicked)) != 0, "please select batch")
    )
    var_row = isolate(input$field_report_row_last_clicked)
    var_batch = var_batches_reactive() %>% slice(var_row) %>% data.frame()
    output$hot_batch = renderText({
       paste0("batch ", var_batch$id, " from ", var_batch$name, " is hot")
    })
    output$pigs_to_be_sold = renderText({ 
      var_pigs_sold_description = NULL
      if (isolate(input$in_or_out) == "pigs_out") {
        if (!is.null(isolate(input$field_report_row_last_clicked))) {
          var_batchID = var_batch  %>% pull(id)
          var_group_id = var_batch %>% pull(group)
          var_date = input$dateIn
          var_weight = input$source_weight
          var_pigs_sold = input$source_pigs
          var_batch_ids = tbl(pool, "grouping") %>% filter(group_id == var_group_id) %>% arrange(desc(batch_id)) %>% pull(batch_id)
          if (length(var_batch_ids) > 1) {
            var_batchID = paste(var_batch_ids, collapse = ", ") 
          }
          var_pigs_sold_description = paste0(var_pigs_sold, " pigs from batch ID ", var_batchID," with and average weight of ", var_weight, " to be sold.")
        } else {
          var_pigs_sold_description = ""
        }
      } else {
        var_pigs_sold_description = ""
      } 
      var_pigs_sold_description
    })
  })
  

  observeEvent(input$addScript,{
    if(!is.na(input$pigNumbers_script)) {
    var_date = isolate({input$date_script})
    var_farm = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name == local(input$farms_script))
    #print(var_farm)
    var_farmID = var_farm %>% pull(farm_id)
    #print(var_farmID)
    var_farmAddress = var_farm %>% pull(address)
    #print(var_farmAddress)
    var_farmName = isolate({input$farms_script})
    var_vet = input$vet_responsible_script
    #print(var_vet)
    var_feed = suppressWarnings(tbl(pool, "feedList")) %>% filter(feed == local(input$sb_feed))
    #print(var_feed)
    var_feedID = var_feed %>% pull(id)
    var_feedName = isolate({input$sb_feed})
    var_product = suppressWarnings(tbl(pool, "inFeed")) %>% filter(product == local(input$infeed_script))
    var_productName = isolate({input$infeed_script})
    var_productID = var_product %>% pull(id)
    var_Qty = isolate({input$feedQty_script})
    var_refID = isolate({input$ref_id_script})
    var_instructions = isolate({input$instructions_script})
    var_manufacturer = isolate({input$manufacturer_script})
    var_inclusion = isolate({input$inclusion_script})
    var_pigNumbers = isolate({input$pigNumbers_script})
    var_scriptDescription = paste0(var_Qty, " tonnes of ", var_feedName, " with " , var_inclusion, " grams of ",var_productName, " for ", var_farmName,", ",var_farmAddress, " to be milled at ",var_manufacturer )
    var_title = "Send script for approval"
    conn <- poolCheckout(pool)
    sql = paste0('UPDATE farmList set spaces = ', var_pigNumbers, ' WHERE farm_id = ', var_farmID)
    dbSendQuery(conn, sql)
    poolReturn(conn) 
    if (input$cbxDeliverElsewhere == F) {
      var_farmID_delivery = var_farmID 
    } else {
      var_farmID_delivery = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name == local(input$farms_script_delivery)) %>% pull(farm_id)
    }
    if (var_refID > 0) {
      var_title = paste0("to be added to: script ref ",var_refID) 
    }
      wds_script = data.frame("date" = var_date,"farm_id" = var_farmID, "product_id" = var_productID,"feed_id" = var_feedID, "feed_qty1"= var_Qty,"feed_qty2"= var_Qty+2,"pig_numbers" = var_pigNumbers,"instructions" = var_instructions , "ref_id"=var_refID, "mill" = var_manufacturer, "inclusion" = var_inclusion, "farm_id_delivery" = var_farmID_delivery, "vet" = var_vet)
      #print(wds_script)
      dbWriteTable(pool, name = 'scripts_peddars', value = wds_script, overwrite = FALSE, append = TRUE, row.names = FALSE)
        if (var_refID == 0) {
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE scripts_peddars set ref_id = id order by id DESC limit 1')
          dbSendQuery(conn, sql)
          poolReturn(conn) 
        }
      if (isolate(input$two_POMs) == T & isolate(input$POM_number) == 1) {
        #input$POM_number = 2
        updateRadioButtons(session,inputId = "POM_number",
                           selected = 2)
        updateNumericInput(session,inputId = "ref_id_script",
                           value = suppressWarnings(tbl(pool, "scripts_peddars")) %>% pull(id) %>% max()
                           )
      } else {
        updateRadioButtons(session,inputId = "POM_number",
                           selected = 1)
        updateCheckboxInput(session,inputId = "two_POMs",
                           value = F)
        updateNumericInput(session,inputId = "ref_id_script",
                           value = 0
        )
        showBoxes()
      }
      output$script_table = spitOutScriptTable(0,0)
    }
      },ignoreInit = TRUE)
  
  
  ##################
  
  observeEvent(input$addPrescription,{
      var_date = isolate({input$date_prescription})
      var_name = input$name_prescription
      var_productName = input$product_prescription
      var_product = suppressWarnings(tbl(pool, "products")) %>% filter(product == var_productName)
      var_productID = var_product %>% pull(id)
      var_dosage = isolate(input$dosage_prescription)
      var_Qty = isolate({input$qty_prescription})
      var_instructions = isolate({input$instructions_prescription})
      var_pigNumbers = isolate({input$pigNumbers_prescription})
      var_species = isolate(input$rbtn_prescription)
      wds_prescriptions = data.frame("date" = var_date, "pig_nos" = var_pigNumbers, "name" = var_name, "species" = var_species)
      dbWriteTable(pool, name = 'prescriptions', value = wds_prescriptions, overwrite = F, append = T, row.names = FALSE)
      output$prescription_table = renderDT({
        mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id))
        datatable(mm, rownames = FALSE, selection = 'single', editable = TRUE, 
                  options = list(scrollY = FALSE,scrollX = FALSE,fillContainer = T,class = "display",searching = FALSE,paging = FALSE)) %>%
          formatStyle('name',  color = 'red', fontWeight = 'bold')
      })
      },ignoreInit = TRUE)
  
  ##################################################################
  
  observeEvent(input$addPrescriptionDetails,{
    var_product = input$product_prescription
    var_productID = tbl(pool, "products") %>% filter(product == var_product) %>% pull(id)
    var_WD = tbl(pool, "products") %>% filter(product == var_product) %>% pull(wd)
    var_concentration = tbl(pool, "products") %>% filter(product == var_product) %>% pull(concentration)
    var_packSize = tbl(pool, "products") %>% filter(product == var_product) %>% pull(pack_size)
    var_qty = input$qty_prescription
    var_dosage = input$dosage_prescription
    var_instructions = input$instructions_prescription
    if (!is.null(isolate(input$prescription_table_row_last_clicked))) {
      var_row = as.integer(isolate(input$prescription_table_row_last_clicked))
      var_prescriptionID =  tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>% slice(var_row) %>% pull(id)
      wds_prescription_details = data.frame("prescriptionID" = var_prescriptionID, "product_id" = var_productID, "dosage"= var_dosage,"instructions" = var_instructions, "quantity" = var_qty, "meta" = as.integer(input$prescriptionDetails_meta), "pro" = as.integer(input$prescriptionDetails_pro))
      dbWriteTable(pool, name = 'prescription_details', value = wds_prescription_details, overwrite = FALSE, append = TRUE, row.names = FALSE)
    #######var_prescription_ID = tbl(pool, )
      output$prescription_table2 = renderDT({
      mm = tbl(pool, "prescription_details") %>% filter(prescriptionID == var_prescriptionID) %>% 
        data.frame() %>% 
        left_join(tbl(pool, "products") %>% data.frame(), by = c("product_id" = "id"), copy = T) %>%
        select(product, pack_size, concentration, quantity, dosage, wd, instructions)
      datatable(mm,rownames = FALSE, editable = T, selection = 'single', options = list(scrollY = FALSE, scrollX = FALSE, fillContainer = T, class = "display", 
                                                                                        searching = FALSE,paging = FALSE,
                                                                                        initComplete = JS("function(settings, json) {",
                                                                                                          "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")
      ), caption = htmltools::tags$caption("Prescription details", style="color:blue; font-weight: bold; font-size:150%")
      )
      })
      }
    })
  
  output$prescription_table = renderDT({
    mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id))
    datatable(mm, rownames = FALSE, selection = 'single', editable = TRUE, 
              options = list(scrollY = FALSE,scrollX = FALSE,fillContainer = T,class = "display",searching = FALSE,paging = FALSE)) %>%
      formatStyle('name',  color = 'red', fontWeight = 'bold')
  })  
   
  output$prescription_table2 = renderDT({
    input$prescription_table_rows_selected
    if (!is.null(input$prescription_table_row_last_clicked)) {
      var_row = input$prescription_table_row_last_clicked
      var_prescriptionID =  tbl(pool, "prescriptions") %>% filter(created == 0) %>% 
        data.frame() %>% arrange(desc(id)) %>% slice(var_row) %>% pull(id)
      mm = tbl(pool, "prescription_details") %>% filter(prescriptionID == var_prescriptionID) %>% 
        data.frame() %>% arrange(desc(id)) %>% 
        left_join(tbl(pool, "products") %>% data.frame(), by = c("product_id" = "id"), copy = T) %>%
        select(product, pack_size, concentration, quantity, dosage, wd, instructions)
      datatable(mm,rownames = FALSE, editable = T, selection = 'single', options = list(scrollY = FALSE, scrollX = FALSE, fillContainer = T, class = "display", 
                                                                         searching = FALSE,paging = FALSE,
                                                                         initComplete = JS("function(settings, json) {",
                                                                                           "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")
      ), caption = htmltools::tags$caption("Prescription details", style="color:blue; font-weight: bold; font-size:150%")
      )
    }
  })
  
   
   
  output$prescription_table3 = renderDT({
    mm = tbl(pool, "prescriptions") %>% filter(created == 1) %>% data.frame() %>% arrange(desc(id))  
    datatable(mm,rownames = FALSE, selection = 'single', options = list(scrollY = FALSE, scrollX = TRUE, fillContainer = T, class = "display", 
                                                                        searching = TRUE,paging = FALSE, 
                                                                        initComplete = JS("function(settings, json) {",
                                                                                                                                                                                                  "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")
    ), caption = htmltools::tags$caption("Prescription history", style="color:blue; font-weight: bold; font-size:150%")) %>%
      formatStyle('name',  color = 'red', fontWeight = 'bold')})
  
  
  
  
   
   observeEvent(input$loadPrescription,{
     if (!is.null(input$prescription_table3_row_last_clicked)) {
       var_row = input$prescription_table3_row_last_clicked
       var_prescriptionID =  tbl(pool, "prescriptions") %>% filter(created == 1) %>% data.frame() %>% arrange(desc(id)) %>% 
         slice(var_row) %>% pull(id)
       conn <- poolCheckout(pool)
       sql = paste0("UPDATE `prescriptions` SET created = 0 WHERE id =  ", var_prescriptionID)
       dbSendQuery(conn, sql)
       poolReturn(conn)
     }
     output$prescription_table3 = renderDT({
       mm = tbl(pool, "prescriptions") %>% filter(created == 1) %>% data.frame() %>% arrange(desc(id))  
       datatable(mm,rownames = FALSE, selection = 'single', options = list(scrollY = FALSE, scrollX = TRUE, fillContainer = T, class = "display", 
                                                                           searching = TRUE,paging = FALSE, 
                                                                           initComplete = JS("function(settings, json) {",
                                                                                             "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")
       ), caption = htmltools::tags$caption("Prescription history", style="color:blue; font-weight: bold; font-size:150%")) %>%
         formatStyle('name',  color = 'red', fontWeight = 'bold')})
     
     output$prescription_table = renderDT({
       mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>%
       datatable(mm, rownames = FALSE, selection = 'single', editable = TRUE, 
                 options = list(scrollY = FALSE,scrollX = FALSE,fillContainer = T,class = "display",searching = FALSE,paging = FALSE)) %>%
         formatStyle('name',  color = 'red', fontWeight = 'bold')
     })
   })
   
   
   observeEvent(input$loadPrescription2,{
     if (!is.null(input$prescription_table3_row_last_clicked)) {
       var_row = input$prescription_table3_row_last_clicked
       var_prescriptionID =  tbl(pool, "prescriptions") %>% filter(created == 1) %>% 
         data.frame() %>% arrange(desc(id)) %>% slice(var_row) %>% pull(id)
       var_wd = tbl(pool, "prescriptions") %>% filter(id == var_prescriptionID) %>% data.frame() %>% arrange(desc(id)) %>% select(-id) %>% mutate(created = 0)
       
       dbWriteTable(pool, name = 'prescriptions', value = var_wd, overwrite = FALSE, append = TRUE, row.names = FALSE)
       conn <- poolCheckout(pool)
       var_prescriptionID2 <- dbGetQuery(conn, "select last_insert_id();")[1,1]
       poolReturn(conn)
       var_wd_details = tbl(pool, "prescription_details") %>% 
         filter(prescriptionID == var_prescriptionID) %>% 
         select(-id) %>%
         data.frame() %>% 
         mutate(prescriptionID = var_prescriptionID2)
       dbWriteTable(pool, name = 'prescription_details', value = var_wd_details, overwrite = FALSE, append = TRUE, row.names = FALSE)
     }
     output$prescription_table3 = renderDT({
       mm = tbl(pool, "prescriptions") %>% filter(created == 1) %>% data.frame() %>% arrange(desc(id)) %>%  
       datatable(mm,rownames = FALSE, selection = 'single', options = list(scrollY = FALSE, scrollX = TRUE, fillContainer = T, class = "display", 
                                                                           searching = TRUE,paging = FALSE, 
                                                                           initComplete = JS("function(settings, json) {",
                                                                                             "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")
       ), caption = htmltools::tags$caption("Prescription history", style="color:blue; font-weight: bold; font-size:150%")) %>%
         formatStyle('name',  color = 'red', fontWeight = 'bold')})
     output$prescription_table = renderDT({
       mm = tbl(pool, "prescriptions") %>% filter(created == 0) %>% data.frame() %>% arrange(desc(id)) %>%
       datatable(mm, rownames = FALSE, selection = 'single', editable = TRUE, 
                 options = list(scrollY = FALSE,scrollX = FALSE,fillContainer = T,class = "display",searching = FALSE,paging = FALSE)) %>%
         formatStyle('name',  color = 'red', fontWeight = 'bold')
     })
     })
   
   
   
   
   
   
   
   
   
   
   
   
   
   
   
   
   
   observeEvent(input$deletePrescriptionDetail,{
     if (!is.null(input$prescription_table2_rows_selected)){
       var_rows = input$prescription_table2_rows_selected
       
       if (!is.null(input$prescription_table_row_last_clicked)) {
         var_row = input$prescription_table_row_last_clicked
         var_prescriptionID =  tbl(pool, "prescriptions") %>% filter(created == 0) %>% 
           data.frame() %>% arrange(desc(id)) %>% slice(var_row) %>% pull(id)
         mm = tbl(pool, "prescription_details") %>% 
           filter(prescriptionID == var_prescriptionID)
       }
       var_prescriptionDetailIDs = mm %>% data.frame()  %>% slice(var_rows) %>% pull(id) %>% paste(collapse = ",")
       conn <- poolCheckout(pool)
       sql = paste0("DELETE FROM prescription_details WHERE id  IN (", var_prescriptionDetailIDs, ")")
       dbSendQuery(conn, sql)
       poolReturn(conn)
     }
     output$prescription_table2 = renderDT({
       mm = tbl(pool, "prescription_details") %>% filter(prescriptionID == var_prescriptionID) %>% 
         data.frame() %>% 
         left_join(tbl(pool, "products") %>% data.frame(), by = c("product_id" = "id"), copy = T) %>%
         select(product, pack_size, concentration, quantity, dosage, wd, instructions)
       datatable(mm,rownames = FALSE, editable = T, selection = 'single', options = list(scrollY = FALSE, scrollX = FALSE, fillContainer = T, class = "display", 
                                                                                         searching = FALSE,paging = FALSE,
                                                                                         initComplete = JS("function(settings, json) {",
                                                                                                           "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}")
       ), caption = htmltools::tags$caption("Prescription details", style="color:blue; font-weight: bold; font-size:150%")
       )
     })
   }) 
   
  observe({
    if(length(input$from_pharmacy) > 0){
      if((input$from_pharmacy != "") & (input$disease_pharmacy != ""||reactiveValuesToList(res_auth)$user == 'bea@peddarspigs.co.uk'|| reactiveValuesToList(res_auth)$user == "polly@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == 'lorna@peddarspigs.co.uk'||reactiveValuesToList(res_auth)$user == 'sam@peddarspigs.co.uk')){
        shinyjs::show("addPharmacy") 
      } else {
        shinyjs::hide("addPharmacy")
      } 
    }
  })
  
  #observe({
    #if (length(input$from_pharmacy) != 0) {
    #if (input$from_pharmacy != "") {
      #shinyjs::show("addPharmacy")
    #} else {
      #shinyjs::hide("addPharmacy")
    #}
    #} else {
      #shinyjs::hide("addPharmacy")
    #}
  #})
  
  observe({
    if (!is.null(input$pharmacy_table_rows_selected)) {
      if((input$disease_pharmacy != "") &
        (reactiveValuesToList(res_auth)$user == "iain.mortimer@gmail.com" ||reactiveValuesToList(res_auth)$user == "bea@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "vets@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "s.youngs@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "h.cowen@peddarspigs.co.uk")){
    shinyjs::show("approvePharmacy")
  }} else {
    shinyjs::hide("approvePharmacy")
  }
  })
  
  observe({
    if (length(input$cbxDeliveryNote) != 0) {
    if (!is.null(input$pharmacy_table_rows_selected) & input$cbxDeliveryNote == T & !is.null(input$investigating_veterinarian)) {
      shinyjs::show("deliveryNote")
      shinyjs::show("textDelivery")
    }
    else {
      shinyjs::hide("deliveryNote")
      shinyjs::hide("textDelivery")
    }
    }
    })
  
  observe({
    if (!is.null(input$pharmacy_table_rows_selected)) {
      if   ((reactiveValuesToList(res_auth)$user == "iain.mortimer@gmail.com" ||reactiveValuesToList(res_auth)$user == "bea@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "vets@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "s.youngs@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "h.cowen@peddarspigs.co.uk")){
        var_row = input$pharmacy_table_row_last_clicked
        var_farm = input$farms_pharmacy
        if (var_farm != "") {
          var_disease = preparePharmacy7(0,0) %>% filter(name == var_farm) %>% arrange(desc(id)) %>% filter(row_number() == var_row) %>% pull(disease)
        } else {
          var_disease = preparePharmacy7(0,0) %>% arrange(desc(id)) %>% filter(row_number() == var_row) %>% pull(disease)
        }
        updateSelectInput(session,"disease_pharmacy", selected =  var_disease)
      }
  }})
  
  
  
  
  
  
  
  
  observe({
    if (!is.null(input$pharmacy_table_approved_rows_selected)) {
      shinyjs::show("deletePharmacy")
      shinyjs::show("resolvePharmacy")
    } else {
      shinyjs::hide("deletePharmacy")
      shinyjs::hide("resolvePharmacy")
    }
  })
  
  observe({
    if (!is.null(input$script_table_rows_selected)) {
      shinyjs::show("deleteScriptButton")
    } else {
      shinyjs::hide("deleteScriptButton")
    }
  })
  
  
  observe({
    if (!is.null(input$script_table2_rows_selected)) {
      if ((input$include_headedLetter == TRUE) & !is.null(input$investigating_veterinarian)) {
      shinyjs::show("downloadReport2")
    } else {
      shinyjs::hide("downloadReport2")
    }
    } else {
      shinyjs::hide("downloadReport2")
    }
  })
  
  observeEvent(input$cbxDeliveryNote,{
    if (input$cbxDeliveryNote == T) {
      var_row = as.numeric(input$pharmacy_table_rows_selected)
      var_farm = input$farms_pharmacy
      if (var_farm != "") {
        var_id = preparePharmacy7() %>% filter(name == var_farm) %>% arrange(desc(id)) %>% filter(row_number() %in% var_row) %>% pull(product_id)
      } else {
        var_id = preparePharmacy7() %>% arrange(desc(id)) %>% filter(row_number() %in% var_row) %>% pull(product_id)
      }
      var_choices = tbl(pool, "delivery_instructions") %>% filter(product_id %in% var_id) %>% pull(instructions) %>% as.character()
      updateSelectizeInput(session, "textDelivery", choices = var_choices)
    }
  })
  
  
  
  observeEvent(input$resolvePharmacy,{
    var_row = as.numeric(input$pharmacy_table_approved_rows_selected)
    var_farm = input$farms_pharmacy
    if (var_farm != "") {
      var_id = preparePharmacy7(0,1) %>% filter(name == var_farm) %>% arrange(desc(id)) %>% filter(row_number() %in% var_row) %>% pull(id)
    } else {
      var_id = preparePharmacy7(0,1) %>% arrange(desc(id)) %>% filter(row_number() %in% var_row) %>% pull(id)
    }
    for (i in 1:length(var_id)) {
      conn <- poolCheckout(pool)
      sql = paste0('UPDATE pharmacy set resolution = "', input$resolution, '" WHERE id = ', var_id[i])
      dbSendQuery(conn, sql)
      poolReturn(conn)
    }
    # refresh approved pharmacy table
    rv$result_pharmacy_approved = paste0(paste(var_id, collapse = ",")," resolved")
    dt1_search <- reactive({
      input$pharmacy_table_approved_state$search$search
    })
    updateSearch(proxyPharmacyApproved, keywords = list(global = dt1_search()))
  },ignoreInit = TRUE)
  
  
  
  
  
  
  
  observeEvent(input$deletePharmacy,{

    #### message
    ###### iain
    ###req(reactiveValuesToList(res_auth)$user == "bea@peddarspigs.co.uk" || reactiveValuesToList(res_auth)$user == "iain.mortimer@gmail.com"|| reactiveValuesToList(res_auth)$user == "sam@peddarspigs.co.uk"||reactiveValuesToList(res_auth)$user == "polly@peddarspigs.co.uk")
    # refresh approved pharmacy table
    var_row = as.numeric(input$pharmacy_table_approved_rows_selected)
    var_farm = input$farms_pharmacy
    if (var_farm != "") {
      var_id = reactive(preparePharmacy7(0,1) %>% filter(name %in% var_farm) %>% arrange(desc(id)) %>% filter(row_number() == var_row) %>% pull(id))
    } else {
      var_id = reactive(preparePharmacy7(0,1) %>% arrange(desc(id)) %>% filter(row_number() %in% var_row) %>% pull(id))
    }
    showModal(modalDialog(
      title = "Delete Pharmacy",
      paste0("You are about to permanently delete dispensed medication ",paste0(paste(var_id(), collapse = ","))),
      footer = tagList(
        modalButton("Dismiss"),
        actionButton("ok26", "OK", style = "color:white;background-color: red;")
      )
    ))
    observeEvent(input$ok26,{
      if (reactiveValuesToList(res_auth)$user == "polly@peddarspigs.co.uk" || reactiveValuesToList(res_auth)$user == "iain.mortimer@gmail.com"|| reactiveValuesToList(res_auth)$user == "sam@peddarspigs.co.uk") {
        for (i in 1:length(var_id())) {
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE pharmacy set deleted = 1 WHERE id = ', var_id()[i])
          dbSendQuery(conn, sql)
          poolReturn(conn)
        }
      }
      removeModal()
      rv$result_pharmacy_approved = paste0(paste(var_id(), collapse = ","))
    })
  },ignoreInit = TRUE)

  
  
  
  
  
  
observeEvent(input$approvePharmacy,{
    var_row = as.numeric(input$pharmacy_table_rows_selected)
    var_farm = input$farms_pharmacy
    if (var_farm != "") {
      var_id = preparePharmacy7() %>% filter(name == var_farm) %>% arrange(desc(id)) %>% filter(row_number() %in% var_row) %>% pull(id)
    } else {
      var_id = preparePharmacy7() %>% arrange(desc(id)) %>% filter(row_number() %in% var_row) %>% pull(id)
    }
    var_add = data.frame("pharmacy_id" = var_id, "user" = reactiveValuesToList(res_auth)$user)
    dbWriteTable(pool, name = 'pharmacy_approvals', value = var_add, overwrite = FALSE, append = TRUE, row.names = FALSE)
    # refresh pharmacy table
    for (i in 1:length(var_id)) {
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE pharmacy set disease = '", input$disease_pharmacy, "' WHERE id = ", var_id[i])
      dbSendQuery(conn, sql)
      poolReturn(conn)
    }
    rv$result_pharmacy = paste0(paste(var_id, collapse = ",")," approved")
    rv$result_pharmacy_approved = paste0(paste(var_id, collapse = ",")," approved")
    
  })
  
  observeEvent(input$fillFromVan,{
    var_row = as.numeric(input$pharmacy_table_approved_row_last_clicked)
    if (length(input$farms_pharmacy != "")) {
    if (input$farms_pharmacy != "") {
      var_farm = input$farms_pharmacy
      var_product = preparePharmacy7(0,1) %>% filter(name == var_farm) %>% arrange(desc(id)) %>% filter(row_number() == var_row) %>% pull(product)
      var_BN = preparePharmacy7(0,1) %>% filter(name == var_farm) %>% arrange(desc(id)) %>% filter(row_number() == var_row) %>% pull(batch_number)
      var_farm = isolate(var_farm)
      updateSelectInput(session,"from_pharmacy", selected =  var_farm)
      updateSelectInput(session,"products_pharmacy", selected = var_product)
      delay(500,updateSelectInput(session,"BN_pharmacy", selected =  var_BN))}
    }
  })
  
  #output$approveScriptBtn = renderUI({
   # validate(
   #   need(!is.null(input$script_table_rows_selected) & (input$disease_script != ""), "select script to approve and disease")
   # )
   # actionButton('approveScript', 'approve',style = "color:white;background-color: orange;")
  #})
  

  observe({
    input$approveScript
    if((length(input$disease_script) != 0) & (length(input$script_table_rows_selected) != 0))  {
      if (!is.null(input$script_table_rows_selected) & (input$disease_script != "")) {
        shinyjs::show("approveScript")
      } else {
        shinyjs::hide("approveScript")
      }
    }
  })
  
  
  
  output$field_report = spitoutFieldReport()
  
  #output$table_pigs_sold = DT::renderDT({
    #validate(
      #need(isolate(length(input$field_report_row_last_clicked)) != 0, "")
    #)
    #var_row = input$field_report_row_last_clicked
    #var_batch_id = createFieldReport(input$fieldsman, input$chbx_includeDeleted2) %>% slice(var_row) %>% pull(id)
    #var_group_id = createFieldReport(input$fieldsman, input$chbx_includeDeleted2) %>% slice(var_row) %>% pull(group)
    #wds_pigs_out = tbl(pool, "pigs_out") %>% filter(id = var_batch_id)
    #wds_pigs_out
  #}, caption = 'Pigs Sold', escape = FALSE, rownames = FALSE)
  
  
  createField_report_best <- function() {
    input$addBatch
    validate(
    need(length(input$field_report_row_last_clicked) != 0, "")
    )
    var_row = input$field_report_row_last_clicked
    #var_field_report = reactive(createFieldReport(input$fieldsman, isolate(input$chbx_includeDeleted2)))
    var_pigs_out = var_batches2_reactive() %>% slice(var_row) %>% pull(pigs_out)
    if (!is.na(var_pigs_out)) {
    #find group and batch numbers
    var_batch = var_batches2_reactive() %>% slice(var_row) %>% pull(id)
    var_group = var_batches2_reactive() %>% slice(var_row) %>% pull(group)
    #var_date = reactive(var_field_report() %>% slice(var_row) %>% pull(date))
    if(!is.na(var_group)) {
      var_batches = suppressWarnings(tbl(pool, "grouping")) %>% filter(group_id == var_group) %>% inner_join(tbl(pool,"batch_peddars") %>% filter(deleted == 0), by = c("batch_id" = "id")) %>% pull(batch_id)
    } else {
      var_batches = var_batch
    }
    tot_pigs = suppressWarnings(tbl(pool, "pigs_out")) %>% filter(batch_id %in% var_batches) %>% data.frame() %>% group_by(date, av_weight) %>% summarise(tot_pigs = sum(pigs))
    wds_batch_report = suppressWarnings(tbl(pool, "pigs_out")) %>% data.frame() %>% filter(batch_id == var_batch) %>% left_join(tot_pigs, by = c("date","av_weight"))
    #wds_batch_report = wds_batch_report %>% mutate(pigs = paste0(pigs, " (",tot_pigs, ")"), "weight" = paste0(round(av_weight,0), " (",round(av_weight*.746,),")")) %>% select(id, batch_id, date, pigs, weight)
    } else {
      wds_batch_report = "empty"
      #wds_batch_report = data.frame("batch" = "none", "pigs out" = "none")
    }
  #}
  }
  
  spitOutField_report_best <- function() {
    DT::renderDT({
      #print(100)
      validate(
        need(length(input$reveal_sold) != 0, "")
      )
      if (input$reveal_sold == T) {
      wds_batch_report = createField_report_best()
      #print(1000)
      #print(wds_batch_report)
      if( is.character(wds_batch_report)) {
      data.frame("pigs out" = "none")
        } else {
          #print(101)
          wds_batch_report %>% mutate(pigs = paste0(pigs, " (",tot_pigs, ")"), "weight" = paste0(round(av_weight,0), " (",round(av_weight*.746,),")")) %>% 
            select(id, batch_id, date, pigs, weight) %>% 
            datatable(caption = "pigs out",escape = FALSE, rownames = FALSE, selection = 'single', options = list(scrollY = "400",
                                                                                                                               scrollX = TRUE,
                                                                                                                               fillContainer = T,
                                                                                                                               class = "display",
                                                                                                                               searching = F,
                                                                                                                               paging = FALSE
    )
            )
        }
      }
  })
  }
  
  observe({
    validate(
     need(length(input$reveal_sold) != 0, "")
    )
    if (input$reveal_sold == T) {  
  output$field_report_best = spitOutField_report_best()
  }
  })
    #print(length(input$field_report_row_last_clicked))
    #validate(
     # need(length(input$field_report_row_last_clicked) != 0, "")
    #)
    #print(27)
    #input$addBatch
    #input$field_report_row_last_clicked
    #input$refreshField_report
    #wds_field_report = createFieldReport(input$fieldsman) %>% mutate("percentage" = mortality/pigs, "date" = format(as.Date(date), format = "%d %b-%Y")) %>%
      #select(name, date, pigs, av_weight, mortality, percentage) %>% data.frame() %>% arrange(percentage) %>% head(15)
    #[1] "id"         "name"       "source"     "date"       "pigs"      "av_weight"  "mortality"  "fieldsman"  "current"    "deleted" "percentage"
    #print(28)
    #xx = spitOutField_report_best()
    #xx
    #})
  
  
  #observe({
    #input$addBatch
    #input$field_report_row_last_clicked
   # dt1_search <- reactive({
    #  input$field_report_state$search$search
   # })
    #print(dt1_search())
   # output$field_report = spitoutFieldReport()
   # updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
  #})
  
  
  observeEvent(input$deleteSale,{
    validate(
      need(length(input$field_report_best_rows_selected) != 0, "")
    )
    
    #row of sale
    var_row = input$field_report_best_rows_selected
    #print(var_row)
    #date and av_weght of sale
    var_field_report_best = reactive(createField_report_best())
    #print(var_field_report_best)
    var_date = var_field_report_best() %>% slice(var_row) %>% pull(date)
    #print(var_date)
    var_weight = var_field_report_best() %>% slice(var_row) %>% pull(av_weight)
    #print(var_weight)
    #row of batch
    var_row_1 = isolate(input$field_report_row_last_clicked)
    #print(var_row_1)
    #var_field_report = reactive(createFieldReport(input$fieldsman, isolate(input$chbx_includeDeleted2), FALSE))
    var_batch = var_batches_reactive() %>% slice(var_row_1) %>% pull(id)
    var_group = var_batches_reactive() %>% slice(var_row_1) %>% pull(group)
    #print(var_batch)
    #print(var_group)
    if(!is.na(var_group)) {
      var_batches = tbl(pool, "grouping") %>% filter(group_id == var_group) %>%  inner_join(select(tbl(pool,"batch_peddars"), id, deleted) %>% filter(deleted ==0), by = c("batch_id" = "id")) %>% pull(batch_id)
    } else {
      var_batches = var_batch
    }
    out_id = suppressWarnings(tbl(pool, "pigs_out")) %>% data.frame() %>% filter(batch_id %in% var_batches, date == var_date, av_weight == var_weight)  %>% pull(id) %>% paste(collapse = ",")
    #out_id = suppressWarnings(tbl(pool, "pigs_out")) %>% data.frame() %>% left_join(tbl(pool, "grouping" filter(batch_id == var_batch_1) %>% slice(var_row) %>% pull(id)
    if (length(out_id) > 0) {
    showModal(modalDialog(
      title = "Delete Sale",
      paste0("You are about to permanently delete sale ", out_id ),
      footer = tagList(
        modalButton("Dismiss"),
        actionButton("ok23", "OK",style = "color:white;background-color: red;")
      )
    ))
  }
  })
  
  observeEvent(input$ok23,{
    validate(
      need(length(input$field_report_best_rows_selected) != 0, "")
    )
    #row of sale
    var_row = input$field_report_best_rows_selected
    #date and av_weght of sale
    var_field_report_best = reactive(createField_report_best())
    var_date = var_field_report_best() %>% slice(var_row) %>% pull(date)
    var_weight = var_field_report_best() %>% slice(var_row) %>% pull(av_weight)
    #row of batch
    var_row_1 = isolate(input$field_report_row_last_clicked)
    #var_field_report = reactive(createFieldReport(input$fieldsman, isolate(input$chbx_includeDeleted2), FALSE))
    var_batch = var_batches_reactive() %>% slice(var_row_1) %>% pull(id)
    var_group = var_batches_reactive() %>% slice(var_row_1) %>% pull(group)
    if(!is.na(var_group)) {
      var_batches = tbl(pool, "grouping") %>% filter(group_id == var_group) %>%  inner_join(select(tbl(pool,"batch_peddars"), id, deleted) %>% filter(deleted ==0), by = c("batch_id" = "id")) %>% pull(batch_id)
    } else {
      var_batches = var_batch
    }
    out_id = suppressWarnings(tbl(pool, "pigs_out")) %>% data.frame() %>% filter(batch_id %in% var_batches, date == var_date, av_weight == var_weight)  %>% pull(id) %>% paste(collapse = ",")
    #out_id = suppressWarnings(tbl(pool, "pigs_out")) %>% data.frame() %>% filter(batch_id %in% var_batches, date == var_date, av_weight == var_weight)  %>% pull(id) %>% paste(collapse = ",")
    conn <- poolCheckout(pool)
    sql = paste0("DELETE FROM pigs_out WHERE id  IN (", out_id, ")")
    dbSendQuery(conn, sql)
    poolReturn(conn)
    removeModal()
    output$field_report_best = spitOutField_report_best()
  },ignoreInit = TRUE)
  
  var_batches_reactive = reactive(
    createFieldReport(input$fieldsman, isolate(input$chbx_includeDeleted2), FALSE)) 
  var_batches2_reactive = reactive(
    createFieldReport(input$fieldsman, isolate(input$chbx_includeDeleted2), TRUE)) 
  
  
  observeEvent(input$createGroup,{
    var_name = "fill"
    var_row = isolate(input$field_report_rows_selected)
    var_source = var_batches_reactive() %>% slice(var_row) %>% pull(name) %>% unique() %>% length()
    var_farm = var_batches_reactive() %>% slice(var_row) %>% pull(name)
    var_farm = var_farm[1]
    var_batches = var_batches_reactive() %>% slice(var_row) %>% pull(id)
    sql = sprintf("
                  SELECT t1.name, t2.batch_id, t2.group_id
                  FROM `groups` t1 
                  INNER JOIN `grouping` t2 on t2.group_id = t1.id
                  WHERE t1.name = 'fill'"
    ) 
    conn <- poolCheckout(pool)
    mm = dbSendQuery(conn,sql)
    #fill df with all batches named fill then filter for batch ids
    df = df <- dbFetch(mm, n = -1) %>% data.frame() %>% filter(batch_id %in% var_batches)
    poolReturn(conn)
    if (nrow(df) == 0 & var_source == 1) {
      # first add the group
      dbWriteTable(pool, name = 'groups', value = data.frame("name" ="fill"), overwrite = FALSE, append = TRUE, row.names = FALSE)
      var_group_id = suppressWarnings(tbl(pool,"groups")) %>% arrange(desc(id)) %>% pull(id) %>% max()
      mm = data.frame("batch_id" = var_batches, "group_id" = var_group_id)
      # now add the batches to the group
      dbWriteTable(pool, name = 'grouping', value = mm, overwrite = FALSE, append = TRUE, row.names = FALSE)
    } else if ((length(unique(df$group_id)) == 1) & var_source == 1)  {
      var_group_id = unique(df$group_id)
      mm = data.frame("batch_id" = var_batches, "group_id" = var_group_id)
      dbWriteTable(pool, name = 'grouping', value = mm, overwrite = FALSE, append = TRUE, row.names = FALSE)
      } else {
      print ("more than 1 group")
      }
    dt1_search <- reactive({
      input$field_report_state$search$search
    })
    if (dt1_search() != "") {
      updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
    } else {
      updateSearch(proxyFieldReport, keywords = list(global = var_farm))
    }
    rv$result = paste(var_batches, collapse = "")
  })
  
  output$grouping_table  = renderDT({
    validate(
      need(length(input$field_report_row_last_clicked) != 0, "")
    )
    input$createGroup
    var_name = "fill"
    #var_batches = createFieldReport(input$fieldsman, input$chbx_includeDeleted2)
    #if (input$chbx_includeDeleted2 == T) {
      #var_batches = var_batches #%>% arrange(name, source, date)
    #}
    var_rows = local(input$field_report_rows_selected)
    var_batches_selected = var_batches_reactive() %>% slice(var_rows) %>% data.frame() %>% select(name, "batch" = id, date) %>% 
      datatable(caption = "batches selected",escape = FALSE, rownames = FALSE, selection = 'single', options = list(scrollY = "400",
                                                                                                            scrollX = TRUE,
                                                                                                            fillContainer = T,
                                                                                                            class = "display",
                                                                                                            searching = F,
                                                                                                            paging = FALSE
      )
      )
  })
  
  create_group_table <- function(var_group) {
    validate(
      need(length(var_group) != 0, ""))
    sql = paste0("
                  SELECT t1.name, t2.id, t3.batch_id, t3.group_id
                  FROM `batch_peddars` t2
                  LEFT JOIN `grouping` t3 on t3.batch_id = t2.id
                  LEFT JOIN `farmList` t1 on t1.farm_id = t2.farm_id
                  WHERE t3.group_id = ",var_group," AND t2.deleted = 0"
    )
    conn <- poolCheckout(pool)
    mm = dbSendQuery(conn,sql)
    df = df <- dbFetch(mm, n = -1) %>% data.frame()
    poolReturn(conn)
    df
    #df %>% select("group" = group_id, name, "batch" = id) %>% 
      #datatable(rownames = F ,caption = 'batch', escape = FALSE, selection = 'single', options = list(scrollY = "150",scrollX = TRUE,fillContainer = T,
                                                                                                      #class = "display",paging = FALSE,searching = FALSE,info = FALSE,
                                                                                                      #initComplete = JS("function(settings, json) {","$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"))
      #)
  }
  
  
  output$group_list = DT::renderDT({
    validate(
      need(length(input$field_report_rows_selected) != 0, "")
    )
    input$createGroup
    var_name = "fill"
    var_row = isolate(input$field_report_row_last_clicked)
    var_batch = var_batches_reactive() %>% slice(var_row) %>% pull(id)
    #var_batch = var_batch() %>% slice(var_row) %>% pull(id)
    var_group = reactive(tbl(pool, "grouping") %>% filter(batch_id == var_batch) %>% pull(group_id))
    validate(
      need(length(var_group()) != 0, ""))
    sql = paste0("
                  SELECT t1.name, t2.id, t3.batch_id, t3.group_id
                  FROM `batch_peddars` t2
                  LEFT JOIN `grouping` t3 on t3.batch_id = t2.id
                  LEFT JOIN `farmList` t1 on t1.farm_id = t2.farm_id
                  WHERE t3.group_id = ",var_group()," AND t2.deleted = 0"
    )
    conn <- poolCheckout(pool)
    mm = dbSendQuery(conn,sql)
    df = df <- dbFetch(mm, n = -1) %>% data.frame()
    poolReturn(conn)
    df %>% select("group" = group_id, name, "batch" = id) %>%
      datatable(caption = "batches in group",escape = FALSE, rownames = FALSE, selection = 'single', options = list(scrollY = "150",
                                                                                                              scrollX = TRUE,
                                                                                                              fillContainer = T,
                                                                                                              class = "display",
                                                                                                              searching = F,
                                                                                                              paging = FALSE
    )
    )
    })
  
  
  
  observeEvent(input$field_report_cell_edit, {
    var_changesmade <- ""
    
    #wds_field_report = var_batches2_reactive()
    ## no need to add comments but need the column
    #wds_field_report$comment = ""
    #what table looks like
    #1.id, 2.group, 3.name, 4.drugs, 5.source, 6.date, 7.pigs, 8.pigs_out, 9.av_weight, 10.mortality, 11.percentage, 12.ADG, 13.comment, 14.fieldsman, 15.current) 
    wds_field_report = var_batches2_reactive() %>% mutate(comment="") %>% mutate("percentage" = mortality/pigs, weeks = 0) %>% select(id, group,name, source, date, weeks, pigs, pigs_out, av_weight, mortality, percentage, ADG, comment, fieldsman, current, deleted, transfers)
    if (isolate(input$chbx_includeDeleted2) == F) { 
      wds_field_report = select(wds_field_report, id, group, name, source, date, weeks, pigs, pigs_out, av_weight, mortality, percentage, ADG, comment, fieldsman, current, transfers) %>%
        arrange(name, group, source, date)
    } else {
      wds_field_report = select(wds_field_report, id, group, name, source, date, weeks, pigs, pigs_out, av_weight, mortality, percentage, ADG, comment, fieldsman, current, deleted, transfers) %>% 
        arrange(name, group, source, date)
    }
    row <- input$field_report_cell_edit$row
    value <- input$field_report_cell_edit$value
    # batch id is first column of row
    var_id <- wds_field_report[row,1]
    # can use batch_id to retrieve farm id
    var_farm_id = tbl(pool, "batch_peddars") %>% filter(id == var_id) %>% pull(farm_id)
    # and then farm name
    var_farm = tbl(pool, "farmList") %>% filter(farm_id == var_farm_id) %>% pull(name)
    # and then group
    var_group_id = tbl(pool, "grouping") %>% filter(batch_id == var_id) %>% pull(group_id)
    # and then all batch ids in the group
    all_batch_ids = tbl(pool, "batch_peddars") %>% filter(deleted == 0, current == 1) %>% pull(id)
    if (length(var_group_id) > 0) {
      var_batch_ids = tbl(pool, "grouping") %>% filter(group_id == var_group_id) %>% 
        filter(batch_id %in% all_batch_ids) %>% 
        arrange(desc(batch_id)) %>% 
        pull(batch_id)
    } else {
      var_batch_ids = var_id
    }
    n = length(var_batch_ids)
    #print(n)
    #print(var_batch_ids)
    #bring column number in from clicked cell
    clmn <- input$field_report_cell_edit$col
    #print(length(var_group_id))
    #print(all_batch_ids)
    # wds_field_report doesn't have date but columns are shifted one to right 
    # so all columns to right of date are OK only column to left used is group so change clmn 1 to 2
    if (clmn  == 1) {
      clmn = 2
    }
    var_column = names(wds_field_report)[clmn]
    #### MORTALITY
    if (var_column == "mortality") {
      n = length(var_batch_ids)
      # num_pigs to list all pigs currently in for the group
      num_pigs = wds_field_report %>% 
        filter(id %in% var_batch_ids) %>% 
        #left_join(df_pigs_out, copy = TRUE) %>% 
        mutate(pigs_out = ifelse(is.na(pigs_out),0,pigs_out)) %>% 
        arrange(desc(id)) %>% 
        mutate(pigs = pigs - transfers) %>% 
        pull(pigs) 
      tot_pigs = num_pigs %>% sum()
      n2 = length(num_pigs)
      # var remainder is there to account for the pigs left over after each allocation
      var_remainder = 0
      for (i in 1:n2) {
          nn = (value* num_pigs[i]/tot_pigs) + var_remainder
          mm = trunc(nn)
          var_remainder = nn - mm + 0.00001 
          conn <- poolCheckout(pool)
          sql = paste0('UPDATE batch_peddars set mortality = ', mm , ' WHERE id = ', var_batch_ids[i])
          dbSendQuery(conn, sql)
          poolReturn(conn)
      }
      var_mortalities = suppressWarnings(tbl(pool, "batch_peddars")) %>% filter(id %in% var_batch_ids) %>% pull(mortality)
      var_changesmade = paste0("You have changed mortality to ", paste(var_mortalities, collapse = ","), " for ", var_farm, ", group ", var_group_id)
      output$changesmade <- renderText({
        var_changesmade
        })
      #### PIGS, CURRENT, DELETED, AND AVERAGE WEIGHT
      } else if (var_column %in% c("pigs", "current", "deleted", "av_weight")) {
        conn <- poolCheckout(pool)
        sql = paste0("UPDATE batch_peddars set ", var_column, " = '", value, "' WHERE id = ", var_id)
        dbSendQuery(conn, sql)
      poolReturn(conn)
      if (var_column == "current") {
        dt1_search <- reactive({
          input$field_report_state$search$search
        })
        #print(dt1_search())
        output$field_report = spitoutFieldReport()
        updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
      } else {
      output$changesmade <- renderText({ 
        paste0("You have changed ",var_column," to ", value, " for ", var_farm, ", group ", var_group_id)
      })
      }
      #### PERCENTAGE
    } else if (var_column %in% c("percentage")) {
      num_pigs = wds_field_report %>% 
        filter(id %in% var_batch_ids) %>%
        arrange(desc(id)) %>% 
        mutate(var_mortality = round((pigs - transfers) * value/100, 0)) %>%
        select(id, var_mortality) %>%
        data.frame()
      for (i in 1:nrow(num_pigs)){
        conn <- poolCheckout(pool)
        sql = paste0("UPDATE batch_peddars set mortality = '", num_pigs$var_mortality[i], "' WHERE id = ", num_pigs$id[i])
        dbSendQuery(conn, sql)
        poolReturn(conn)
      }
      output$changesmade <- renderText({ 
        paste0("You have changed mortality to ", paste(num_pigs$var_mortality, collapse = ","), " for ", var_farm, ", group ", var_group_id)
      })
      #### FIELDSMAN
    } else if (var_column %in% c("fieldsman")) {
      #var_farmID = tbl(pool, "batch_peddars") %>% filter(id == var_id) %>% pull(farm_id)
      #var_farmID = var_farmID[1]
      conn <- poolCheckout(pool)
      sql = paste0("UPDATE farmList set ", var_column, " = '", value, "' WHERE farm_id = ", var_farm_id)
      dbSendQuery(conn, sql)
      poolReturn(conn)
      output$changesmade <- renderText({ 
        paste0("You have changed ",var_column," to ", value, " for ", var_farm)
      })
    } else if (var_column == "comment") {
      mm = data.frame("batch_id" = var_id, "date" = isolate(input$visit_Date), "comment" = value)
      dbWriteTable(pool, name = 'batch_comments', value = mm, overwrite = FALSE, append = TRUE, row.names = FALSE)
      var_changesmade = paste0("You have added a comment ", value, " for ", var_farm)
      output$changesmade <- renderText({ 
        var_changesmade
      })
      ##### GROUP
    } else if (var_column == "group") {
      if (value  == 0 || value == "") {
        conn <- poolCheckout(pool)
        sql = paste0("DELETE FROM `grouping` WHERE batch_id = ", var_id)
        dbSendQuery(conn, sql)
        poolReturn(conn)
        var_changesmade = paste0("You have deleted ", var_farm, " grouping")
        output$changesmade <- renderText({ 
          var_changesmade
        })
      } else {
        conn <- poolCheckout(pool)
        sql = paste0("UPDATE `grouping` SET group_id = '", value, "' WHERE batch_id =  ", var_id)
        dbSendQuery(conn, sql)
        poolReturn(conn)
        var_changesmade = paste0("You have changed ",var_column," to ", value, " for ", var_farm, ", group ", var_group_id)
        output$changesmade <- renderText({ 
          var_changesmade})
        }
    }
    dt1_search <- reactive({
      input$field_report_state$search$search
    })
    #print(dt1_search())
    #output$field_report = spitoutFieldReport()
    #updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
    #if (length(input$changesmade) > 0) {
      #var_resilt = input$changesmade
    #rv$result <- var_changesmade
    if (!is.null(var_changesmade) && nzchar(var_changesmade)) {
      rv$result <- var_changesmade
    }
    
    updateSearch(proxyFieldReport, keywords = list(global = dt1_search()))
  })
  
  
  output$ORtempo <- renderText({
    
    mm = tbl(pool, "batch_peddars") %>% rename ("batch_id" = id) %>% filter(source_id == "5247" || (source_id == 5124 & date > "2025-01-01") || source_id == 5123)  %>% inner_join(tbl(pool, "grouping")) %>% select(group_id )
    mm = data.frame(mm,"name1" = "tempo") %>% distinct()
    
    nn = tbl(pool, "batch_peddars") %>% rename ("batch_id" = id) %>% filter(source_id != "5247" & (source_id != 5124 || date < "2025-01-01") & source_id != 5123)  %>% inner_join(tbl(pool, "grouping")) %>% select(group_id )
    nn = data.frame(nn, "name2" = "rattlerow") %>% distinct()
    
    aa = right_join(mm, nn) %>% filter(is.na(name1)) %>% mutate("name" = "rattlerow") %>% select(group_id, name)
    bb = left_join(mm, nn) %>% filter(is.na(name2)) %>% mutate("name" = "tempo") %>% select(group_id, name)                                                                                                                                                                 
    cc = inner_join(mm, nn) %>% mutate("name" = "mixed") %>% select(group_id, name)                                                                                                                                                                
    
    dbWriteTable(pool, name = 'grouping_risk', value = aa, overwrite = TRUE, append = FALSE, row.names = FALSE)
    dbWriteTable(pool, name = 'grouping_risk', value = bb, overwrite = FALSE, append = TRUE, row.names = FALSE)
    dbWriteTable(pool, name = 'grouping_risk', value = cc, overwrite = FALSE, append = TRUE, row.names = FALSE)
    
    D9 = tbl(pool, "batch_peddars") %>% rename ("batch_id" = id) %>% inner_join(tbl(pool, "grouping")) %>% 
      filter(date > "2024-06-01") %>% select(date, group_id, batch_id, tails, farm_id) %>% 
      distinct() %>% left_join(tbl(pool, "grouping_risk")) %>% 
      mutate("bitten" = ifelse(tails > 0, TRUE, FALSE)) %>% data.frame()
    
    D9$name = as.factor(D9$name)
    D9$name = relevel(D9$name, ref = "tempo")
    
    
    D9_glm = glm(bitten ~ name, D9, family = "binomial")
    
    summary(D9_glm)
    
    exp(coef(D9_glm)["namerattlerow"])
    
    
    
    mm = tbl(pool, "batch_peddars") %>% rename ("batch_id" = id)  %>% inner_join(tbl(pool, "grouping")) %>% filter(date > "2024-06-01") %>% group_by(group_id) %>% summarise(n = n()) %>% filter(n > 1) %>% pull(group_id)
    mm = data.frame(group_id = mm,"name" = "mixedsource") %>% distinct()
    
    nn = tbl(pool, "batch_peddars") %>% rename ("batch_id" = id)  %>% inner_join(tbl(pool, "grouping")) %>% filter(date > "2024-06-01") %>% group_by(group_id) %>% summarise(n = n()) %>% filter(n == 1) %>% pull(group_id)
    nn = data.frame(group_id = nn,"name" = "singlesource") %>% distinct()
    
    dbWriteTable(pool, name = 'grouping_risk', value = mm, overwrite = FALSE, append = TRUE, row.names = FALSE)
    dbWriteTable(pool, name = 'grouping_risk', value = nn, overwrite = FALSE, append = TRUE, row.names = FALSE)
    
    D9 = tbl(pool, "batch_peddars") %>% rename ("batch_id" = id) %>% inner_join(tbl(pool, "grouping")) %>% 
      filter(date > "2024-06-01") %>% select(date, group_id, batch_id, tails, farm_id) %>% 
      distinct() %>% left_join(tbl(pool, "grouping_risk") %>% filter(name %in% c("rattlerow","mixed","tempo"))) %>%
      rename("breed" = name) %>%  left_join(tbl(pool, "grouping_risk") %>% filter(name %in% c("singlesource","mixedsource"))) %>%
      rename("source" = name) %>% 
      mutate("bitten" = ifelse(tails > 0, TRUE, FALSE)) %>% data.frame()
    
    D9$breed = as.factor(D9$breed)
    D9$breed = relevel(D9$breed, ref = "tempo")
    D9$source = as.factor(D9$source)
    D9$source = relevel(D9$source, ref = "singlesource")
    
    D9_glm = glmer(bitten ~ breed + (1|farm_id), D9, family = "binomial")
    D9_glm2 = glmer(bitten ~ source + (1|farm_id), D9, family = "binomial")
    
    summary(D9_glm)
    summary(D9_glm2)
    
    #var_mod = D9_glm$terms
    #print(var_mod[1])
    
    paste(" batches using old genetics ",round(exp(fixef(D9_glm)["breedrattlerow"]),2), " times more likely to tail bite than batches from new genetics\n farms with multiple sources ", round(exp(fixef(D9_glm2)["sourcemixedsource"]),2), " times more likely to tail bite than farms with one source")
    #summary(D9_glm)
  })
  
  
  
  output$OR_table = renderTable({
    mm = tbl(pool, "grouping_risk") %>% left_join(tbl(pool,"grouping")) %>% 
      left_join(tbl(pool, "batch_peddars") %>% select("batch_id" = id, tails, date)) %>%
      filter(date > "2024-06-01") %>%
      data.frame() 
    bitten = ifelse(mm$tails>0,"Bitten", "Not Bitten")
    risk = factor(mm$name, levels = c("tempo","rattlerow","mixed","singlesource","mixedsource"))
    zz = table(risk, bitten) %>% data.frame()
    var_r = nrow(zz)
    zz_bitten = zz[1:(var_r/2),c(1,3)] %>% rename("bitten" = Freq)
    final = cbind(zz_bitten, "not bitten" = zz[(var_r/2 + 1):var_r,3])
    final
  })
  
  
  
  output$edit_BN_table = DT::renderDT({
    input$addBN_Btn
    validate(
      need(input$products_pharmacy != "" & input$chbx_addBN == T, "if you want to add/edit batch number or its expiry or price \n check add/edit batch number and select a product")
    )
    var_product = input$products_pharmacy
    wds_product = suppressWarnings(tbl(pool, "products"))  %>% select(product, id) %>% filter(product == var_product)
    wds_BN = suppressWarnings(tbl(pool, "batchNumbers")) %>% select(id, product_id, batch_number, price, expiry, retired) #%>% rename("product_id" = id)
    wds_BN_complete = wds_BN %>% 
      inner_join(wds_product, by = c("product_id" = "id")) %>%
      select(-product_id, -product) %>%
      data.frame()
    datatable(wds_BN_complete, editable = T, rownames = F, caption = paste0("batch numbers for ", input$products_pharmacy, " click on cell to edit, date must be yyyy-mm-dd and setting retired to 1 retires that batch number"))
  }, escape = FALSE, selection = 'single', rownames = FALSE)
  
  observeEvent(input$edit_BN_table_cell_edit, {
    row  <- input$edit_BN_table_cell_edit$row
    clmn <- input$edit_BN_table_cell_edit$col
    var_product = input$products_pharmacy
    wds_product = suppressWarnings(tbl(pool, "products"))  %>% select(product, id) %>% filter(product == var_product)
    wds_BN = suppressWarnings(tbl(pool, "batchNumbers")) %>% select(id, product_id, batch_number, price, expiry, retired) #%>% rename("product_id" = id)
    wds_BN_complete = wds_BN %>% 
      inner_join(wds_product, by = c("product_id" = "id")) %>%
      select(-product_id, -product) %>%
      data.frame()
    var_id = wds_BN_complete[row,1]
    var_column = names(wds_BN_complete)[clmn+1]
    if (clmn > 0) {
    conn <- poolCheckout(pool)
    sql = paste0('UPDATE batchNumbers set ', var_column, ' = "', input$edit_BN_table_cell_edit$value, '" WHERE id = ', var_id)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    }
  })
  
  observeEvent(input$approveScript,{
    shinyjs::show("addScript")
    var_row = as.numeric(input$script_table_rows_selected)
    var_id = prepareScripts(var_approved = 0) %>% slice(var_row) %>% pull(ref_id)
    conn <- poolCheckout(pool)
    sql = paste0('UPDATE scripts_peddars set approved = 1, meta = ', input$cbx_inFeedMeta,', disease = "', input$disease_script, '", approved_by = "',reactiveValuesToList(res_auth)$user,'" WHERE ref_id = ', var_id)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    output$script_table = spitOutScriptTable(0.0)
    output$script_table2 = spitOutScriptTable(1,0)
    
    updateSelectInput(session, "disease_script", selected = "")
    },ignoreInit = TRUE)
  
  observeEvent(input$refreshTables,{
    output$script_table = spitOutScriptTable(0,0)
    output$script_table2 = spitOutScriptTable(1,0)
    output$script_table3 = spitOutScriptTable(1,1,TRUE)
  },ignoreInit = TRUE)

  observeEvent(input$mailScript,{
    var_row = as.numeric(input$script_table2_rows_selected)
    #wds_scripts = prepareScripts()
    var_id = prepareScripts(var_approved = 1) %>% slice(var_row) %>% pull(ref_id)
    conn <- poolCheckout(pool)
    sql = paste0('UPDATE scripts_peddars set mailed = 1, mailed_by = "',reactiveValuesToList(res_auth)$user,'"WHERE ref_id = ', var_id)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    output$script_table = spitOutScriptTable(0,0)
    output$script_table2 = spitOutScriptTable(1,0)
    output$script_table3 = spitOutScriptTable(1,1,TRUE)
  },ignoreInit = TRUE)
  
  
  
  

  
  
  updateAfterAddFarm = function () {
    mm = reactive(suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name))
    nn = reactive(c("",suppressWarnings(tbl(pool, "products")) %>% pull(product)))
    oo = reactive(c(suppressWarnings(tbl(pool, "keeper")) %>% pull(keeper)))
    updateSelectInput(session, inputId = "farms_qvr",choices = mm())
    #updateSelectInput(session, inputId = "farms_BPHS",choices = mm)
    updateSelectInput(session, inputId = "farms_script",choices = mm())
    updateSelectInput(session, inputId = "farms_pharmacy",choices = mm())
    updateSelectInput(session, inputId = "products_pharmacy",choices = nn())
    updateSelectInput(session, inputId = "infeed_script",choices = c("",suppressWarnings(tbl(pool, "inFeed")) %>% pull(product)))
    updateSelectInput(session,"sb_feed", choices = c("",suppressWarnings(tbl(pool, "feedList")) %>% pull(feed)))
    updateSelectInput(session, inputId = "product_prescription",choices = nn())    #updateCheckboxGroupButtons(session, "cbgVaccSchedule1",choiceValues = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(gilts == T) %>% data.frame() %>% pull(id))
    updateSelectInput(session, inputId = "farms_fieldsman",choices = mm())
    updateSelectInput(session, inputId = "farms_source2",choices = mm())
    updateRadioButtons(session, inputId = "rbtn_keeper",choices = oo(), selected = "peddars", inline = TRUE)
    #selectInput("farms_fieldsman","farm pigs delivered to",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name), multiple = TRUE),
    #selectInput("farms_source2","source farm",c("",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name)), selected = NULL),
  }
  
  observeEvent(input$updateLists,{
    updateAfterAddFarm()
    #### addhere
  })
  
  
  observeEvent(input$addFarm,{
    ##req(credentials()$user_auth)
    wds_farmList = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars")
    farmList <- wds_farmList %>% pull(name)
    slapList <- wds_farmList %>% pull(slap_mark)
    # check not already there
    # add a farm where no farm exists
      if ((nchar(input$addFarmName) > 2) & (!input$addSlapMark %in% slapList) & (!input$addFarmName %in% farmList) & (nchar(input$addSlapMark) > 4)) {
        conn <- poolCheckout(pool)
        sql = paste0("INSERT INTO farmList (name, slap_mark, postcode, vet_code) VALUES ('",input$addFarmName,"', '",input$addSlapMark, "', '",input$addEircode, "','Peddars')")
        dbSendQuery(conn, sql)
        poolReturn(conn)
        updateAfterAddFarm()
        dt1_search <- reactive({
          input$farm_table_state$search$search
        })
        #print(dt1_search()
        output$farm_table = spitOutFarmTable()
        updateSearch(proxyFarmList, keywords = list(global = dt1_search()))
      }
  },ignoreInit = TRUE)
  
  
  var_visitID = reactive({
    if (length(input$visits) > 0) {
    wds_VHP = prepareVHP()
    #wds_VHP$visit_id[wds_VHP$id == input$visits]
    wds_VHP = wds_VHP %>% filter(id == input$visits) %>% select(visit_id)
    wds_VHP
    }
  })
 
  # VHP
  observeEvent (input$goButton1,{
    observe({invalidateLater(6000, session)
      if (isolate(input$panelly) =='VHP') {
      saveVHP()
      }
    })
  })
   
  observeEvent (input$goButton5,{
    if (input$panelly =='ARP') {
      invalidateLater(60000, session)
      #visits = wds_visits
      if (!is.null(isolate(input$visits))){
        if(isolate(input$visits != "")) {
          if (!is.null(isolate(input$report_ARP))) {
            conn <- poolCheckout(pool)
            sql = paste0("UPDATE visit_reports set laboratory = '",isolate(input$report_ARP),"' WHERE visit_id = ", isolate(var_visitID()))
            dbSendQuery(conn,sql)
            poolReturn(conn)
          }
        }
      }
    }
  }, ignoreInit = F) 
  
  
  observeEvent (input$goButton15,{
    if (input$panelly =='TBR') {
      invalidateLater(60000, session)
      #visits = wds_visits
      if (!is.null(isolate(input$visits))){
        if(isolate(input$visits != "")) {
          if (!is.null(isolate(input$report_ARP))) {
            conn <- poolCheckout(pool)
            sql = paste0("UPDATE visit_reports set Medication = '",isolate(input$report_TBR),"' WHERE visit_id = ", isolate(var_visitID()))
            dbSendQuery(conn,sql)
            poolReturn(conn)
          }
        }
      }
    }
  }, ignoreInit = F) 
  

  # AIMs

  # Visits
  observeEvent(input$goButton,{
    invalidateLater(60000, session)
    if (input$addVisit) {
      ### tally
      var_farmID = getFarmID(isolate(input$farms_qvr))
      already = tbl(pool,"visits") %>% collect() %>% filter(farm_id == var_farmID, date == input$visit_Date, type == input$rbtn_Visit_Type) %>% tally() %>% pull(n)
      ### wds_visits
      if (already == 0) {
        #if (sum(apply(select(visits,2,3,4),1,function(x) all(x%in%c(wds_farmList[wds_farmList$name == input$farms_qvr,"farm_id"][1],input$visit_Date,input$rbtn_Visit_Type)))) == 0) {
        #toBeAdded = data.frame(t(c(wds_farmList[wds_farmList$name == input$farms_qvr,"farm_id"][1],as.character(input$visit_Date), input$rbtn_Visit_Type)), row.names = NULL)
        if (length(input$investigating_veterinarian) > 0) {
          toBeAdded = data.frame("farm_id" = var_farmID, "date" = input$visit_Date, "type" = input$rbtn_Visit_Type, vet = input$investigating_veterinarian)
          } else {
          toBeAdded = data.frame("farm_id" = var_farmID, "date" = input$visit_Date, "type" = input$rbtn_Visit_Type)
        }
        #names(toBeAdded) = c("farm_id","date","type")
        dbWriteTable(pool, name = 'visits', value = toBeAdded, overwrite = FALSE, append = TRUE, row.names = FALSE)
        #dbClearResult(con)
        conn <- poolCheckout(pool)
        var_visitID <- dbGetQuery(conn, "select last_insert_id();")[1,1]
        id <- data.frame("visit_id" = var_visitID, row.names = NULL)
        dbWriteTable(pool, name = 'visit_reports', value = id, overwrite = FALSE, append = TRUE, row.names = FALSE)
        #dbDisconnect(con)
        poolReturn(conn)
        #wds_VHP = prepareVHP()
        #values[["wds_VHP"]] = data.frame(wds_VHP, row.names = NULL)
        var_selected = prepareVHP() %>% filter(visit_id == var_visitID) %>% pull(id)
        var_choices = prepareVHP() %>% filter(farm_id == var_farmID) %>% pull(id)
        #updateSelectInput(session, inputId = "visits",choices=rev(as.character(na.omit(wds_VHP$id[wds_VHP$name == input$farms_qvr[1]]))),selected = wds_VHP[wds_VHP$visit_id == as.integer(id[1,1]),"id"])
        #updateSelectInput(session, inputId = "visits",choices=rev(var_choices),selected = var_selected)
        #print(visits)
        updateSelectInput(session, inputId = "visits",choices=rev(var_choices))
        updateCheckboxInput(session, "addVisit",value =  FALSE)
      }
    }
    },ignoreInit = F)

  plot_height=reactive({
    length(input$diseases)
  })
  
  plot_length=reactive({
    length(input$sections)
  })
    
  getVarHeight <- function() {
    return((0.375 + (7*plot_height())/8) * 220)
    }
    
  getVarWidth <- function() {
    return((plot_length() * 200)+200)
  }
  

  observeEvent(input$insert_newsLetter,{
    xx = data.frame(suppressWarnings(tbl(pool, "standardSystems")), row.names = NULL)
    add_report = xx[as.numeric(input$newsLetter_rows_selected),"MainBody"]
    valueX = paste0(input$report, "\n", add_report) 
    updateTextAreaInput(session, "report", value = valueX)
    #output$newsLetter = DT::renderDT(xx, rownames= FALSE)
  }, ignoreInit = T)


  observeEvent(input$farms_script,{
    updateNumericInput(
      session = session,
      inputId = "pigNumbers_script",
      value = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% filter(name == local(input$farms_script)) %>% pull(spaces)
    )
  })

    
    observe({
      if (length(input$visits) != "0") {
        if (input$visits != "") {
          shinyjs::show("goButton5")
        } else {
          shinyjs::hide("goButton5")
        }
        }
      })
    
      observe({
      if (length(input$deleteSale) != "0") {
        if (length(input$field_report_best_rows_selected) != 0) {
          shinyjs::show("deleteSale")
        } else {
          shinyjs::hide("deleteSale")
        } 
      } else {
        shinyjs::hide("deleteSale")
      }
      })
      #####hide
      observe({
        if (length(input$cbxDeliverElsewhere > 0)) {
        if (input$cbxDeliverElsewhere == T) {
            shinyjs::show("farms_script_delivery")
        } else {
          shinyjs::hide("farms_script_delivery")
        }
        }
      })
    
    observeEvent(input$visits,{
      #wds_report = prepareVHP() %>% select(id, laboratory) %>% filter(id == input$visits) %>% pull(laboratory)
      updateTextAreaInput(session, "report", value = prepareVHP() %>% select(id, report) %>% filter(id == input$visits) %>% pull(report))
      updateTextAreaInput(session, "report_ARP", value = prepareVHP() %>% select(id, laboratory) %>% filter(id == input$visits) %>% pull(laboratory))
      updateTextAreaInput(session, "reportAPs", value = prepareVHP() %>% select(id, input_actions1) %>% filter(id == input$visits) %>% pull(input_actions1))
      updateTextAreaInput(session, "report_TBR", value = prepareVHP() %>% select(id, Medication) %>% filter(id == input$visits) %>% pull(Medication))
      
      #updateTextAreaInput(session, "report_BPHS", value = prepareVHP() %>% select(id, BPHS) %>% filter(id == input$visits) %>% pull(BPHS))
      })
  

  observeEvent(input$deleteFarmButton,{
    delete_id = makeLastReported() %>% slice(as.numeric(input$table_LastReported_rows_selected)) %>% pull(examination_id)
    if (length(delete_id) > 0) {
      showModal(modalDialog(
        title = "Delete examinations",
        paste0("You are about to permanently delete examination ", delete_id ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton("ok10", "OK",style = "color:white;background-color: red;")
        )
      ))
      observeEvent(input$ok10,{
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("DELETE FROM examinations WHERE examination_id = ", delete_id))
        poolReturn(conn)
        output$table_LastReported = DT::renderDT({
          makeLastReported()
        },selection = 'single',rownames= FALSE)
        removeModal()
      },ignoreInit = TRUE)
    }
  },ignoreInit = TRUE)
  
  observeEvent(input$deleteScriptButton,{
      delete_id = prepareScripts() %>% slice(as.numeric(input$script_table_rows_selected)) %>% pull(id)
      if (length(delete_id) > 0) {
        isolate ({ 
        showModal(modalDialog(
        title = "Delete Script",
        paste0("You are about to permanently delete part script ", delete_id ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton("ok11", "OK",style = "color:white;background-color: red;")
        )
      ))
      })
        
      observeEvent(input$ok11,{
        isolate({
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("DELETE FROM scripts_peddars WHERE id = ", delete_id))
        poolReturn(conn)
        output$script_table = spitOutScriptTable(0,0)
        removeModal()
        shinyjs::show("addScript")
        })
      },ignoreInit = TRUE)
      }
  },ignoreInit = TRUE) 
  
  observeEvent(input$deleteScriptButton2,{
    delete_id = prepareScripts(1,1) %>% slice(as.numeric(input$script_table3_rows_selected)) %>% pull(ref_id)
    if (length(delete_id) > 0) {
      showModal(modalDialog(
        title = "Delete Script",
        paste0("You are about to permanently delete script ", delete_id ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton("ok12", "OK",style = "color:white;background-color: red;")
        )
      ))
      observeEvent(input$ok12,{
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("DELETE FROM scripts_peddars WHERE ref_id = ", delete_id))
        poolReturn(conn)
        output$script_table3 = spitOutScriptTable(1,1,TRUE)
        removeModal()
      },ignoreInit = TRUE)
    }
  },ignoreInit = TRUE) 
  
  
  
  
  observeEvent(input$resolveScript,{
    var_id = prepareScripts(1,1) %>% slice(as.numeric(input$script_table3_rows_selected)) %>% pull(ref_id)
    var_resolution = input$resolution_script
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("UPDATE scripts_peddars SET resolution = '", var_resolution, "' WHERE id =  ", var_id))
        poolReturn(conn)
        dt1_search <- reactive({
          input$script_table3_state$search$search
        })
        #print(dt1_search()
        output$script_table3 = spitOutScriptTable(1,1,TRUE)
        updateSearch(proxyScriptTable3, keywords = list(global = dt1_search()))
        removeModal()
      },ignoreInit = TRUE)
  
  
  
  #############################
  #new bit for tails


  
  
  
  
  
  
  
  
  
  
  
  
  
  makeLastReported = function () {
    if (input$chbx_last_abattoir == TRUE) {
      xx = suppressWarnings(prepareAIMs(var_comments = T, var_normal =input$chbx_normal)) %>% filter(Country %in% local(input$country_analysis)) %>% data.frame()
      xx = xx %>% mutate (DateAssessed = as.character(DateAssessed)) %>% mutate(AvEP = round(AvEP,2))
      if (!is.null(isolate(input$quarters_BPHS))) {
        xx = xx %>% filter(quarters %in% isolate(input$quarters_BPHS)) %>% ungroup() %>% select(examination_id,name, slap_mark, DateAssessed, AvEP, EP0, pigs, comments, Country) %>% mutate("EP_negative" = as.logical(EP0)) %>% select(-EP0) %>% arrange(desc(examination_id))
      } else {
        xx = xx %>% filter(DateAssessed == as.character(isolate(input$visit_Date))) %>% ungroup() %>% select(examination_id,name, slap_mark, DateAssessed, AvEP,  EP0, pigs, comments, Country) %>% mutate("EP_negative" = as.logical(EP0)) %>% select(-EP0) %>% arrange(desc(examination_id))
      }
      return(xx)
    }
  }
  

  
  observeEvent(input$softDeleteFarmButton,{
    delete_id = isolate({makeLastReported() %>% slice(as.numeric(input$table_LastReported_rows_selected)) %>% pull(examination_id)})
    if (length(delete_id) > 0) {
      showModal(modalDialog(
        title = "Delete examinations",
        paste0("you are about to soft delete examination ", delete_id, " this currently does nothing" ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("ok15", "OK")
        )
      ))
      observeEvent(input$ok15,{
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("UPDATE examinations set deleted = 1 WHERE examination_id = ", delete_id))
        poolReturn(conn)
        output$table_LastReported = DT::renderDT({
          makeLastReported()
        },selection = 'single',rownames= FALSE)
        removeModal()
      }, ignoreInit = TRUE)
    }
  },ignoreInit = TRUE) 
  

  
  observeEvent(input$add_newsLetter,{    
    var_newsLetter = data.frame(t(c("Title" = input$title_newsLetter, "Tags" =input$tags_newsLetter, "MainBody" = input$report_newsLetter)))
    dbWriteTable(pool, name = 'standardSystems', value = var_newsLetter, overwrite = FALSE, append = TRUE, row.names = FALSE)
    output$newsLetter = DT::renderDT(data.frame(suppressWarnings(tbl(pool, "standardSystems"))), rownames= FALSE)
    }, ignoreInit = TRUE)
  
  observeEvent(input$delete_newsLetter,{
    xx = data.frame(suppressWarnings(tbl(pool, "standardSystems")), row.names = NULL)
    #xx = xx[-as.numeric(input$newsLetter_rows_selected),]
    conn <- poolCheckout(pool)
    delete_id = xx[as.numeric(input$newsLetter_rows_selected),"id"]
    #xx = xx %>% filter(id != delete_id)
    #rownames(xx) = 1:nrow(xx)
    dbSendQuery(conn, paste0("DELETE FROM standardSystems WHERE id = ", delete_id))
    poolReturn(conn)
    #values[["wds_standardSystems"]] = suppressWarnings(tbl(pool, "standardSystems")) %>% data.frame()
    output$newsLetter = DT::renderDT(data.frame(suppressWarnings(tbl(pool, "standardSystems"))), rownames= FALSE)
    #write.csv(xx,"standardSystems.csv",row.names = FALSE)
    #drop_upload('standardSystems.csv',dest = "csvs4VHPs",dtoken = readRDS("droptoken.rds"))
  }, ignoreInit = TRUE)

  
  observeEvent(input$deleteStaff,{
    var_farmID = getFarmID(input$farms_qvr)
    delete_id = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID, current == TRUE) %>% select(id, staff_name, training) %>% data.frame() %>% slice(input$training_row_last_clicked) %>% pull(id)
    conn <- poolCheckout(pool)
    sql = paste0("UPDATE staff set current = FALSE WHERE id = ", delete_id)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    output$training = DT::renderDT({
      mm = suppressWarnings(tbl(pool, "staff")) %>% filter(farm_id == var_farmID, current == TRUE) %>% select(id, staff_name, training) %>% data.frame() %>% mutate(training = gsub("\\|",", ",training))
      mm
    })
  },ignoreInit = TRUE)
  

  createLink <- function(val, var_name) {
    sprintf(paste0('<a href="', URLdecode(val),'" target="_blank">', var_name ,'</a>'))
  }
  

  observeEvent(input$searchBtn,{
    ##req(credentials()$user_auth)
    v_aim = input$searchTextBox
    output$searchResultsTable = isolate(renderDT({
      ##req(credentials()$user_auth)
      if (v_aim == "") {
        mm = generatevisitSearchResults() %>% select(-type) %>% arrange(desc(visit_id))
      } else {
      mm = generatevisitSearchResults() %>% select(-type) %>% filter(str_detect(report, v_aim)) %>% arrange(desc(visit_id))
      }
      mm},selection = 'single',rownames = FALSE, colnames=c("visit id", "farm name", "visit date", "report"),
      caption = htmltools::tags$caption(
        style = 'caption-side: top; text-align: left; color:black; font-weight: bold; font-size: 18px;',
        "Report search results"),
      filter = 'top',
      options = list(language = list("search" = "highlight text:"),
                    searchHighlight = TRUE,
                    scrollY = 700,
                    paging = FALSE,
                    autoWidth = TRUE,
                    columnDefs = list(list( targets = 3, width = '600px')),
                    scrollX = TRUE,
                    initComplete = JS("function(settings, json) {",
                                       "$(this.api().table().header()).css({'background-color': '#000', 
                                       'color': '#fff'});","}"
                                       )
                     ))
      )
    },ignoreInit = TRUE)
  
  observeEvent(input$deleteVisit,{
    #print(deleteVisit("searchResultsTable"))
    #var_deleteID = deleteVisit ("searchResultsTable")
    sql = paste0("
                 SELECT t3.name, t1.visit_id, t1.report  
                 FROM visit_reports t1  
                 INNER JOIN visits t2 on t2.visit_id = t1.visit_id 
                 INNER JOIN farmList t3 on t2.farm_id = t3.farm_id 
                 ORDER BY visit_id DESC")
    deleteVisit("searchResultsTable",sql,input$searchTextBox,generatevisitSearchResults,"Report search results")
    },ignoreInit = TRUE)
  
  observeEvent(input$deleteVisit2,{
    #print(deleteVisit("searchResultsTable"))
    #var_deleteID = deleteVisit ("searchResultsTable")
    sql = sprintf("
                  SELECT t2.visit_id, t1.name, t2.date,
                  t2.type
                  FROM farmList t1 
                  INNER JOIN visits t2 on t2.farm_id = t1.farm_id
                  LEFT JOIN invoices_new t3 ON t3.visit_id = t2.visit_id
                  WHERE t3.id IS NULL
                  ORDER BY visit_id DESC"
    ) 
    
    deleteVisit("ToDo",sql,"",generateToDo,"visits not invoiced")
  },ignoreInit = TRUE)
  
  
#########  
# help boxes
  
# add action points
  
  observeEvent(input$help1, {
    showModal(modalDialog(
      title = "Print movements and AB usage",
      "To print of AB usage, check 'script report for Jim' check box below.
      Select a vet and choose farm as Peddars Office in the side panel, a 
      download button will then appear just above the selected vet.
      Select dates below. Remember its selecting from the first of the month and 
      up to but not including the first of the month so Q1 will be Jan - Apr.
      The click download"
    ))
  },ignoreInit = TRUE)

  observeEvent(input$help2, {
    var3 = "seven"
    showModal(modalDialog(
      title = "Delete examinations",
      paste0("Click on examination in examinations list, then click on delete examination.   ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help3, {
    var3 = "seven"
    showModal(modalDialog(
      title = "Add farms and change farm names",
      HTML("Add a farm name and slap mark into dialog boxes 
            above, if slap exists name will be updated, if name 
            exisits slap will be updated, if none exisit farm will be 
            added. 
            <br> <br> 
            Farm details can be transfered across from farm detail table on main 
            page. Select farm and click transfer. Then edit text boxes as required.
            <br> <br>
            Slap must be at least 5 characters long, farm must be at 
            least 3 characters long
            <br> <br>
            To add eircode enter matching farm name and slap, best to use transfer then click add farm"
           )))
  },ignoreInit = TRUE)
  
  observeEvent(input$help4, {
    showModal(modalDialog(
      title = "Add submission",
      HTML("A submission needs to be added to the farm so reports can be added. A visit must be selected this identifies the date, the veterinarian field must alo be selected. Fill in the boxes below to identify the lab and provide a brief description for easy retrieval. Once boxes are filled in click on generate submission. <br> <br> Note: a submission form for the lab and an invoice for Louise can be generated by selecting the appropriate radio button and clicking download")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help5, {
    showModal(modalDialog(
      title = "Delete submission",
      HTML("Select the submission on the list of submissions for the farm click delete submission")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help6, {
    showModal(modalDialog(
      title = "Add report",
      HTML("Select a submission from list immediately above, fill in the details below including the hyperlink and then clicking add report. The link to the report will be seen by selecting the submission above and clicking reports below. The name will appear next to the reports button and will be the name you have given it below.
          <br> <br>
          The hyperlink value must be changed from 0 to 1
          <br> <br>
          To obtain the hyperlink add report to dropbox then find the file, right click and selct copy link then paste below
           <br> <br>
          To delete a report highlight on table below click delete
           ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help7, {
    showModal(modalDialog(
      title = "Add slaughter report",
      HTML("The data must be uploaded from file upload at bottom of this section. The file uploaded must be a csv and of the correct structure.
           <br> <br>
           The uploaded file will be added to the database once the above button is clicked. Individual pig data is called mine and sumarised data is called pauls.
           <br> <br>
           It is a good idea to check the uploaded file. Sorting columns, will expose blank cells that aren't supposed to be, or characters that should be numbers.
           <br> <br>
           The examinations added will apear in the 'see abattoir reports of today or quarter selected' section (make sure check box is selected). Once added, click Calculate button on main page for day report.
           <br> <br>
           Once added, examinations can be deleted from the 'see abattoir reports of today or quarter selected' section. Note: this table can be refreshed by unchecking and then checking check box.
           ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help8, {
    showModal(modalDialog(
      title = "Add report",
      HTML("select visit you want to duplicate
            <br>
            select date and type          
            <br>
            click duplicate button           
           ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help9, {
    showModal(modalDialog(
      title = "Search and delete visits",
      HTML("Type a search phrase into box to left, click search all visits with the search phrase in the report will be displayed in descending visit id 
            number. Note: visit ids are added incrementally so the most recent reports will generally have the highest visit id. Searching a blank space 
            will bring up all reports except empty reports.
          <br>
          <br>
          Searches can be refined by ordering the columns or searching accross all columns with the table search box.  Searching on phrase then refining by farm is very useful)          
          <br>
          <br>
          To delete a visit click on in in the search window and then click delete.           
          ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help11, {
    showModal(modalDialog(
      title = "Complete QVV forms",
      HTML("Select farm in farm for veterinary health plan box
          <br>
          <br>
          Pre load fields from previous visit with pre_load botton, date  will be filled from the date visit box. And then make necessay changes
          <br>
          <br>
          Upload to database with upload button, vet and farmer must agree to conditions. Once uploaded check or uncheck and check include qvr button. Table should appear with all qvrs for that farm select desired one and press download button          
          ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help10, {
    showModal(modalDialog(
      title = "Sales data",
      HTML("Check sales check box.           
            <br>
            <br>
            A product and quarter(s) must be selected for all tables. When tables are summarising specific farm data, select a farm. The first table just
            gives list of farms that have purchased a product and how much, you needn't select a farm. Second table gives dates of purchase
            for a particular farm, farm must be selected.
            <br>
            <br>
            Remember farm must have an account number associated with it to find the sales, also remember you add the account number
            to the farm in 'farm for veterinary health plan'.
            ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help12, {
    showModal(modalDialog(
      title = "Invoicing",
      HTML("Check invoice check box.           
            <br>
            <br>
            Select visit from visitis not invoiced box. Click transfer button twice with at least 3 second delay between..
            Fill in fee, comments and decide if to be charged. 
            Select all farms belonging to that company and calculate free visits.
            <br>
            <br>
            ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help15, {
    showModal(modalDialog(
      title = "Adding and selecting visits",
      HTML("Check include VHP check box if you want to include.           
            <br>
            <br>
        Select a vet from drop down box, select a farm from dropdown box. If you wish to record a new visit, select a visit 
        date if not today, check add consultation checkbox, select type of visit. There should be an add visit button now 
        showing, click that. Report details can be entered into the report dialog box. To save report click save at any stage.
        Note. Return twice for a new paragraph, avoid question marks, quotation marks and euro signs 
            <br>
            <br>
            ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help16, {
    showModal(modalDialog(
      title = "Adding mortality and grouping batches",
      HTML("Selecting a fieldsman on the fieldsman box on the fieldsman tab will
            limit batches displayed and printed to those on that fieldsman's farms it is not
            necessarry but usually convenient.
            <br>
            <br>
            create a group, check `group pigs` check box, select batches on table these will appear on the `batches selected` table to the list 
            check a batch has not been selected accidently. Click create group, it will add a new group number to all
            selected batches if none have a group. If one or more is already in a group
            and there is only one group in all the selected farms, this group number will be added to all the batches
            without a group number. If the selected farms belong to more than one group, `create group` will fail.
            After forming groups uncheck `group pigs` check box, this will speed up adding 
            mortality, comments etc., considerably.
            <br>
            <br>
            To add a comment to a batch click where the comment should be and a box will appear, delete everything in this 
            box and write comment.
            <br>
            <br>
            To add mortality to a group or batch click where mortality should be and enter total mortality for that group. 
            That mortality will then be divided amongst all batches in the group weighted by pig numbers. If the batch isn't 
            in a group mortality will just be added to that batch. Mortality as a percentage can now be added this way.
            To add say 1 percent to a group click into the percentage cell of one member of the group. This will add 1 percent mortality to 
            all batches in the group on the server. Please note when you click out of the cell locally it will appear as 100 percent. However
            the values on the server are correct and `refresh` will repopulate with the correct data. 
            <br>
            <br>
            adding groups, mortality, comments and percentages will not appear in the table untill you refresh. The data has 
            been added to the database but you wont see that it has untill you refresh.
            <br>
            <br>
            Check include field report check box  on fieldsman tab and click download button above it, if you want a written report.           
            <br>
            <br>
            When a batch is no longer current change the 1 to 0 in the current column. To delete a batch, check include deleted batches
            checkbox this will make deleted batches and the deleted column visible. Change 0 to one in the deleted baches column. Or alternatively 
            highlight the batches to be closed (limit to a group) and click close. You will not be allowed to close a batch if the mortality and
            sales match arrivals. Eitheradd remained to mortality or change pigs arrived.
            <br>
            <br>
            To Delete a batch highlight batch and click delete.
            <br>
            <br>
            When a batch is added through agrosoft that fact will be added to comments. If a batch already there is updated through agrosoft that
            will also be added to comments. If the batch was deleted it will be resurrected.
            <br>
            <br>
            ")))
  },ignoreInit = TRUE)

  observeEvent(input$help13, {
    showModal(modalDialog(
      title = "Events",
      HTML("Adding an event helps monitor response to vaccine changes etc, on AIMs.            
            <br>
            <br>
            Select farm on farm list above. Adjust date, add title for event, click add event.
            <br>
            <br>
            Events can be deleted on Abattoir surveillence page.           
            <br>
            <br>
            ")))
  },ignoreInit = TRUE)
  
  observeEvent(input$help14, {
    showModal(modalDialog(
      title = "Biocheck",
      HTML("Ensure your name is selected in investigating veterinarian.            
            <br>
            <br>
            Select farm on farm list above. Click add biocheck. List below will be updated.
            <br>
            <br>
            Number will be unique for agrihealth. If everybody registers the farm here then the invoices will be easier to track.
            <br>
            <br>
             To delete a biocheck select biocheck below and  click delete.
            <br>
            <br>
            ")))
  },ignoreInit = TRUE)
  
  
  ### BPHS  #########################################################################################################################
  
  whatFile = function () {
    inFile <- input$file1
    if (!is.null(inFile)) {
      wds1 = read.csv(inFile$datapath, stringsAsFactors = F)
      if (sum(names(wds1) %in% c("slap_mark",	"DateAssessed",	"EP",	"PL",	"PC",	"retained",	"MS",	"PPC",	"PPA", "Viral",	"Multiple.Abcesses",	"Individual.Comments",	"Vet.Practice",	"abattoir"))
          == 14) {
        return("myBPHS")
      } else if (sum(names(wds1) %in% c("slap_mark",	"DateAssessed",	"EPT",	"EP15",	"AvEP",	"PL1",	"PL2",	"PC",	"retained",	"MS",	"PPC",	"PPA",	"tail",	"Viral",	"PD",	"Individual.Comments",	"Vet.Practice",	"abattoir",	"pigs"))
                 == 19) {
        return("paulsBPHS") 
      } else if (sum(names(wds1) %in% c("slap_mark", "salmonella", "date"))) {
        return("salmonella")       
      } else {
        return("none")
      }
    }
    return("none")
  }
  
  observeEvent(input$addEvent,{
    var_Table = generateFarmTable()
    var_farmID = var_Table[input$farm_table_rows_selected,"farm_id"]
    var_date = input$eventDate
    var_event = input$eventDescr
    wds_event= data.frame(var_farmID, var_date, var_event)
    names(wds_event) = c("farm_id", "date", "event")
    dbWriteTable(pool, name = 'farm_events', value = wds_event, overwrite = FALSE, append = TRUE, row.names = FALSE)
  },ignoreInit = TRUE)
  
  #output$deleteExaminationButton <- renderUI({
    #validate(
     # need(reactiveValuesToList(res_auth)$admin, "admin password needed"),
     # need(!is.null(input$table_LastReported_rows_selected), "choose examination")
    #)    
    #actionButton("deleteExaminationButton", "Delete Examination", style = "color:white;background-color: orange;")
  #})
  
  
  
  
  
  
  
  output$deleteEventButton <- renderUI({
    validate(
      need(reactiveValuesToList(res_auth)$admin, "admin password needed"),
      need(input$chbx_addEvent == T, "")
    )    
    actionButton ('deleteEvent','delete', style = "color:white;background-color: orange;")
  })
  
  output$recalculateEvent <- renderUI({
    validate(
      need(input$chbx_addEvent == T, "")
    )    
    actionButton ('recalculateEvent', 'recalculate')
  })
  
  #output$softDeleteExaminationButton <- renderUI({
    #validate(
      #need(reactiveValuesToList(res_auth)$admin == TRUE, "admin password needed"),
      #need(!is.null(input$table_LastReported_rows_selected), "choose examination")
    #) 
    #actionButton("softDeleteFarmButton", "Soft Delete Examination")
  #})
  
  #output$table_LastReported = DT::renderDataTable({
    #input$import_BPHS_Pauls
    #input$import_BPHS
    #input$deleteFarmButton
    #input$chbx_last_abattoir
    #if (input$chbx_last_abattoir == TRUE) {
      #makeLastReported()
    #}
  #}, selection = 'single', rownames= FALSE)
  
  #output$btn_importBPHS = renderUI({
   # if (whatFile() == "myBPHS") {
   #   actionButton("import_BPHS", HTML("import into <br/> database"), style = "color:white;background-color: blue; height:50px;
      #                  width:75px;
       #                 font-size: 10px;")
    #} else if (whatFile() == "paulsBPHS") {
     # actionButton("import_BPHS_Pauls", "pauls", style = "color:white;background-color: blue;")
    #} else
      #actionButton("import_nothing", "no data uploaded")
 # })
  
  #### country
  #output$country = renderUI({
   # if (whatFile() == "myBPHS") {
    #  selectInput(
     #   "country","",
     #   choices = c("EIRE","UK"))
   # } else if (whatFile() == "paulsBPHS") {
    #  selectInput(
     #   "country","",
     #   choices = c("EIRE","UK"))
    #} else
    #  actionButton("import_nothing", "no data uploaded")
 # })
  
  
  convertToGroup <- function(x, addDate = TRUE) {
    inFile <- input$file1
    if (!is.null(inFile)) {
      wdsFoo = read.csv(inFile$datapath, stringsAsFactors = F)
      x = data.frame(x, row.names = NULL)
      if (names(wdsFoo)[3] == "date2") {
        mm = tbl(pool, "farmList") %>% select(name, slap_mark) %>% data.frame()
        for (i in 1:nrow(mm)) {
          #wdsFoo = wdsFoo %>% mutate(name = ifelse(name == mm$slap_mark[i], mm$name[i], name))
          wdsFoo[wdsFoo$name == mm$slap_mark[i],"name"] = mm$name[i]
        }
        #wdsFoo = left_join(wdsFoo, mm, )
        #wdsFoo = wdsFoo %>% mutate(name = ifelse(name %in% mm$slap_mark, mm[mm$slap_mark == name, "name"][1],name))
        x = merge(x,wdsFoo, by = "name")
        var_filter = (x$DateAssessed > as.Date(as.character(x$date1))) & (x$DateAssessed < as.Date(as.character(x$date2)))
        x = x[var_filter,]
        x = ungroup(x) %>% select(-date1, -date2)
      } else if (names(wdsFoo)[3] != "date2") {
        var_b = abbreviate(x$name, minlength=12)
        if (addDate == TRUE) {
          x$group = paste(var_b, format(as.Date(x$DateAssessed), "%d%b%y"), sep = " ")
        } else {
          x$group = var_b  
        }
      }
    } else if (is.null(inFile)){
      var_b = abbreviate(x$name, minlength=12)
      if (addDate == TRUE) {
        x$group = paste(var_b, "\n",format(as.Date(x$DateAssessed), "%d%b%y"), sep = " ")
      } else {
        x$group = var_b  
      }
    }
    x$group = factor(x$group, levels = unique(x$group[order(x$name,as.character(x$DateAssessed))],ordered=TRUE))
    return(x)
  }
  
  output$IainsOrPauls <- renderText({
    if (whatFile() == "myBPHS") {
      paste("Add imported individual", "pig data to database", sep="\n")
    } else if (whatFile() == "paulsBPHS") {
      paste("Add imported summary", "data to database", sep="\n")
    } else {
      ""
    }
  })
  
  output$Iains <- renderText({
    paste("Add imported individual", "pig data to database", sep="\n")
  })
  
  output$Pauls <- renderText({
    paste("Add imported summary", "data to database", sep="\n")
  })
  
  observeEvent(input$EP0,{
    conn <- poolCheckout(pool)
    var_table = makeLastReported()
    var_examinationID = as.numeric(var_table[input$table_LastReported_rows_selected,"examination_id"])
    #var_comments = suppressWarnings(tbl(pool, "HealthStatus")) %>% filter (slap_mark == var_slapMark) %>% pull(Comments)
    sql = paste0('UPDATE examinations set EP0 = 1 WHERE examination_id = ', var_examinationID)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    output$table_LastReported = DT::renderDataTable({
      makeLastReported()
    },selection = 'single',rownames= FALSE)
  }) 
  
  observeEvent(input$changeCountry,{
    conn <- poolCheckout(pool)
    var_table = makeLastReported()
    var_examinationID = as.numeric(var_table[input$table_LastReported_rows_selected,"examination_id"])
    #var_comments = suppressWarnings(tbl(pool, "HealthStatus")) %>% filter (slap_mark == var_slapMark) %>% pull(Comments)
    sql = paste0("UPDATE examinations set country = '", input$country, "' WHERE examination_id = ", var_examinationID)
    dbSendQuery(conn, sql)
    poolReturn(conn)
    output$table_LastReported = DT::renderDataTable({
      makeLastReported()
    },selection = 'single',rownames= FALSE)
  })
  
  output$fileUploaded <- reactive({
    return(var_group() == TRUE)
  })
  
  
  saveAIMs <- function() { 
    #visits = wds_visits
    if (length(isolate(input$visits)) > 0){
      if(isolate(input$visits) != "") {
        if (!is.null(isolate(input$report_BPHS))) {
          sql = paste0('UPDATE visit_reports set BPHS = "',isolate(input$report_BPHS),'" WHERE visit_id = ', isolate(var_visitID()))
          conn <- poolCheckout(pool)
          dbEscapeStrings(conn,sql)
          dbSendQuery(conn,sql)
          poolReturn(conn)
          output$lastUpdated2 = renderText({
            paste("last saved ", format(Sys.time(), "%H:%M:%S",tz="GMT"))
          })
        }
      }
    }
  } 
  
  observeEvent(input$goButton2,{
    observe({invalidateLater(6000, session)
      if (isolate(input$panelly) =='BPHS') {
        #visits = wds_visits
        saveAIMs()
      }
    })
  }, ignoreInit = F) 
  
  #output$btn_saveAIMs = renderUI({
   # validate(
    #  need(input$visits != "", "")
    #)
    #actionButton("goButton2", "Save")
  #})
  
  var_group = reactive ({
    inFile = input$file1
    if (!is.null(inFile)) {
      wdsFoo = read.csv(inFile$datapath)
      if (colnames(wdsFoo)[3] == "date2") {
        return(TRUE)
      } else {
        return(FALSE)
      }
    } else {
      return(FALSE)
    }
  })
  
  observeEvent(input$deleteExaminationButton,{
    req(reactiveValuesToList(res_auth)$admin == TRUE)
    delete_id = makeLastReported() %>% slice(as.numeric(input$table_LastReported_rows_selected)) %>% pull(examination_id)
    if (length(delete_id) > 0) {
      showModal(modalDialog(
        title = "Delete examinations",
        paste0("You are about to permanently delete examination ", delete_id ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton("ok", "OK",style = "color:white;background-color: red;")
        )
      ))
      observeEvent(input$ok,{
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("DELETE FROM examinations WHERE examination_id = ", delete_id))
        poolReturn(conn)
        output$table_LastReported = DT::renderDataTable({
          makeLastReported()
        },selection = 'single',rownames= FALSE)
        removeModal()
      },ignoreInit = TRUE)
    }
  },ignoreInit = TRUE)
  
  observeEvent(input$softDeleteFarmButton,{
    req(reactiveValuesToList(res_auth)$admin == TRUE)
    delete_id = isolate({makeLastReported() %>% slice(as.numeric(input$table_LastReported_rows_selected)) %>% pull(examination_id)})
    
    if (length(delete_id) > 0) {
      showModal(modalDialog(
        title = "Delete examinations",
        paste0("you are about to soft delete examination ", delete_id, " this currently does nothing" ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("ok", "OK")
        )
      ))
      observeEvent(input$ok,{
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("UPDATE examinations set deleted = 1 WHERE examination_id = ", delete_id))
        poolReturn(conn)
        output$table_LastReported = DT::renderDataTable({
          makeLastReported()
        },selection = 'single',rownames= FALSE)
        removeModal()
      }, ignoreInit = TRUE)
    }
  },ignoreInit = TRUE) 
  
  observeEvent(input$deleteFarmButton,{
    req(reactiveValuesToList(res_auth)$admin == TRUE)
    delete_id = makeLastReported() %>% slice(as.numeric(input$table_LastReported_rows_selected)) %>% pull(examination_id)
    if (length(delete_id) > 0) {
      showModal(modalDialog(
        title = "Delete examinations",
        paste0("You are about to permanently delete examination ", delete_id ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton("ok", "OK",style = "color:white;background-color: red;")
        )
      ))
      
      observeEvent(input$ok,{
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("DELETE FROM examinations WHERE examination_id = ", delete_id))
        poolReturn(conn)
        output$table_LastReported = DT::renderDataTable({
          makeLastReported()
        },selection = 'single',rownames= FALSE)
        removeModal()
      },ignoreInit = TRUE)
    }
  },ignoreInit = TRUE)
  
  plot_height2=reactive({
    isolate(length(input$diseases_BPHS))
  })
  
  getVarHeight2 <- function() {
    return((0.475 + (7*plot_height2())/8) * 220)
  }
  
  observeEvent(input$update_BPHSSelect,{
    inFile = input$file1
    if (!is.null(inFile)) {
      wdsFoo = read.csv(inFile$datapath)
      wdsFoo = data.frame(wdsFoo, row.names = NULL)
      farms = tbl(pool, "farmList") %>% select(slap_mark, name) %>% data.frame()
      farms = farms[farms$name %in% wdsFoo$name|farms$slap_mark %in% wdsFoo$name,"name"]
      if ("name" %in% names(wdsFoo)) {
        updateSelectInput(session, "farms_BPHS",
                          selected = unique(farms))
      }
    }
  }, ignoreInit = TRUE)
  
  makeLastReported = function () {
    if (input$chbx_last_abattoir == TRUE) {
      xx = suppressWarnings(prepareAIMs(var_comments = T, var_normal =input$chbx_normal)) %>% filter(Country %in% local(input$country_analysis)) %>% data.frame()
      xx = xx %>% mutate (DateAssessed = as.character(DateAssessed)) %>% mutate(AvEP = round(AvEP,2))
      if (!is.null(isolate(input$quarters_BPHS))) {
        xx = xx %>% filter(quarters %in% isolate(input$quarters_BPHS)) %>% ungroup() %>% select(examination_id,name, slap_mark, DateAssessed, AvEP, EP0, pigs, comments, Country) %>% mutate("EP_negative" = as.logical(EP0)) %>% select(-EP0) %>% arrange(desc(examination_id))
      } else {
        xx = xx %>% filter(DateAssessed == as.character(isolate(input$visit_Date))) %>% ungroup() %>% select(examination_id,name, slap_mark, DateAssessed, AvEP,  EP0, pigs, comments, Country) %>% mutate("EP_negative" = as.logical(EP0)) %>% select(-EP0) %>% arrange(desc(examination_id))
      }
      return(xx)
    }
  }
  
  observeEvent(input$calculate_HTS,{
    #req(reactiveValuesToList(res_auth)$admin == TRUE)
    validate(
      need ((length(input$farms_BPHS != 0 ) & (length(input$quarters_BPHS) != 0) & length(input$diseases_BPHS != 0)),"")
    )
    if (input$include_BPHS_plot || input$include_BPHS_pleurisy ||input$include_BPHS_density || input$include_BPHS_table ||input$include_BPHS_benchmark || input$include_BPHS_Timeline) {
      wdsMonthTotals = suppressWarnings(prepareAIMs(var_normal = input$chbx_normal, var_EP0 = input$chbx_removeEP)) %>% filter(Country %in% local(input$country_analysis))
      wds_plot_BPHS_date = wdsMonthTotals %>% data.frame() %>% ungroup() %>% filter(as.character(DateAssessed) >= input$population_BPHS[1], as.character(DateAssessed) <= input$population_BPHS[2]) %>% select(name, quarters, DateAssessed,ProportionPL, ProportionEP, ProportionPC, ProportionEP10, ProportionAPP, retained, ProportionMS, ProportionViral, AvEP, ProportionPL2) #%>% 
      wds_plot_BPHS_date = wds_plot_BPHS_date[order(as.character(wds_plot_BPHS_date$DateAssessed)),] %>%
        mutate(quarters = factor(quarters,levels = unique(quarters), ordered = TRUE))
      wds_plot_BPHS_melt_date = melt(wds_plot_BPHS_date, id.vars = c("name", "quarters","DateAssessed"))

    }
    output$plot_BPHS = renderPlot({
      #req(reactiveValuesToList(res_auth)$admin == TRUE)
      ####### Boxplot
      input$include_BPHS_plot
      isolate({
        if (isolate(input$include_BPHS_plot==TRUE)) {
          isolate(validate(
            need(input$farms_BPHS!= "", "Please select a farm"),
            need(input$quarters_BPHS!= "", "Please select a quarter"),
            need(input$diseases_BPHS!= "", "Please select a disease")
          ))
          wds_plot_BPHS_melt_date = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable %in% input$diseases_BPHS,]
          wds_plot_BPHS_melt_date$variable = factor(wds_plot_BPHS_melt_date$variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP"), ordered = T)
          wds_point = isolate(wds_plot_BPHS_melt_date %>% filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS))
          wds_point = data.frame(wds_point, row.names = NULL)
          wds_point = convertToGroup(wds_point)
          wds_mean = select(wds_point, group, variable, value ) %>% group_by(group,variable) %>% summarise(value = mean(value, na.rm=TRUE))
          
          ggZ = ggplot(wds_plot_BPHS_melt_date[!(wds_plot_BPHS_melt_date$variable %in% c("Av MP","proportion grade 2 pleurisy")),], aes(x=variable, y= value)) +
            geom_boxplot(outlier.size=0) +
            ggtitle(bquote('Abattoir surveillence '~ scores^{1} ~ .("")))  +
            labs(x="",y="percentage", colour = "") +
            scale_colour_brewer(palette="Set1") +
            theme(axis.text.x = element_text(angle = -45,hjust=0), legend.position = "top") +
            guides(colour = guide_legend(nrow = 2)) 
          
          if (var_group() != TRUE) {
            ggZ = ggZ + 
              geom_jitter(data = wds_point[!(wds_point$variable %in% c("Av MP","proportion grade 2 pleurisy")),],aes(x=variable,y=value, colour = group), size = 3.5, height = 0, width = 0.2)
          } else if (input$rbtn_includeMean == "scores") {
            ggZ = ggZ + 
              geom_jitter(data = wds_point[!(wds_point$variable %in% c("Av MP","proportion grade 2 pleurisy")),], aes(x=variable,y=value, colour = group), size = 3.5, height = 0, width = 0.2) 
          } else if (input$rbtn_includeMean == "mean") {
            ggZ = ggZ  +
              geom_segment(data = droplevels(wds_mean[!(wds_mean$variable %in% c("Av MP","proportion grade 2 pleurisy")),]), aes(y = value, yend = value, x = as.numeric(variable)-0.5, xend = as.numeric(variable)+0.5, colour = group))
          } else if (input$rbtn_includeMean == "mean and scores") {
            ggZ = ggZ + 
              geom_jitter(data = wds_point[!(wds_point$variable %in% c("Av MP","proportion grade 2 pleurisy")),],aes(x=variable,y=value, colour = group), size = 3.5, height = 0, width = 0.2) +
              geom_segment(data = droplevels(wds_mean[!(wds_mean$variable %in% c("Av MP","proportion grade 2 pleurisy")),]), aes(y = value, yend = value, x = as.numeric(variable)-0.5, xend = as.numeric(variable)+0.5, colour = group))
          }
          if ("AvEP" %in% isolate(input$diseases_BPHS)) {
            if (var_group() != TRUE || (var_group() == TRUE & input$rbtn_includeMean == "scores")) {
              gAvEP = ggplot(wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",], aes(x=variable, y= value)) + 
                geom_boxplot(outlier.size=0) + 
                geom_jitter(data = wds_point[wds_point$variable == "Av MP",], aes(x=variable,y=value, colour = group), size = 3.5, height = 0, width = 0.2) + 
                scale_colour_brewer(palette="Set1") + 
                theme(axis.text.x = element_text(angle = -45,hjust=0), legend.position = "top") + 
                labs(x="",y="", colour = "") + 
                ggtitle("Av MP score") + 
                guides(colour = FALSE) + 
                theme(plot.title = element_text(size = rel(0.8), vjust = 1))
            } else {
              if (input$rbtn_includeMean == "mean") {
                gAvEP = ggplot(wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",], aes(x=variable, y= value)) + geom_boxplot(outlier.size=0) + 
                  geom_segment(data = droplevels(wds_mean[wds_mean$variable == "Av MP",]), aes(y = value, yend = value, x = as.numeric(variable)-0.5, xend = as.numeric(variable)+0.5, colour = group)) +
                  scale_colour_brewer(palette="Set1") + 
                  theme(axis.text.x = element_text(angle = -45,hjust=0), legend.position = "top") + 
                  labs(x="",y="", colour = "") + 
                  ggtitle("Av MP score") + 
                  guides(colour = FALSE) + 
                  theme(plot.title = element_text(size = rel(0.8), vjust = 1))
              } else if (input$rbtn_includeMean == "mean and scores") {
                gAvEP = ggplot(wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",], aes(x=variable, y= value)) +
                  geom_boxplot(outlier.size=0) + 
                  geom_jitter(data = wds_point[wds_point$variable == "Av MP",], aes(x=variable,y=value, colour = group), size = 3.5, height = 0, width = 0.2) +
                  geom_segment(data = droplevels(wds_mean[wds_mean$variable == "Av MP",]), aes(y = value, yend = value, x = as.numeric(variable)-0.5, xend = as.numeric(variable)+0.5, colour = group)) +
                  scale_colour_brewer(palette="Set1") + 
                  theme(axis.text.x = element_text(angle = -45,hjust=0), legend.position = "top") + 
                  labs(x="",y="", colour = "") + 
                  ggtitle("Av MP score") + 
                  guides(colour = FALSE) + 
                  theme(plot.title = element_text(size = rel(0.8), vjust = 1), strip.text.y = element_text(size = 13), strip.background = element_rect(fill = "light blue"),axis.text.x = element_text(angle = -45,hjust=0, size = 11))
              }
            }
            grid.arrange(ggZ, gAvEP, ncol = 4, 
                         layout_matrix = rbind(c(1,1,1,NA), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2),c(1,1,1,NA)))
          } else {
            print(ggZ)
          }
          output$downloadPlot1 <- downloadHandler (
            filename =  "MyShinyPlot.png",
            content = function(file) {
              if ("AvEP" %in% isolate(input$diseases_BPHS)) {
                ggsave(file, plot = grid.arrange(ggZ, gAvEP, ncol = 4, 
                                                 layout_matrix = rbind(c(1,1,1,NA), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2), c(1,1,1,2),c(1,1,1,NA))), device = "png")
              } else {
                ggsave(file, plot = ggZ, device = "png")
              }
            }
          )
        }
      })
    })
    
    output$plot_BPHS5 = renderPlot({
      #req(reactiveValuesToList(res_auth)$admin == TRUE)
      ####### Pleurisy
      isolate({
        if (input$include_BPHS_pleurisy == TRUE) {
          validate(
            need(input$farms_BPHS!= "", "Please select a farm"),
            need(input$quarters_BPHS!= "", "Please select a quarter")
          )
          wds_plot_BPHS_melt_date$variable = factor(wds_plot_BPHS_melt_date$variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP"), ordered = T)
          wds_plot_BPHS_melt_date$quarters = factor(wds_plot_BPHS_melt_date$quarters, levels = unique(wds_plot_BPHS_melt_date$quarters[order(as.character(wds_plot_BPHS_melt_date$DateAssessed))]),ordered = TRUE)
          wds_point = wds_plot_BPHS_melt_date %>% filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS & variable %in% c("pleurisy","proportion grade 2 pleurisy","retained"))
          wds_point = data.frame(wds_point, row.names = NULL)
          wds_point[wds_point$variable == "pleurisy",]$value = wds_point[wds_point$variable == "pleurisy",]$value + wds_point[wds_point$variable == "retained",]$value
          wds_point[wds_point$variable == "proportion grade 2 pleurisy",]$value = wds_point[wds_point$variable == "proportion grade 2 pleurisy",]$value + wds_point[wds_point$variable == "retained",]$value
          wds_point$severity = 3
          wds_point$severity[wds_point$variable == "proportion grade 2 pleurisy"] = 2
          wds_point$severity[wds_point$variable == "pleurisy"] = 1
          #wds_point$value[wds_point$variable = "pleurisy"] = wds_point$value[wds_point$variable = "retained"] + wds_point$value[wds_point$variable = "pleurisy"] - wds_point$value[wds_point$variable = "proportion grade 2 pleurisy"]
          wds_point3 = wds_point[wds_point$variable == "pleurisy",]
          wds_point3$severity = wds_point3$value
          wds_point3[,"severity"] = 0
          wds_point3[,"value"] = 1
          wds_point2 = rbind(wds_point,wds_point3, make.row.names = FALSE)
          rm(wds_point3)
          wds_point2$severity = factor(wds_point2$severity,labels = c("no pleurisy", "grade 1", "grade 2", "lungs retained"))
          wds_point2$variable = "pleurisy"
          #vName = wds_point2[,"name"]
          wds_point2[,"name"] = factor(wds_point2[,"name"], levels = unique(wds_point2[,"name"]), labels =  abbreviate(unique(wds_point2[,"name"]), minlength=12))
          gPL2 = ggplot(wds_point2, aes(x=variable, y= value, group = DateAssessed, fill = severity, alpha = severity)) + 
            theme_bw() + 
            geom_bar(stat = "identity", position = "dodge", colour = "red") + 
            facet_grid(name~quarters, scales = "fixed") + 
            labs(title = "Severity of pleurisy seen", subtitle = "severity of pleurisy seen, divided into quarters then individual dates within the quarter") +
            scale_fill_manual(values = c("white","black","black","black")) + 
            scale_alpha_manual(values = c(0,0.2,0.6,1)) +
            theme(axis.title.x=element_blank(),axis.text.x=element_blank(),axis.ticks.x=element_blank()) + 
            labs(y = "breakdown of pleurisy") + 
            theme(legend.key = element_rect(colour = "white"), strip.text.y = element_text(size = 13), strip.background = element_rect(fill = "light blue")) + 
            theme(plot.subtitle = element_text(face="italic", color="dark blue"), plot.caption = element_text(face="italic", color="dark blue")) #+
          #theme(strip.text.x = element_text(text = function(x) abbreviate(x, minlength=10)))
          print(gPL2)
        }
        output$downloadPlot5 <- downloadHandler(
          filename =  'MyShinyPlot_Pleurisy.png',
          content = function(file) {
            ggsave(file, plot = gPL2, device = "png")
          }
        )
      })
    })
    
    output$plot_BPHS4 = renderPlot({
      #req(reactiveValuesToList(res_auth)$admin == TRUE)
      ###### Density
      input$include_BPHS_density
      isolate({
        if (input$include_BPHS_density==TRUE) {
          validate(
            need(input$farms_BPHS!= "", "Please select a farm"),
            need(input$quarters_BPHS!= "", "Please select a quarter"),
            need(input$diseases_BPHS!= "", "Please select a disease")
          )
          wds_plot_BPHS_melt_date = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable %in% input$diseases_BPHS,]
          wds_plot_BPHS_melt_date$variable = factor(wds_plot_BPHS_melt_date$variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP"), ordered = T)          
          wds_point = wds_plot_BPHS_melt_date %>% filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS)
          wds_plot_BPHS_melt_date= data.frame(wds_plot_BPHS_melt_date, row.names = NULL)
          ggZ = ggplot(data = wds_plot_BPHS_melt_date, aes(x=value)) + geom_density() + geom_vline(data = wds_point, aes(xintercept = value, colour = quarters), show.legend = TRUE) + facet_grid(variable~., scales = "free") + scale_colour_brewer(palette="Set1")
          print(ggZ)
        }
        output$downloadPlot4 <- downloadHandler(
          filename =  'MyShinyPlot_Dens.png',
          content = function(file) {
            ggsave(file, plot = ggZ, device = "png")
          }
        )
      })
    })
    
    output$table_BPHS = DT::renderDataTable({
      #req(reactiveValuesToList(res_auth)$admin==TRUE)
      if (input$include_BPHS_table==TRUE) {
        isolate({
          validate(
            need(input$quarters_BPHS!= "", "Please select a quarter")
          )
          if (length(input$farms_BPHS) > 0) { 
            wds_table_BPHS = wds_plot_BPHS_date %>% 
              filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS) %>% 
              select(-ProportionViral)
          } else {
            wds_table_BPHS = wds_plot_BPHS_date %>% 
              filter(quarters %in% input$quarters_BPHS) %>% 
              select(-ProportionViral)
          }
          #setnames(wds_table_BPHS,1:8,c("farm","quarter","date.","pleurisy", "MP", "pericarditis", "severe MP", "APP"))
          wds_table_BPHS = data.frame(wds_table_BPHS, row.names = NULL)
          wds_table_BPHS[,4:11] = round(wds_table_BPHS[,4:11],digits = 3)
          wds_table_BPHS[,c(5,7,11)][is.na(wds_table_BPHS$MP),] = "neg"
          wds_table_BPHS[,!(colnames(wds_table_BPHS) %in% c("quarter"))]
          
        })
      }
    },rownames= FALSE)
    
    # Benchmark
    # geom_col
    output$plot_BPHS2 = renderPlot({
      #req(reactiveValuesToList(res_auth)$admin == TRUE)
      
      fmt_dcimals <- function(decimals=0){
        function(x) format(x,nsmall = decimals,scientific = FALSE)
      }
      input$include_BPHS_benchmark
      input$recalculateEvent
      input$chbx_groupByQuarters
      isolate({
        ####### Benchmark
        if (input$include_BPHS_benchmark==TRUE) {
          isolate(validate(
            need(input$farms_BPHS!= "", "Please select a farm"),
            need(input$quarters_BPHS!= "", "Please select a quarter"),
            need(input$diseases_BPHS!= "", "Please select a disease")
          ))
          # add group
          if (length(input$diseases_BPHS) >1) {
            wds_plot_BPHS_mean = data.frame(wds_plot_BPHS_date, row.names = NULL)[,input$diseases_BPHS] %>% 
              summarise_all(funs(mean(., na.rm = TRUE)))
            wds_plot_BPHS_mean_melt = data.frame(melt(wds_plot_BPHS_mean, measure.vars = input$diseases_BPHS))
          } else {
            wds_plot_BPHS_mean = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS],na.rm = TRUE)
            wds_plot_BPHS_mean_melt = data.frame("variable" = input$diseases_BPHS, value = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS]),na.rm = TRUE , row.names = NULL)
          }
          
          # now have a pure molten dataframe variable diseases and values
          # convert variable to factor
          wds_plot_BPHS_mean_melt$variable = droplevels(factor(wds_plot_BPHS_mean_melt$variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP"), ordered = T))
          wds_plot_BPHS_date = arrange(wds_plot_BPHS_date, DateAssessed)
          # add a grouping variable which is farm or group of farms imported 
          wds_plot_BPHS_date = convertToGroup(wds_plot_BPHS_date, input$chbx_groupByQuarters)
          validate(
            need(sum(as.numeric(wds_plot_BPHS_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,input$diseases_BPHS)) > 0,"select a valid farm and quarter")
          )
          # find max for each disease    
          df_max = ungroup(wds_plot_BPHS_date) %>% 
            filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS) %>% 
            select(match(input$diseases_BPHS,names(wds_plot_BPHS_date))) %>% 
            melt(measure.vars = input$diseases_BPHS) %>% 
            group_by(variable) %>% 
            summarise_all(funs(max(., na.rm = TRUE)))
          names(df_max)[2] = "Max"
          dat = ungroup(wds_plot_BPHS_date) %>% filter(name %in% input$farms_BPHS & quarters %in% input$quarters_BPHS) %>% 
            group_by(group, quarters) %>% 
            select(group, quarters, match(input$diseases_BPHS,names(wds_plot_BPHS_date))) %>%
            summarise_all(funs(mean(., na.rm = TRUE))) %>% 
            # melt 
            melt(id.vars = c("group","quarters")) %>%
            # add in maxwhich is also molten
            left_join(df_max, by = "variable") %>%
            mutate(variable = droplevels(factor(variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP"), ordered = T))) %>%
            mutate(group = factor(group)) %>%
            mutate(quarters = droplevels(factor(quarters, levels = levels(wds_plot_BPHS_date$quarters), ordered = TRUE)))
          #dat$quarters = droplevels(factor(dat$quarters, levels = levels(wds_plot_BPHS_date$quarters), ordered = TRUE))
          #dat[is.na(dat)] = 0
          dat.all = rbind(dat, cbind(expand.grid(group=levels(dat$group), quarters=levels(dat$quarters), variable=levels(dat$variable)), value=NA, Max = NA, row.names = NULL), make.row.names = FALSE)
          #dat.all = expand(dat,group,quarters,variable)
          dat.all$group = factor(dat.all[,"group"], levels = unique(dat.all[,"group"]))
          #dat.all = dat
          #str_sub("Rsdrr,Andrsn \n 08Feb18", -7,-1)
          convert_to_date = function (x) {
            as.Date(str_sub(x, -7,-1), "%d%B%y")
          }
          wds_plot_BPHS_date = wdsMonthTotals %>% data.frame() %>% mutate(quarters = factor(quarters,levels = unique(quarters[order(as.character(DateAssessed))]), ordered = TRUE))
          wds_plot_BPHS_melt_date = melt(wds_plot_BPHS_date, id.vars = c("name", "quarters","DateAssessed"))
          # add group 
          if (length(input$diseases_BPHS) >1) {
            wds_plot_BPHS_mean = data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS] %>% summarise_each(funs(mean(., na.rm = TRUE)))
            wds_plot_BPHS_mean_melt = data.frame(melt(wds_plot_BPHS_mean))
          } else {
            wds_plot_BPHS_mean = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS],na.rm = TRUE)
            wds_plot_BPHS_mean_melt = data.frame("variable" = input$diseases_BPHS, value = mean(data.frame(wds_plot_BPHS_date)[,input$diseases_BPHS]),na.rm = TRUE)
          }
          wds_plot_BPHS_mean_melt$variable = droplevels(factor(wds_plot_BPHS_mean_melt$variable, levels = c("ProportionPL","ProportionPL2", "ProportionPC","ProportionAPP","retained","ProportionMS","ProportionViral", "ProportionEP", "ProportionEP10","AvEP"), labels = c("pleurisy","severe pleurisy", "pericarditis", "APP", "retained", "LWS","Scared", "MP", "severe MP","Av MP"), ordered = TRUE))
          wds_plot_BPHS_date = arrange(wds_plot_BPHS_date, DateAssessed)
          wds_plot_BPHS_date = convertToGroup(wds_plot_BPHS_date, input$chbx_groupByQuarters)
          if (length(input$diseases_BPHS) >1) {
            df_max = melt(data.frame(wds_plot_BPHS_date)[wds_plot_BPHS_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,input$diseases_BPHS] %>% summarise_each(funs(max(., na.rm = TRUE))))
          } else {
            df_max = data.frame("variable" = input$diseases_BPHS, "value" = max(data.frame(wds_plot_BPHS_date)[wds_plot_BPHS_melt_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,input$diseases_BPHS],na.rm = TRUE))  
          }
          wds_plot_BPHS_mean_farm = wds_plot_BPHS_date[wds_plot_BPHS_date$name %in% input$farms_BPHS & wds_plot_BPHS_date$quarters %in% input$quarters_BPHS,] %>% 
            group_by(group, quarters) %>%
            summarise_each(funs(mean(., na.rm = TRUE)))
          wds_plot_BPHS_mean_farm = wds_plot_BPHS_mean_farm %>% arrange(desc(DateAssessed))
          wds_plot_BPHS_mean_farm = wds_plot_BPHS_mean_farm[,c("group","quarters",input$diseases_BPHS)]
          dat = melt(wds_plot_BPHS_mean_farm, id.vars = c("group","quarters"))
          #df_max = melt(wds_plot_BPHS_max)
          names(df_max)[2] = "Max"
          dat = merge(dat,df_max)
          #dat = dat %>% arrange(desc(dat$quarters))
          dat$variable = droplevels(factor(dat$variable, levels = c("ProportionPL","ProportionPL2", "ProportionPC","ProportionAPP","retained","ProportionMS","ProportionViral", "ProportionEP", "ProportionEP10","AvEP"), labels = c("pleurisy","severe pleurisy", "pericarditis", "APP", "retained", "LWS","Scared", "MP", "severe MP","Av MP"), ordered = TRUE))
          #dat = dat %>% mutate(group = factor(group), ordered = TRUE)
          dat$group = factor(dat$group)
          dat$quarters = droplevels(factor(dat$quarters, levels = levels(wds_plot_BPHS_date$quarters), ordered = TRUE))
          #dat[is.na(dat)] = 0
          dat.all = rbind(dat, cbind(expand.grid(group=levels(dat$group), quarters=levels(dat$quarters), variable=levels(dat$variable)), value=NA, Max = NA))
          dat.all$group = factor(dat.all[,"group"], levels = unique(dat.all[,"group"]))
          convert_to_date = function (x) {
            as.Date(str_sub(x, -7,-1), "%d%B%y")
          }
          if (input$chbx_addEvent == T & !is.null(input$events_rows_selected)) {  
            mm = convert_to_date(str_sub(unique(dat.all$group), -7,-1))
            Farm = getFarmID(input$farms_BPHS)
            events = tbl(pool, "farm_events") %>% select(id, farm_id, date, event) %>% 
              filter (farm_id %in% Farm) %>% 
              data.frame() %>% arrange(desc(id)) %>% 
              mutate(date = as.Date(date)) %>%
              head()
            nn = events$date
            wtf = function (m,nn){vapply(m, function (x) {sum(sum(x>nn)+0.5)},1)}
            events$position = wtf(nn,mm)
            s = input$events_rows_selected
          }
          if ("AvEP" %in% input$diseases_BPHS) {
            legend_position = ifelse(length(input$diseases_BPHS)<2,"right","none")
            var_width = ifelse(length(unique(dat.all)) == 1,0.25,ifelse(length(unique(dat.all)) == 2,0.5,0.9))
            ggAv = ggplot(dat.all[dat.all$variable == "Av MP",], aes(x=group, y= value, group = quarters, fill = quarters, ymax = 1.2 * value, width = var_width)) + 
              geom_bar(stat="identity", position = "dodge",na.rm = TRUE) +
              scale_colour_brewer(palette="Set1") + labs(x="",y="score\n", colour = "") +
              #facet_grid(variable~.,scales = "free_y") +
              geom_hline(data=wds_plot_BPHS_mean_melt[wds_plot_BPHS_mean_melt$variable == "Av MP",],aes(yintercept=value),colour = "red") +
              geom_text(data=dat.all[dat.all$variable == "Av MP",],aes(x=group,y=value,label=round(value,2)),vjust=-0.5, position = position_dodge(0.9),size=3,angle = 45) +
              geom_rect(data = dat.all[dat.all$variable == "Av MP",], aes(xmin = as.numeric(group) - 0.5, xmax = as.numeric(group) + 0.5,
                                                                          ymin = 0, ymax = 1.2 * Max), colour = "black", alpha = 0)
            if (input$chbx_addEvent == T & !is.null(input$events_rows_selected)) { 
              ggAv = ggAv + geom_vline(data = events[s,], aes(xintercept = position, color = event), size = 1.8, lty = 2) +
                geom_label_repel(data = events[s,], aes(x = position, y = 0.2, label = event, colour = event),fill = NA, inherit.aes = FALSE)
            }  
            
            ggAv = ggAv + facet_grid(variable~.,scales = "free_y") +
              theme_bw() + guides(Fill = FALSE) +
              theme(strip.text.y = element_text(size = 13), strip.background = element_rect(fill = "light blue"),axis.text.x = element_text(angle = -30,hjust=0,vjust=1), legend.position = legend_position) + 
              labs(title ="") +
              guides(colour = (length(input$diseases_BPHS)) > 1) +
              theme(plot.caption = element_text(face="italic", color="dark blue")) + 
              scale_y_continuous(limits = c(0, NA), labels = fmt_dcimals(1))
          }
          wds_plot_BPHS_mean_melt = wds_plot_BPHS_mean_melt[wds_plot_BPHS_mean_melt$variable != "Av MP",]
          wds_plot_BPHS_mean_melt$variable = droplevels(wds_plot_BPHS_mean_melt$variable)
          dat.all = dat.all[dat.all$variable != "Av MP",]
          dat.all$variable = droplevels(dat.all$variable)  
          legend_position = ifelse(length(input$diseases_BPHS)<2,"right","none")
          legend_position = ifelse((length(input$diseases_BPHS)+length(input$quarters_BPHS))<3,"right","top")
          var_width = ifelse(length(unique(dat.all$group)) == 1,0.25,ifelse(length(unique(dat.all$group)) == 2,0.5,0.9))
          if (input$chbx_addEvent == T & !is.null(input$events_rows_selected)) { 
            events2 = events
            events2$variable = factor(levels(dat.all$variable)[1])
          } 
          #events2 = events
          #events2$variable = input$diseases_BPHS[input$diseases_BPHS!= "Av MP"][1]
          ggZ = ggplot(dat.all, aes(x=group, y= value, group = quarters, fill = quarters, ymax = 1.2 * value, width = var_width)) + 
            geom_bar(data = dat.all, stat="identity", position = "dodge",na.rm = TRUE) +
            facet_grid(variable~.,scales = "free_y") +
            geom_hline(data=wds_plot_BPHS_mean_melt,aes(yintercept=value),colour = "red") +
            geom_text(data=dat.all,aes(x=group,y=value,label=percent(round(value,2))),vjust=-0.5, position = position_dodge(0.9),size=3,angle = 45) +
            geom_rect(data = dat.all, aes(xmin = as.numeric(group) - 0.5, xmax = as.numeric(group) + 0.5,
                                          ymin = 0, ymax = 1.2 * Max), colour = "black", alpha = 0)
          
          if (input$chbx_addEvent == T & !is.null(input$events_rows_selected)) { 
            ggZ = ggZ + geom_vline(data = events[s,], aes(xintercept = position, color = event), size = 1.8, lty = 2, inherit.aes = FALSE) +
              geom_label_repel(data = events2[s,], aes(x = position, y = 0.5, label = event, colour = event),fill = NA, inherit.aes = FALSE)
          }
          ggZ = ggZ + scale_colour_brewer(palette="Set1") + labs(x="",y="", colour = "") +
            theme_bw() +
            theme(strip.text.y = element_text(size = 13), strip.background = element_rect(fill = "light blue"),axis.text.x = element_text(angle = -45,hjust=0), legend.position = legend_position) + 
            labs(title ="Abattoir scores\n",subtitle = paste("Abattoir scores for quarter indicated, the horizontal red line represents the mean \nabattoir scores from ",format(input$population_BPHS[1], format = "%b %Y"),  " to ", format(input$population_BPHS[2], format = "%b %Y"))) +
            theme(plot.subtitle = element_text(face="italic", color="dark blue"), plot.caption = element_text(face="italic", color="dark blue")) + 
            scale_y_continuous(limits = c(0, NA),labels = percent) #+
          #scale_x_discrete(breaks=unique(dat.all$group), labels=unique(dat.all$group))
          if ("AvEP" %in% input$diseases_BPHS) {
            bonus = ifelse(length(input$diseases_BPHS) <4,1,ifelse(length(input$diseases_BPHS) <7,2,3))
          } else {
            bonus = 0
          }
          var_total = 3*length(input$diseases_BPHS)+bonus
          b = matrix(rep(1, var_total*10),ncol=10)
          #b = matrix(rep(1, (length(input$diseases_BPHS))*20),ncol=20)
          b[(var_total-bonus):var_total,] = 2
          if ("AvEP" %in% input$diseases_BPHS) {
            ggZ = ggZ + theme(axis.text.x=element_blank())
            grid.arrange(ggZ, ggAv, ncol = 20, 
                         layout_matrix = b)
          } else {
            print(ggZ)
          }
        } 
        
        output$downloadPlot2 <- downloadHandler(
          filename =  'MyShinyPlot_BM.png',
          content = function(file) {
            ggsave(file, plot = ggZ, device = "png")
          }
        )
      })
    }, height = getVarHeight2)
    
    output$groupings_TL = renderUI({
      if (var_group() == TRUE) {
        checkboxGroupInput("groupings_TL", "Groupings", choices = c(unique(as.character(wdsFoo$group)), "industry"), selected = "industry")
      }
    })
    
    output$plot_BPHS3 = renderPlot({
      #req(reactiveValuesToList(res_auth)$admin == TRUE)
      ######## Timeline
      input$include_BPHS_Timeline
      input$recalculateEvent
      if (input$include_BPHS_Timeline==TRUE) {
        #validate(
        #need(input$farms_BPHS!= "", "Please select a farm")
        #)
        #validate(
        #need(input$quarters_BPHS!= "", "Please select a quarter")
        #)
        isolate(validate(
          need(input$diseases_BPHS!= "", "Please select a disease")
        ))
        wds_plot_BPHS_melt_date = isolate(droplevels(wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable %in% input$diseases_BPHS,]))
        wds_plot_BPHS_melt_date_point = isolate(convertToGroup(wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$name %in% input$farms_BPHS,], input$chbx_groupByQuarters))
        if (isolate(input$farms_BPHS != "")) {
          wds_plot_BPHS_melt_date = left_join(wds_plot_BPHS_melt_date,wds_plot_BPHS_melt_date_point)
        }
        wds_plot_BPHS_melt_date[,"variable"] = factor(wds_plot_BPHS_melt_date$variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP"), ordered = T)
        wds_plot_BPHS_melt_date_point[,"variable"] = factor(wds_plot_BPHS_melt_date_point$variable, levels = c("ProportionPL", "ProportionPC","ProportionAPP","retained","ProportionMS", "ProportionViral","ProportionPL2", "ProportionEP", "ProportionEP10", "AvEP"), labels = c("pleurisy", "pericarditis", "APP", "retained", "LWS","Scared","proportion grade 2 pleurisy", "MP", "severe MP", "Av MP"), ordered = T)
        if (var_group() == FALSE) {
          var_grouping = "name"
          my_farm = factor(wds_plot_BPHS_melt_date$name %in% isolate(input$farms_BPHS))
          levels(my_farm)  = c("industry","my farm")
          wds_plot_BPHS_melt_date$my_farm = my_farm
        } else {
          var_grouping = "group"
          wds_plot_BPHS_melt_date$group = as.character(wds_plot_BPHS_melt_date$group)
          wds_plot_BPHS_melt_date[is.na(wds_plot_BPHS_melt_date$group),]$group = "industry"
          wds_plot_BPHS_melt_date$my_farm = factor(wds_plot_BPHS_melt_date$group)
          wds_plot_BPHS_melt_date = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$group %in% input$groupings_TL,]
        }
        wds_plot_BPHS_melt_date = mutate(wds_plot_BPHS_melt_date,DateAssessed = as.Date(DateAssessed))
        wds_plot_BPHS_melt_date_point = mutate(wds_plot_BPHS_melt_date_point,DateAssessed = as.Date(DateAssessed))
        
        ### plot avEP graph
        if ("AvEP" %in% input$diseases_BPHS) {
          #wds_plot_BPHS_melt_date2 = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",]
          if (input$rbt_my_farm_smooth != "no mess") {
            ggAv = ggplot(data = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",], aes(x= DateAssessed, y = value)) + 
              geom_point(data = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",][wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",]$name %in% input$farms_BPHS,], aes(group = name, color = name, shape = name, fill = name)) +
              scale_shape_manual(values=c(21,2:4,21,2:4,21,2:4,21,2:4,21,2:4,21,2:4,21,2:4,21,2:4), label = function(x) abbreviate(x, minlength=10)) +
              scale_color_manual(values=c("red","red","red","red","dark green","dark green","dark green","dark green","blue","blue","blue","blue","black","black","black","black","pink","pink","pink","pink","light blue","light blue","light blue","light blue","red","red","red","red","dark green","dark green","dark green"), label=function(x) abbreviate(x, minlength=10))
          } else {
            ggAv = ggplot(data = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable == "Av MP",], aes(x= DateAssessed, y = value))
          }
          ##### refine
          ggAv = ggAv + labs(y=NULL, linetype = NULL, colour = NULL, shape = NULL) +
            scale_x_date(date_breaks = "3 months", date_labels = "%b %y") + labs(x = NULL) + facet_grid(variable~.,scales = "free_y") + 
            scale_y_continuous(limits = c(0, NA)) + 
            labs(title ="Average Mycoplasma") +
            guides(colour = (length(isolate(input$diseases_BPHS)) < 2)) +
            guides(shape = (length(isolate(input$diseases_BPHS)) < 2)) +
            guides(fill = F) +
            theme_bw() + 
            theme(legend.key = element_rect(colour = "white"), strip.text.y = element_text(size = 11), strip.background = element_rect(fill = "light blue"),axis.text.x = element_text(angle = -45,hjust=0, size = 8)) + 
            theme(plot.subtitle = element_text(face="italic", color="dark blue"), plot.caption = element_text(face="italic", color="dark blue"))
          if (input$rbt_my_farm_smooth != "discrete") {
            if (input$rbt_gam == "glm") {
              ggAv = ggAv + geom_smooth(aes(group=my_farm, linetype = my_farm), method = "glm", formula = y ~ ns(x,input$bendy2), se = input$chx_SE_Abattoir)
            } else {
              ggAv = ggAv + geom_smooth(aes(group=my_farm, linetype = my_farm), method = "gam", formula = y ~ s(x,k = input$bendy2), se = input$chx_SE_Abattoir)
              
            }
          } else if (input$rbt_my_farm_smooth == "discrete") {
            if (input$rbt_gam == "glm") {
              ggAv = ggAv + geom_smooth(data = wds_plot_BPHS_melt_date[(wds_plot_BPHS_melt_date$variable == "Av MP") & (wds_plot_BPHS_melt_date$my_farm != "my_farm"),], aes(group=1), method = "glm", formula = y ~ ns(x,input$bendy2), se = input$chx_SE_Abattoir)
            } else {
              ggAv = ggAv + geom_smooth(data = wds_plot_BPHS_melt_date[(wds_plot_BPHS_melt_date$variable == "Av MP") & (wds_plot_BPHS_melt_date$my_farm != "my_farm"),], aes(group=1), method = "gam", formula = y ~ s(x,k = input$bendy2), se = input$chx_SE_Abattoir)
            }
          }
          ###### add events
          if (input$chbx_addEvent == T & !is.null(isolate(input$events_rows_selected))) {
            Farm = getFarmID(isolate(input$farms_BPHS))
            events = tbl(pool, "farm_events") %>% 
              select(id, farm_id, date, event) %>% 
              filter (farm_id %in% Farm) %>% 
              data.frame() %>% arrange(desc(id)) %>%
              mutate(date = as.Date(date))
            s = isolate(input$events_rows_selected)
            ggAv = ggAv + geom_vline(data = events[s,], aes(xintercept = date, colour = event)) + geom_label_repel(data = events[s,], aes(x = date, y = 0.2, label = event, colour = event),fill = NA) +
              scale_colour_manual(values = c("red", "dark blue", "dark green", "black", "purple", "brown", "gray", "lime green")) + 
              guides(colour=FALSE)
          }
        } # end of plot avEP
        
        wds_plot_BPHS_melt_date = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$variable != "Av MP",]
        
        #remove points and lines
        if (input$rbt_my_farm_smooth != "no mess") {
          ggZ = ggplot(data = wds_plot_BPHS_melt_date, aes(x= DateAssessed, y = value)) + 
            geom_point(data = wds_plot_BPHS_melt_date_point[wds_plot_BPHS_melt_date_point$variable != "Av MP",], aes_string(group = var_grouping, color = var_grouping, shape = var_grouping)) +
            scale_shape_manual(values=c(1:4,1:4,1:4,1:4,1:4,1:4,1:4,1:4), label = function(x) abbreviate(x, minlength=10)) +
            scale_color_manual(values=c("red","red","red","red","dark green","dark green","dark green","dark green","blue","blue","blue","blue","black","black","black","black","pink","pink","pink","pink","light blue","light blue","light blue","light blue","red","red","red","red","dark green","dark green","dark green"), label=function(x) abbreviate(x, minlength=10)) +
            geom_line(data = wds_plot_BPHS_melt_date_point[wds_plot_BPHS_melt_date_point$variable != "Av MP",], aes(group = name), colour = "light blue", aes = 0.5)
        } else {
          ggZ = ggplot(data = wds_plot_BPHS_melt_date, aes(x= DateAssessed, y = value))
        }
        ggZ = ggZ + labs(y=NULL, linetype = NULL, colour = NULL, shape = NULL) +
          scale_x_date(date_breaks = "3 months", date_labels = "%b %y") + labs(x = NULL) + facet_grid(variable~.,scales = "free_y") + 
          scale_y_continuous(limits = c(0, NA),labels = percent) + 
          labs(title ="Percentage of lungs positive for Mycoplasma Hyopneumoniae over time\n",subtitle = paste("Mean scores from ",format(input$population_BPHS[1], format = "%b %Y"),  " to ", format(input$population_BPHS[2], format = "%b %Y"))) +
          theme_bw() + 
          theme(legend.key = element_rect(colour = "white"), strip.text.y = element_text(size = 11), strip.background = element_rect(fill = "light blue"),axis.text.x = element_text(angle = -45,hjust=0, size = 8)) + 
          theme(plot.subtitle = element_text(face="italic", color="dark blue"), plot.caption = element_text(face="italic", color="dark blue"))
        if (input$rbt_my_farm_smooth != "discrete") {
          if (input$rbt_gam == "glm") {
            ggZ = ggZ + geom_smooth(data = wds_plot_BPHS_melt_date, aes(group=my_farm, linetype = my_farm), method = "glm", formula = y ~ ns(x,input$bendy2), se = input$chx_SE_Abattoir)
          } else {
            ggZ = ggZ + geom_smooth(data = wds_plot_BPHS_melt_date, aes(group=my_farm, linetype = my_farm), method = "gam", formula = y ~ s(x,k = input$bendy2), se = input$chx_SE_Abattoir)
          }
        } else if (input$rbt_my_farm_smooth == "discrete") {
          if (input$rbt_gam == "glm") {
            ggZ = ggZ + geom_smooth(data = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$my_farm == "industry",], aes(group=1), method = "glm", formula = y ~ ns(x,input$bendy2), se = input$chx_SE_Abattoir)
          } else {
            ggZ = ggZ + geom_smooth(data = wds_plot_BPHS_melt_date[wds_plot_BPHS_melt_date$my_farm == "industry",], aes(group=1), method = "gam", formula = y ~ s(x,k = 2*input$bendy2), se = input$chx_SE_Abattoir)
          }
        }
        if (input$chbx_addEvent == T & !is.null(isolate(input$events_rows_selected))) {
          Farm = getFarmID(isolate(input$farms_BPHS))
          events = tbl(pool, "farm_events") %>% select(id, farm_id, date, event) %>% filter (farm_id %in% Farm) %>% data.frame() %>% arrange(desc(id)) %>% mutate(date = as.Date(date))
          s = isolate(input$events_rows_selected)
          #print(as.Date(events[s,"date"]))
          ggZ = ggZ + geom_vline(data = events[s,], aes(xintercept = date, colour = event)) + geom_label_repel(data = events[s,], aes(x = date, y = 0.2, label = event, colour = event),fill = NA) +
            scale_colour_manual(values = c("red", "dark blue", "dark green", "black", "purple", "brown", "gray", "lime green")) + 
            guides(colour=FALSE) + guides(shape=FALSE)
        }
        
        
        b = matrix(rep(1, (length(isolate(local(input$diseases_BPHS))))*20),ncol=20)
        b[(length(isolate(local(input$diseases_BPHS)))),] = 2
        if ("AvEP" %in% isolate(input$diseases_BPHS)) {
          ggZ = ggZ + theme(axis.text.x = element_blank())
          grid.arrange(ggZ, ggAv, ncol = 20, 
                       layout_matrix = b)
          #subplot(ggplotly(ggZ), ggplotly(ggAv), nrows = 2, shareX = TRUE, margin = 0.04, heights = c(0.7, 0.3))
        } else {
          print(ggZ)
        }
      }
      output$downloadPlot3 <- downloadHandler(
        filename =  'MyShinyPlot_TL.png',
        content = function(file) {
          ggsave(file, plot = grid.arrange(ggZ, ggAv, ncol = 20, 
                                           layout_matrix = b), device = "png")
        }
      )
    })
  },ignoreInit = TRUE)
  
  output$events = renderDataTable({
    if (input$chbx_addEvent) {
      if (!is.null(input$farms_BPHS)) {
        var_Farm = getFarmID(isolate(input$farms_BPHS))
        events = tbl(pool, "farm_events") %>% select(id, farm_id, date, event) %>% filter (farm_id == var_Farm) %>% collect() %>% arrange(desc(id))%>% data.frame()
        events
      }
    }
  }, rownames= FALSE)
  
  observeEvent(input$deleteEvent,{
    var_Farm = getFarmID(isolate(input$farms_BPHS))
    events = tbl(pool, "farm_events") %>% select(id, farm_id, date, event) %>% filter (farm_id == var_Farm) %>% data.frame() %>% arrange(desc(id))
    delete_id = as.integer(events[input$events_row_last_clicked,"id"])
    if (length(delete_id) > 0) {
      showModal(modalDialog(
        title = "Delete event",
        paste0("You are about to permanently delete event ", delete_id),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton("ok", "OK",style = "color:white;background-color: red;")
        )
      ))
      observeEvent(input$ok,{
        conn <- poolCheckout(pool)
        dbSendQuery(conn, paste0("DELETE FROM farm_events WHERE id = ", delete_id))
        poolReturn(conn)
        
        output$events = renderDataTable({
          if (input$chbx_addEvent) {
            var_Farm = getFarmID(isolate(input$farms_BPHS))
            events = tbl(pool, "farm_events") %>% select(id, farm_id, date, event) %>% filter (farm_id == var_Farm) %>% collect() %>% arrange(desc(id)) %>% data.frame()
            events
          }
        }, rownames= FALSE)
        removeModal()
      },ignoreInit = TRUE)
    }
  },ignoreInit = TRUE)
 
  
  ######## farmer
  
  #var_farms_farmer = reactive({
    #var_farm = input$farms_farmer
    #suppressWarnings(tbl(pool, "farmList")) %>% 
      #filter(name == var_farm) %>% 
      #select(name, farm_id) %>% 
      #left_join(tbl(pool, "batch_peddars") %>% select(farm_id, source_id, date, current, deleted, "batch_id" = "id") %>% 
                  #filter(deleted == 0, current == 1, as.character(date) > "2024-01-01") %>% 
                  #left_join(tbl(pool, "grouping"))) %>% 
      #left_join(tbl(pool, "farmList") %>% select("source_id" = farm_id, "source" = name)) %>%
      #data.frame() %>%
      #group_by(name, group_id) %>%
      #summarise(source = paste0(source,collapse = ", "), date = min(date)) %>% 
      #ungroup()
    #})
  
  var_farms_farmer = reactive({  
    var_farm = input$farms_farmer
    suppressWarnings(tbl(pool, "farmList")) %>% 
      filter(name == var_farm) %>% 
      select(name, farm_id) %>% 
      left_join(tbl(pool, "batch_peddars") %>% select(farm_id, source_id, date, current, deleted, "batch_id" = "id") %>% 
                filter(deleted == 0, current == 1, as.character(date) > "2024-01-01"||as.character(date) == "") %>% 
                left_join(tbl(pool, "grouping"))) %>% 
      left_join(tbl(pool, "farmList") %>% select("source_id" = farm_id, "source" = name)) %>%
      data.frame() %>%
      group_by(name, group_id) %>%
      summarise(source = paste0(source,collapse = ", "), date = min(date), max(batch_id)) %>% 
      ungroup()
  })
  

  output$batches_farmer = DT::renderDT({
    #var_farm == input$farms_farmer
    #var_type = tbl(ppol,"farmList") %>% filter(name == var_farm) %>% pull(type) 
    var_name = var_farms_farmer() %>% pull(name)
    var_name = var_name[1]
    datatable(var_farms_farmer(), escape = FALSE, selection = 'single', rownames = FALSE, caption = paste0("group id of pigs, date started to arrive and sources for ", var_name), 
              options = list(fillContainer = T,class = "display",paging = FALSE,initComplete = JS("function(settings, json) {",
                                                                                                  "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
              )))})

  var_mortality_farmer = reactive({
    input$confirmMortality_farmer
    input$deleteMortality_farmer
    var_id = input$batches_farmer_row_last_clicked
    var_groupID =  var_farms_farmer() %>% slice(var_id) %>% pull(group_id)
    var_source = var_farms_farmer() %>% slice(var_id) %>% pull(source)
    var_date = var_farms_farmer() %>% slice(var_id) %>% mutate("date" = format(as.Date(date), format = "%d %b-%Y")) %>% pull(date)
    var_mortality = tbl(pool, "mortality_farmer") %>% filter(group_id == var_groupID) %>% 
      data.frame() %>% 
      mutate("date" = format(as.Date(date), format = "%d %b-%Y"))
  })
  
  
  output$mortality_farmer = DT::renderDT({
    validate(need(!is.na(var_farms_farmer() %>% slice(input$batches_farmer_row_last_clicked) %>% pull(group_id)),"please select a grouped batch"))
    input$batches_farmer_row_last_clicked
    input$addMortality_farmer
    input$confirmMortality_farmer
    input$deleteMortality_farmer
    var_id = input$batches_farmer_row_last_clicked
    var_groupID = var_farms_farmer() %>% slice(var_id) %>% pull(group_id)
    var_source = var_farms_farmer() %>% slice(var_id) %>% pull(source)
    var_date = var_farms_farmer() %>% slice(var_id) %>% mutate("date" = format(as.Date(date), format = "%d %b-%Y")) %>% pull(date)
    var_mortality = tbl(pool, "mortality_farmer") %>% filter(group_id == var_groupID) %>% 
      data.frame() %>% 
      mutate("date" = format(as.Date(date), format = "%d %b-%Y"))
    datatable(var_mortality, rownames = F, selection = 'single', caption = htmltools::tags$caption(paste0("mortality for group ",var_groupID , " sourced from ",var_source, "  starting on  ",var_date), style="color:red"), 
              options = list(fillContainer = T,class = "display",paging = FALSE, columnDefs = list(list(targets = c(6), visible = FALSE), list( targets = c(0,1,3), width = '20px'),list(targets = 2, width = '80px')), initComplete = JS("function(settings, json) {",
                                                                                                       "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                     ))) %>% 
                formatStyle("confirmed", target = 'row', backgroundColor = styleEqual(0, "lightblue")) %>% formatStyle("confirmed", target = 'row', backgroundColor = styleEqual(1, "lightgreen"))}, escape = FALSE, rownames = FALSE)
  
  
  
  
  output$medicine_book = DT::renderDT({
    validate(need(input$displayMB == T,"to display treatments as a medicine book check box"))
    var_name = input$farms_farmer
    var_farm = tbl(pool, "farmList") %>% filter(name == var_name) %>% pull(farm_id)
    mm = tbl(pool, "farm_treatments") %>% rename("t_date" = date, "t_id" = id) %>% 
    left_join(tbl(pool, "pharmacy"), by = c("pharmacy_id" = "id")) %>% 
    filter(farm_id == var_farm) %>% left_join(tbl(pool, "products"), by = c("product_id" = "id")) %>% 
    data.frame() %>% filter(t_date > today() - 800) %>% 
    select("id" = t_id,"group" = group_id, "treatment date" = t_date, product, "pack size" = pack_size, "conc" = concentration, pigs, "vol given" = volume , reason)
    datatable(mm, escape = FALSE, selection = 'single', rownames = FALSE, caption = paste0("medicine book, last 24 months of treatments for ", var_name), 
              options = list(fillContainer = T,class = "display",paging = FALSE,initComplete = JS("function(settings, json) {",
                                                                                                  "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
              )))
    })
  
  observeEvent(input$visit_add,{
    #validate(need(!is.na(var_farms_farmer() %>% slice(input$batches_farmer_rows_selected) %>% pull(group_id)),"none"))
    var_farm = input$farms_farmer
    var_farm_id = suppressWarnings(tbl(pool, "farmList")) %>% filter(name == var_farm) %>% pull(farm_id)
    var_farm_id = var_farm_id[1]
    var_date = input$visit_date 
    var_name = input$visit_person
    var_pig_free = input$visit_pigFree
    var_plate = input$visit_plate
    var_id_shown = input$visit_idShown
    var_photography = input$visit_photography
    var_last_visit =  input$visit_last
    var_reason = input$visit_reason
    var_df = data.frame("farm_id" = var_farm_id, "date" = var_date, "name" = var_name,  "plate" = var_plate, "pig_free" = var_pig_free, "last_visit"= var_last_visit, "photography" = var_photography, id_shown = var_id_shown, reason = var_reason)
    dbWriteTable(pool, name = 'visit_book', value = var_df, overwrite = FALSE, append = TRUE, row.names = FALSE)
  })
  

  
  wdt = reactive({
    var_farm = input$farms_farmer
    var_farm_id = tbl(pool, "farmList") %>% filter(name == var_farm) %>% pull(farm_id)
    tbl(pool, "visit_book") %>% filter(farm_id == var_farm_id) %>% mutate(farm_id = var_farm)
  })
  
  
  
  observeEvent(input$visit_delete,{
    validate(need(length(input$visit_table_rows_selected) > 0,"none"))
    #var_row_group = input$batches_farmer_rows_selected
    #var_id_group = var_farms_farmer() %>% data.frame() %>% slice(var_row_group) %>% pull(group_id)
    var_row = input$visit_table_rows_selected
    var_visit_id = wdt() %>% pull(id)
    var_visit_id = var_visit_id[var_row]
    #var_wd = var_pharmacy() %>% data.frame() %>% slice(var_row) %>% pull(wd)
    #wdsTrt = data.frame("pharmacy_id" = var_id_pharmacy, "group_id" = var_id_group, "date" = input$trtDay,"pigs" = input$trtNumPigs, "volume" = input$trtVolume, "location" = input$trtLocation, "mark" = input$trtMark, "reason" = input$disease_farmer)
    sql = paste0("DELETE FROM visit_book WHERE id = ", var_visit_id)
    #print(sql)
    conn <- poolCheckout(pool)
    dbSendQuery(conn,sql)
    poolReturn(conn)
    #proxyDrugsTable %>% selectRows(var_row)
    #dt1_search <- reactive({
    #input$drugs_table_state$search$search})
    #updateSearch(proxyDrugsTable, keywords = list(global = dt1_search()))
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  observeEvent(input$addMortality_farmer,{
    validate(need(!is.na(var_farms_farmer() %>% slice(input$batches_farmer_row_last_clicked) %>% pull(group_id)),"none"))
    var_id = input$batches_farmer_row_last_clicked
    var_groupID =  var_farms_farmer() %>% slice(var_id) %>% pull(group_id)
    var_mort = input$numofPigs_farmer
    var_onset = input$onsetofDeath_farmer
    var_clinical = input$typeofDeath_farmer
    var_date = input$deathDay
    var_df = data.frame("group_id" = var_groupID, "date" = input$deathDay, "mortality" = var_mort,  "onset" = var_onset, "clinical" = var_clinical)
    dbWriteTable(pool, name = 'mortality_farmer', value = var_df, overwrite = FALSE, append = TRUE, row.names = FALSE)
  })
  
  
  observeEvent(input$confirmMortality_farmer,{
    validate(need(length(input$mortality_farmer_rows_selected) != 0,"none"))
    #var_id_batch = input$batches_farmer_row_last_clicked
    var_id = input$mortality_farmer_rows_selected
    update_id = var_mortality_farmer() %>% slice(var_id) %>% pull(id)
    conn <- poolCheckout(pool)
    dbSendQuery(conn, paste0("UPDATE mortality_farmer set confirmed = 1 WHERE id = ", update_id))
    poolReturn(conn)
    #proxyBatchesFarmer %>% selectRows(var_id_batch)
  })
  
  observeEvent(input$deleteMortality_farmer,{
    validate(need(length(input$mortality_farmer_rows_selected) != 0,"none"))
    #var_id_batch = input$batches_farmer_row_last_clicked
    var_id = input$mortality_farmer_rows_selected
    delete_id = var_mortality_farmer() %>% slice(var_id) %>% pull(id)
    conn <- poolCheckout(pool)
    dbSendQuery(conn, paste0("DELETE FROM mortality_farmer  WHERE id = ", delete_id))
    poolReturn(conn)
    #proxyBatchesFarmer %>% selectRows(var_id_batch)
  })
  
  
  proxyDrugsTable = dataTableProxy('drugs_table')
  
  observe({
    if(length(input$drugs_table_rows_selected) > 0){
      shinyjs::show("finished_delivery") 
    } else {
      shinyjs::hide("finished_delivery")
    } 
  })
  
  
  observe({
    if (length(input$farms_farmer) > 0) {
      if(input$farms_farmer != "") {
        var_farm_id = tbl(pool, "farmList") %>% filter(name == local(input$farms_farmer)) %>% pull(farm_id)
        var_choices = tbl(pool, "visit_book") %>% filter(farm_id == var_farm_id) %>% pull(name)
        updateSelectInput(session, "visit_person", choices = var_choices)
      }
    }
  })
  
  observe({
    if (length(input$farms_farmer) > 0) {
      if(input$visit_person != "") {
        var_person = input$visit_person
        #var_farm_id = tbl(pool, "farmList") %>% filter(name == local(input$farms_farmer)) %>% pull(farm_id)
        var_max_date = tbl(pool, "visit_book") %>% filter(name == var_person) %>% pull(date) %>% max()
        var_choices = tbl(pool, "visit_book") %>% filter(name == var_person, date == var_max_date) %>% select(farm_id) %>% left_join(tbl(pool,"farmList")%>% select(farm_id,name)) %>% pull(name)
        updateSelectizeInput(session, "visit_last", choices = var_choices, options = list(create = TRUE))
      }
    }
  })
  
  
  
  observe({
    if (length(input$farms_farmer) > 0) {
      if(input$visit_person != "") {
        var_person = input$visit_person
        var_farm_id = tbl(pool, "farmList") %>% filter(name == local(input$farms_farmer)) %>% pull(farm_id)
        var_max_date = tbl(pool, "visit_book") %>% filter(name == var_person) %>% pull(date) %>% max()
        var_plate = tbl(pool, "visit_book") %>% filter(name == var_person, date == var_max_date) %>% pull(plate)
        var_reason = tbl(pool, "visit_book") %>% filter(name == var_person, date == var_max_date) %>% pull(reason)
        updateTextInput(session, "visit_plate", value = var_plate)
        updateTextInput(session, "visit_reason", value = var_reason)
        
      }
    }
  })
  
  
  
  
  
  var_pharmacy = reactive({
    input$addTreatment
    input$deleteTreatment
    input$finished_delivery
    var_finished = input$chbx_seeFinished
    var_farm = input$farms_farmer
    var_treatments = tbl(pool, "farm_treatments") %>%
      left_join(tbl(pool, "pharmacy") %>% select("pharmacy_id" = id, product_id)) %>% 
      left_join(tbl(pool, "products") %>% select("product_id" = id, wd)) %>% 
      #mutate(wd_date = (as.Date(date) + wd) > today()) %>% 
      group_by("id" = pharmacy_id) %>% summarise(used = sum(volume), within = max(date)) %>% 
      ungroup()
    #print(var_treatments)
    tbl(pool,"pharmacy") %>% filter(deleted == 0, finished == var_finished || finished == 0) %>% 
      left_join(tbl(pool, "farmList") %>% select(farm_id,"farm_name" = name)) %>% 
      filter(farm_name == var_farm) %>% 
      inner_join(tbl(pool, "products") %>% filter(type == "antibiotic"||type == "non-antibiotic POM") %>% select("product_id" = id, product, pack_size, wd)) %>% 
      mutate(total_amount = quantity*pack_size) %>% 
      left_join(var_treatments) %>%
      mutate("left" = total_amount - used) %>%
      select(id,"delivery_date" = date, product, batch_number, quantity, pack_size, total_amount, used, left, wd, within, resolution, finished)
  })
  
  
  output$drugs_table = DT::renderDT({
    validate(need(!is.na(var_farms_farmer() %>% slice(input$batches_farmer_rows_selected) %>% pull(group_id)),"please select a grouped batch"))
    input$addTreatment
    input$deleteTreatment
    input$finished_delivery
    input$chbx_seeFinished
    #input$approvePharmacy
    #print(names(var_pharmacy() %>% data.frame()))
    
    validate(need(length(input$batches_farmer_rows_selected) != 0,"please select a batch"))
    var_pharmacy = var_pharmacy() %>% data.frame() %>% 
      mutate(within = as.Date(within) + wd > today()) %>%
      arrange(product, desc(delivery_date)) %>% select(-resolution, -finished) %>% 
      rename("delivery" = "delivery_date","BN" = "batch_number", "total"="total_amount") %>% 
      mutate(wd = paste0(wd, " days"))
    datatable(var_pharmacy %>% mutate(delivery = format(as.Date(as.character(delivery)), format = "%d%b-%Y")), 
              escape = FALSE, selection = list(mode = "multiple"), 
              caption = htmltools::tags$caption("Drugs available", style="color:red"), 
              editable = T, rownames = F, 
              options = list(scrollY = "300",scrollX = TRUE,fillContainer = T,class = "display",paging = FALSE,
                             columnDefs = list(list(targets = c(10,4,5,7), visible = FALSE)),
                             initComplete = JS("function(settings, json) {","$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"))) %>% 
      formatStyle(columns = 10,backgroundColor = "blue", color = "white") %>%
      formatStyle(11, target = 'row', backgroundColor = styleEqual(1, "red"), color = styleEqual(1,"white"))
  })
  
  output$treatments_table = DT::renderDT({
    input$addTreatment
    input$deleteTreatment
    validate(need(length(input$batches_farmer_rows_selected) != 0,"none"))
    var_row = input$drugs_table_rows_selected
    var_pharmacy_id = var_pharmacy() %>% data.frame() %>% arrange(product, desc(delivery_date)) %>% slice(var_row) %>% pull(id)
    var_wd = var_pharmacy() %>% data.frame() %>% arrange(product, desc(delivery_date)) %>% slice(var_row) %>% pull(wd)
    wds_treatment = tbl(pool, "farm_treatments") %>% filter(pharmacy_id == var_pharmacy_id) %>% data.frame() %>% 
      arrange(desc(id)) %>% mutate("wd date" = as.Date(date) + var_wd)
    wds_treatment$within_wd = as.character(wds_treatment$`wd date` > today())
    datatable(wds_treatment %>% arrange(desc(id)), escape = FALSE, selection = 'single', rownames = FALSE, caption = paste0("treatments for delivery id =  ", var_pharmacy_id), 
              options = list(fillContainer = T,class = "display",paging = FALSE,columnDefs = list(list(visible = FALSE,targets = c(10))), initComplete = JS("function(settings, json) {",
                                                                                                                                                           "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                                                                                                                           
              )))%>% 
      formatStyle( 11, target = "row", backgroundColor = styleEqual(("TRUE"), "red"), color = styleEqual(("TRUE"),"white"))
  })
  
  
  output$visit_table = DT::renderDT({
    input$visit_add
    input$visit_delete
    #input$deleteTails
    #input$deleteTreatment
    #input$finished_delivery
    #input$chbx_seeFinished
    #search
    #input$approvePharmacy
    #print(names(var_pharmacy() %>% data.frame()))
    #validate(need(length(input$batches_farmer_rows_selected) != 0,"please select a batch"))
    var_farm = input$farms_farmer
    var_farm_id = tbl(pool, "farmList") %>% filter(name == var_farm) %>% pull(farm_id)
    #wdt = tbl(pool, "visit_book") %>% filter(farm_id == var_farm_id) %>% mutate(farm_id = var_farm) %>% data.frame()
    datatable(wdt() %>% data.frame() %>%
                mutate(date = format(as.Date(as.character(date)), format = "%d%b-%Y")), 
              escape = FALSE, selection = 'single', 
              caption = htmltools::tags$caption("Farm Visit Book", style="color:red"), 
              editable = T, rownames = F, options = list(scrollY = "300", scrollX = TRUE, 
                                                         fillContainer = T,class = "display",
                                                         paging = FALSE,initComplete = JS("function(settings, json) {",
                                                                                          "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                         ))) #%>% 
    #formatStyle(columns = 10,backgroundColor = "blue", color = "white") %>%
    #formatStyle(11, target = 'row', backgroundColor = styleEqual(1, "red"), color = styleEqual(1,"white"))
  })
  
  
  
  
  
  
  
  
  
  
  observeEvent(input$addTreatment,{
    validate(need(!is.na(var_farms_farmer() %>% slice(input$batches_farmer_rows_selected) %>% pull(group_id)),"none"))
    var_row_group = input$batches_farmer_rows_selected
    var_id_group = var_farms_farmer() %>% data.frame() %>% slice(var_row_group) %>% pull(group_id)
    var_row_drug = input$drugs_table_rows_selected
    var_id_pharmacy = var_pharmacy() %>% data.frame() %>% arrange(product, desc(delivery_date)) %>% slice(var_row_drug) %>% pull(id)
    wdsTrt = data.frame("pharmacy_id" = var_id_pharmacy, "group_id" = var_id_group, "date" = input$trtDay,"pigs" = input$trtNumPigs, "volume" = input$trtVolume, "location" = input$trtLocation, "mark" = input$trtMark, "reason" = input$disease_farmer)
    dbWriteTable(pool, name = 'farm_treatments', value = wdsTrt, overwrite = FALSE, append = TRUE, row.names = FALSE)
    proxyDrugsTable %>% selectRows(var_row_drug)
    dt1_search <- reactive({
      input$drugs_table_state$search$search})
    updateSearch(proxyDrugsTable, keywords = list(global = dt1_search()))
  })
  
  observeEvent(input$deleteTreatment,{
    validate(need(length(input$treatments_table_rows_selected) > 0 & length(input$drugs_table_rows_selected) > 0,"none"))
    #var_row_group = input$batches_farmer_rows_selected
    #var_id_group = var_farms_farmer() %>% data.frame() %>% slice(var_row_group) %>% pull(group_id)
    var_row = input$drugs_table_rows_selected
    var_pharmacy_id = var_pharmacy() %>% data.frame() %>% arrange(product, desc(delivery_date)) %>% slice(var_row) %>% pull(id)
    #var_wd = var_pharmacy() %>% data.frame() %>% slice(var_row) %>% pull(wd)
    wds_treatment = tbl(pool, "farm_treatments") %>% filter(pharmacy_id == var_pharmacy_id) %>% data.frame() %>%
      arrange(desc(id))  
    var_row_treatments_table = input$treatments_table_rows_selected
    var_id_treatment = wds_treatment %>% slice(var_row_treatments_table) %>% pull(id)
    #wdsTrt = data.frame("pharmacy_id" = var_id_pharmacy, "group_id" = var_id_group, "date" = input$trtDay,"pigs" = input$trtNumPigs, "volume" = input$trtVolume, "location" = input$trtLocation, "mark" = input$trtMark, "reason" = input$disease_farmer)
    sql = paste0("DELETE FROM farm_treatments WHERE id = ", var_id_treatment)
    #print(sql)
    conn <- poolCheckout(pool)
    dbSendQuery(conn,sql)
    poolReturn(conn)
    proxyDrugsTable %>% selectRows(var_row)
  })
  
  
  
  observe({
    input$chbx_seeFinished
    dt1_search <- reactive({
      input$drugs_table_state$search$search})
    updateSearch(proxyDrugsTable, keywords = list(global = dt1_search()))
  })
  
  
  observeEvent(input$finished_delivery,{
    validate(need(length(input$drugs_table_rows_selected) > 0,"none"))
    var_row = input$drugs_table_rows_selected
    #get id of deliveries to be finished
    var_pharmacy_id = var_pharmacy() %>% data.frame() %>% arrange(product, desc(delivery_date)) %>% slice(var_row) %>% 
      filter(is.na(within) | within == 0| as.Date(within) + as.integer(wd) < today()) %>% pull(id) %>% paste(collapse = ",")
    var_finished = var_pharmacy() %>% data.frame() %>% arrange(product, desc(delivery_date)) %>% slice(var_row)  %>% 
      pull(finished)
    # determine value of finished
    if (var_finished[1] == 1) {
      var_finished = 0
    } else {
      var_finished = 1
    }
    
    #var_wd = var_pharmacy() %>% data.frame() %>% slice(var_row) %>% pull(wd)
    #id_treatment = tbl(pool, "pharmacy") %>% filter(finished == 0) %>% data.frame() %>%
    #  arrange(desc(id)) %>% slice(var_row) %>% pull(id)
    
    #var_row_treatments_table = input$treatments_table_rows_selected
    #var_id_treatment = wds_treatment %>% slice(var_row_treatments_table) %>% pull(id)
    #wdsTrt = data.frame("pharmacy_id" = var_id_pharmacy, "group_id" = var_id_group, "date" = input$trtDay,"pigs" = input$trtNumPigs, "volume" = input$trtVolume, "location" = input$trtLocation, "mark" = input$trtMark, "reason" = input$disease_farmer)
    if (var_pharmacy_id != "") {
    sql = paste0("UPDATE pharmacy SET finished = ",var_finished," WHERE id IN (", var_pharmacy_id, ")")
    conn <- poolCheckout(pool)
    dbSendQuery(conn,sql)
    poolReturn(conn)
    }
    dt1_search <- reactive({
      input$drugs_table_state$search$search})
    updateSearch(proxyDrugsTable, keywords = list(global = dt1_search()))
    
  })
  
  observe({
    if(length(input$batches_farmer_rows_selected) > 0){
      shinyjs::show("addTails") 
    } else {
      shinyjs::hide("addTails")
    } 
  })
  
  observe({
    if(length(input$tails_table_rows_selected) > 0){
      shinyjs::show("deleteTails") 
    } else {
      shinyjs::hide("deleteTails")
    } 
  })
  
  
  
  
  
  
  
  
  var_tails = reactive({
    input$addTails
    input$deleteTails
    #input$deleteTreatment
    #input$finished_delivery
    #var_farm = input$farms_farmer
    #var_finished = input$chbx_seeFinished
    var_tails = tbl(pool, "tails") %>%
      select(id, "group" = group_id, date, location, severity, comment) %>% arrange(desc(date))
  })
  
  output$tails_table = DT::renderDT({
    input$addTails
    input$deleteTails
    #input$deleteTreatment
    #input$finished_delivery
    #input$chbx_seeFinished
    #search
    #input$approvePharmacy
    #print(names(var_pharmacy() %>% data.frame()))
    validate(need(length(input$batches_farmer_rows_selected) != 0,"please select a batch"))
    var_tails = var_tails() %>% select(-id) %>% data.frame()
    datatable(var_tails %>% 
                mutate(date = format(as.Date(as.character(date)), format = "%d%b-%Y")), 
              escape = FALSE, selection = 'single', 
              caption = htmltools::tags$caption("Tail Biting", style="color:red"), 
              editable = T, rownames = F, options = list(scrollY = "300", scrollX = TRUE, 
                                                         fillContainer = T,class = "display",
                                                         paging = FALSE,initComplete = JS("function(settings, json) {",
                                                                                          "$(this.api().table().header()).css({'background-color': '#000', 'color': '#fff'});","}"
                                                         ))) #%>% 
    #formatStyle(columns = 10,backgroundColor = "blue", color = "white") %>%
    #formatStyle(11, target = 'row', backgroundColor = styleEqual(1, "red"), color = styleEqual(1,"white"))
  })
  
  observeEvent(input$addTails,{
    var_id = input$batches_farmer_rows_selected
    var_groupID =  var_farms_farmer() %>% slice(var_id) %>% pull(group_id)
    var_date = input$tailDay
    var_location = input$tailLocation
    var_severity = input$tailSeverity
    var_comment = input$tailComment
    wdsTails = data.frame("group_id" = var_groupID, "date" = var_date, "location" = var_location, "severity" = var_severity, "comment" = var_comment)
    dbWriteTable(pool, name = 'tails', value = wdsTails, overwrite = FALSE, append = TRUE, row.names = FALSE)
  })
  
  observeEvent(input$deleteTails,{
    validate(need(length(input$tails_table_rows_selected) != 0,"none"))
    #var_id_batch = input$batches_farmer_rows_selected
    var_id = input$tails_table_rows_selected
    delete_id = var_tails() %>% data.frame() %>% slice(var_id) %>% pull(id)
    conn <- poolCheckout(pool)
    dbSendQuery(conn, paste0("DELETE FROM tails  WHERE id = ", delete_id))
    poolReturn(conn)
    #proxyBatchesFarmer %>% selectRows(var_id_batch)
  })
  
  

  
  
  
  
  
  
  
  
  
  
    
})




