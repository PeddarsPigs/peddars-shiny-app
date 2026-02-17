#library(markdown)
#library(kableExtra)

##LF Start
## shinyUI(secure_app(enable_admin = TRUE,
##LF End

# --- New login screen to replace the standard Login (LF)
library(shinymanager)

# Change texts used on the authentication screen
shinymanager::set_labels(
  language = "en",
  "Please authenticate" = "Welcome back — please sign in",  # <-- your custom heading
  "Username:"           = "User name:",
  "Password:"           = "Password:",
  "Login"               = "Sign in"
)

shinyUI(
  shinymanager::secure_app(
    enable_admin = TRUE,
    
    # --- LOGO ABOVE THE LOGIN PANEL (AUTH SCREEN ONLY) ---
    tags_top = tags$div(
      style = "text-align:center; margin-bottom:14px;",
      img(
        src = "logo.png",
        alt = "Company logo",
        style = "max-height:120px; width:auto; display:inline-block;"
      )
    ),
    
    # --- OPTIONAL: CSS JUST FOR THE AUTH SCREEN ---
    head_auth = tags$head(
      tags$style(HTML("
        /* Neat, subtle styling for the login card */
        .auth-content {
          background: rgba(255,255,255,0.96);
          border-radius: 10px;
          box-shadow: 0 8px 28px rgba(0,0,0,0.12);
          padding: 14px 16px 10px 16px;
        }
        /* Make sure the page itself is calm and centered */
        body { background-color: #f7f7f9; }
      "))
    ),
    
    
    
    fluidPage(
      #must turn shinyjs on
      shinyjs::useShinyjs(),
      # add logout button UI 
      # add logout button UI
      # add logout button UI
      #div(class = "pull-right", shinyauthr::logoutUI(id = "logout")),
      # add login panel UI function
      #shinyauthr::loginUI(id = "logincreateFieldReport"),
      # setup table output to show user info after login
      #tableOutput("user_table"),
      
      ###LF Start
      # --- Title with logo ---
      titlePanel(("QVV and VHPU report v1.1"),
                 title = div(
                   style = "display:flex; align-items:center; gap:25px;",
                   img(src = "logo.png", height = "144", alt = "Company logo"),
                   span("QVV and VHPU report")
                 )
      ),
      
      # Optional: small CSS tweak to ensure crisp layout (can go anywhere in UI, e.g., right after titlePanel)
      tags$head(
        tags$style(HTML("
    /* Keep the title bar tidy and responsive */
    .title h2 { margin: 0; }
  "))
      ),
      
      shinyjs::hidden (verbatimTextOutput("auth_output")),
      #splitLayout(actionButton("showSidebar", "Show sidebar"),actionButton("hideSidebar", "Hide sidebar")),
  
  
  
  
  sidebarLayout(
    sidebarPanel(id = "Sidebar",
      splitLayout(hidden(downloadButton('downloadReport')),hidden(actionButton("goButton", "Add Visit",style = "color:white;background-color: blue;"))),
      actionButton("help15", "Help",style = "color:white;background-color: green;"),
      tags$style("#downloaded_sections {font-size:20px;color:blue;display:block; }"),
      textOutput("downloaded_sections"),
      #h5(htmlOutput("downloaded_sections"), style = "color:blue"),
      conditionalPanel(
        condition = "input.panelly !='Sales' & input.panelly !='FarmList'",
        selectInput("investigating_veterinarian","Veterinarian",choices = c("Steve Youngs BVSc., CERTCHP, MRCVS","Iain Mortimer BVSc., MRCVS.","Peter Anderson B VET MED, MRCVS.", "Hannah Cowen BVMS MRCVS"), multiple = T)
        ),
      conditionalPanel(
        condition = "input.panelly =='fieldsman'",
        #selectInput("fieldsman","Fieldsman",choices = c("Peter Tomson" = "PT","Mark Cook" = "MC","Robert Simonds" = "RS", "Ewan Saile" = "EWS", "Clive Chaplin" = "CC", "Richard Gooding" = "RG"), multiple = T)
		selectInput("fieldsman","Fieldsman",choices = c("Peter Tomson" = "PT","Mark Cook" = "MC","Geoff Green" = "GG", "Ewan Saile" = "EWS", "Clive Chaplin" = "CC", "Richard Gooding" = "RG"), multiple = T)
      ),
      #conditionalPanel(
        #condition = "input.panelly == 'fieldsman'",
        #tags$style("#hot_batch {font-size:20px;
              # color:red;
               #display:block; }"),
        conditionalPanel(
          condition = "input.panelly == 'fieldsman' & input.group == true",
          textOutput("hot_batch"),
          actionButton("createGroup", "create group"),
          DTOutput("grouping_table"),
          DTOutput("group_list"),
          tags$style("#pigs_to_be_sold {font-size:20px;
               color:red;
               display:block; }"),
          textOutput("pigs_to_be_sold"),
          tags$div(
            tags$br())),
          hidden(actionButton("deleteSale", "delete sale")),
      #checkboxinput$show_sold == T   
      DTOutput("field_report_best"),
      conditionalPanel(
      condition = "input.panelly !='fieldsman' & input.panelly !='FarmList'",
      #selectInput("investigating_veterinarian","Veterinarian",choices = c("Paul Spillane","Iain Mortimer BVSc."), multiple = T),
      #wds_VHP = prepareVHP() %>% select(id, name) %>% data.frame() %>% filter(name == input$farms_qvr)
      #selectInput("visits","visits",choices=rev(as.character(na.omit(wds_VHP$id[wds_VHP$name == input$farms_qvr[1]]))),multiple=TRUE)
      
      #uiOutput("visits"),
      selectInput("farms_qvr","farm for veterinary health plan",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name), multiple = FALSE),actionButton("update_visits", "update visits"),
      selectInput("visits","visits", choices = ""),
      #choices=rev(as.character(na.omit(wds_VHP$id[wds_VHP$name == input$farms_qvr[1]]))),multiple=TRUE
      tags$div(
        tags$hr()),
      splitLayout(dateInput("visit_Date", "Date"),checkboxInput("addVisit","Add Consultation",FALSE)),
      conditionalPanel(
        condition = "input.addVisit == true",
        radioButtons("rbtn_Visit_Type", "Visit type", c("farm visit"="farmVisit","abattoir"="abattoir","red tractor"="redTractor","Health and Welfare Plan"="healthWelfarePlan", "off-farm consultation"="consultation", "post mortem examination" = "PostMortems", "Lab Submission" = "LabSubmission"),"farmVisit")
        ),
        checkboxInput('include_appendix', 'Appendix', FALSE),
        #checkboxInput('include_letter', 'Teething, tailing letter', FALSE)),
        conditionalPanel(
            condition = "input.include_appendix == false",
            h5("Check appendix if you wish to include the full VHP. If farm sections are not present and you wish to exclude there refrence from the VHP uncheck in the farm section box. If you wish to exclude euthanaisa from the training required delete from text box."),
            tags$div(
              tags$br())),
        conditionalPanel(
          condition = "input.include_appendix == true",
          #actionButton("duplicateHWPlan", "Duplicate HW Plan",style = "color:white;background-color: blue;"),actionButton("help8", "Help",style = "color:white;background-color: green;"),
          checkboxGroupInput("chbxFarmType","Farm Type", c('Breeding Herd' = "bherd",
                                                           "nursery"='nursery',
                                                           "finisher" ='finisher'),selected = c("bherd", "nursery","finisher")),
          #textInput("text_euthanaisa","training to include","euthanaisa"),
          #uiOutput("insertBtn"),
          #numericInput('smbernum','',0, width = "70px"),
          # actionButton('removeBtn', 'Remove')), 
          # selectizeInput("tag",label = "Who tag", choices = c(1,2,3,4,5,6,7,8), multiple = T), 
          #uiOutput("who_tag"),
          #uiOutput("who_euth"),
          #uiOutput("who_dock"),
          # numericInput('num','',0, width = "70px"),
          #tags$div(id = 'placeholder')
        ),
      tags$div(
        tags$br())
        ),
      #conditionalPanel(
        #condition = "input.panelly == 'Medication'",
        #uiOutput("btn_importPOARs"),
        #uiOutput("btn_importScripts"),
        #tags$div(
          #tags$br()),
        #textOutput("records_sent"),
        #textOutput("records_added"),
        #tags$div(
          #tags$br()),
        #tableOutput("missed"),
        #actionButton("import_poars","Import poars"),
        #actionButton("import_scripts","Import scripts"),
        #checkboxInput("include_medicationHistory","Include Medication History", TRUE),
        #selectInput(
          #"injectables","recommended injectable programs",
          #choices = (prepareInjectables() %>% distinct() %>% pull(theLot)), multiple = TRUE),
        #selectInput(
          #"vaccinations","recommended vaccination programs",
          #choices = paste0(wds_vaccinations[,"Vaccine"],", ", wds_vaccinations[,"Name"]), multiple = TRUE),
        #selectInput(
          #"prestarter","pre-starter",
          #choices = c("none","pre-starter","startrite 90")),
        #uiOutput("product_prestarter"),
        #selectInput(
          #"starter","starter",
          #choices = c("none","starter","easistart","startrite 88","granito","flatdeck1")),
        #uiOutput("product_starter"),
        #selectInput(
          #"link","link",
          #choices = c("none","link","vigour","vital", "growmaker2","flatdeck 2000")),
        #uiOutput("product_link"),
        #selectInput(
          #"weaner","weaner",
          #choices = c("none","weaner","growmaker3","super weaner")),
        #uiOutput("product_weaner"),
        #selectInput(
          #"grower","grower",
          #choices = c("none","grower","growmaker4","20to40")),
        #uiOutput("product_grower"),
        #selectInput(
          #"finisher","finisher",
          #choices = c("none","finisher","finisher1")),
        #uiOutput("product_finisher")
      #),
      
      #conditionalPanel(
        #condition = "input.panelly =='Source'||input.panelly=='Comparison'||input.panelly =='Timeline'",
        #uiOutput("sections"),
        #uiOutput("chbx_diseases"),
        #uiOutput("surveillance")
      #),
      
        tags$div(
          tags$hr()),
      conditionalPanel(
        condition = "input.panelly =='BPHS'",
        selectInput("farms_BPHS","farms for abattoir surveillance",choices = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name), multiple=TRUE),
        checkboxInput("chbx_normal","Normal",T),
        textOutput("records_sent_BPHS"),
        textOutput("records_added_BPHS"),
        tags$div(
          tags$br()),
        tableOutput("Added_BPHS"),
        selectInput("Quarters_BPHS","Quarters abattoir surveillance",choices= suppressWarnings(tbl(pool, "examinations")) %>% collect() %>% 
                      arrange(desc(DateAssessed)) %>% pull(DateAssessed) %>% as.Date() %>% cut("quarter") %>% 
                      unique() %>% as.Date() %>% 
                      format(format = "%b-%y"),multiple=TRUE),
        dateRangeInput("population_BPHS","restrict total population of examinations", start = as.Date(min(suppressWarnings(tbl(pool, "examinations")) %>% pull(DateAssessed)))),
        checkboxGroupInput("country_analysis", "Coutries to be included in the analysis",
                           c("UK" = "UK",
                             "Republic of Ireland" = "EIRE"),
                           selected = c("UK")),
      #h5("Import slaughter data"),
      #splitLayout(cellWidths = c("35%","65%"),uiOutput("btn_importBPHS"),verbatimTextOutput("IainsOrPauls")),
      #tags$head(tags$style("#IainsOrPauls{color: red;
         #                        font-size: 10px;
          #                       font-style: italic;
          #                       }")
      #),
      #uiOutput("country"),
      #selectInput(
      #  "country","",
       # choices = c("EIRE","UK")),
     # tags$div(
       # tags$br()),
      #actionButton("help7", "Help",style = "color:white;background-color: green;"),
      #tags$div(
      #tags$br()),
      #splitLayout(verbatimTextOutput("Iains"),verbatimTextOutput("Pauls")),
      #radioButtons("rbtn_whichOne", "which one?", choices = c("old"="old","new"="new"), selected = "new", inline = TRUE),
      checkboxInput("chbx_removeEP","Remove EP scores of 0",TRUE),
      selectInput ("diseases_BPHS","slaughter lesions",choices = c("ProportionPL", "ProportionEP", "ProportionPC", "ProportionEP10", "ProportionAPP", "retained", "ProportionMS", "ProportionViral", "AvEP"), multiple = TRUE)
    ),
    tags$div(
      tags$hr()),
      tags$div(
        tags$hr()),
      conditionalPanel(
        h6("import csv file from computer to server" ),
        condition = "input.panelly =='BPHS'||input.panelly =='ARP'||input.panelly =='Medication'||input.panelly =='QVR'",
        fileInput('file1', 'Choose CSV File',accept = c(
          "text/csv",
          "text/comma-separated-values,text/plain",
          ".csv")),
        actionButton("reset", "reset"),
        tags$div(
          tags$br()),
        tags$head(
          tags$style(HTML("hr {border-top: 1px solid #000000;}"))
        ),
        tags$div(
          tags$hr()),
        tags$div(
          tags$br()),
        #uiOutput("btn_importAny"),
        actionButton("import_any","Import Any Table"),
        #uiOutput("chbx_importAny"),
        checkboxInput ("write_or_append","Append", TRUE),
        textInput("txt_table_name","Table Name")
      ),
      conditionalPanel(
        condition = "input.panelly =='FarmList'",
        tags$div(
          tags$br()),
        tags$div(
          tags$br()),
        tags$div(
          tags$br()),
        h6("Enter farm name and slap and click add farm to add new farm. If a new farm is added it will add a farm id"),
        textInput("addFarmName","Farm Name"),
        textInput("addSlapMark","Slap Mark"),
        #h6("MUST USE TRANSFER to change details of farm as transfer picks up the farm's ID"),
        textInput("addEircode","Post code"),
        #textInput("addAccNum","Client Number"),
        #textInput("addCPH","CPH"),
        #textInput("addAssuranceNo","Red Tractor Number"),
        #textInput("addTel1","Telephone 1"),
        #textInput("addTel2","Telephone 2"),
        #textInput("addAddress", "Farm address"),
        actionButton("addFarm", "Add Farm",style = "color:white;background-color: orange;"), actionButton("updateLists", "Update Lists",style = "color:white;background-color: orange;"),actionButton("help3", "Help",style = "color:white;background-color: green;"),
        tags$div(
          tags$br()),
        uiOutput("Success"),
        tags$div(
          tags$br()),
        tags$div(
          tags$br()),
        tags$div(hr()),
        tags$div(
          tags$br()),
        h6("Describe the farm, select slapmark, select what you want to describe if possible use previous descriptions." ),
        h6("To delete select on table opposite multiple lines can be selected. To change and first then delete old." ),
        tags$div(
          tags$br()),
        #checkboxInput("chbx_add_DS", "Add disease status"),
        #conditionalPanel(
          #condition = "input.chbx_add_DS =='FarmList'",
        #splitLayout(cellArgs = list(style = "padding: 0px 0px 0px 0px"),splitLayout(actionButton("addStatus", "Add"),actionButton("deleteStatus", "Delete")),
        #radioButtons("rbtn_status", "", c("add new status"="text","add current status"="select"))
      #),
        #uiOutput("status_name"),
        #uiOutput("status_attribute"),
        #uiOutput("diseaseStatus"),
        #splitLayout(
        #dateInput(
          #"status_date1","Date 1", value = "2010-01-01"),
        #dateInput(
          #"status_date2","Date 2", value = "3016-01-01")
        #)
        #)
      ),
    conditionalPanel(
      condition = "input.include_appendix == true",
      checkboxInput("include_performance_targets","include performance targets"),
      conditionalPanel(
        condition = "input.include_performance_targets == true",
        splitLayout(cellWidths = c("110px","110px"),numericInput("FarrowingT", "Farrowing target",0.93),numericInput ("FarrowingA","Actual",.93)),
        splitLayout(cellWidths = c("110px","110px"),numericInput("BAT", "BA target",14),numericInput("BAA", "Actual",13.5)),
        splitLayout(cellWidths = c("110px","110px"),numericInput("WeanedT", "Weaned target",12),numericInput("WeanedA", "Actual",11.9)),
        splitLayout(cellWidths = c("110px","110px"),numericInput("ADGWT", "ADG Weaners target",700),numericInput("ADGWA", "Actual",690)),
        splitLayout(cellWidths = c("110px","110px"),numericInput("ADGFT", "ADG Finishers target",1000),numericInput("ADGFA", "Actual",950)),
        splitLayout(cellWidths = c("110px","110px"),numericInput("MortWT", "Mortality weaners target",0.02),numericInput("MortWA", "Actual",0.02)),
        splitLayout(cellWidths = c("110px","110px"),numericInput("MortST", "Mortality finishers target",0.02), numericInput("MortSA", "Actual",0.021 )),
        splitLayout(cellWidths = c("110px","110px"),numericInput("SowMortT", "Mortality Sows target",0.04), numericInput("SowMortA", "Actual",0.020 ))
        )),
      conditionalPanel(
        condition = "input.panelly =='MedAudit'",
        dateRangeInput("daterange_medAudit", "Date range for medication purchases:",
                     start  = "2010-01-01",
                     end    = today(),
                     min    = "2010-01-01",
                     max    = "2019-12-31"
        )
      )
    ),
    
    #################################################################################
  
    mainPanel(
      tabsetPanel(id = "panelly", type = "tabs",
                  tabPanel(
                    value = "FarmList",title = "Farm Details",
                    tags$div(
                      tags$br()),
                    h6("Type search details into box below to the right. Searches on all columns and will begin searching once the first letter is entered. \n Columns can be ordered by clicking on up or down arrow to right of column name searching and ordering can be combined'"),
                    tags$div(
                      tags$br()),
                    actionButton("refreshFarmTable", "Refresh"),
                    DT::DTOutput("farm_table"),
                    #actionButton("transferFarmDetails", "Transfer"),
                    tags$div(
                      tags$br()),
                    tags$div(
                      tags$br()),
                    ###### events commented out
                    #splitLayout(cellWidths = c("20%","20%"), h4("Create Event", style = "color:blue"),actionButton("help13", "Help",style = "color:white;background-color: green;")),
                    #tags$div(
                    #tags$hr()),
                    DT::DTOutput("script_byFarm"),
                    tags$div(
                      tags$br()),
                    #splitLayout(cellWidths = c("20%", "20%","60%"), actionButton("addEvent", "Add Event",style = "color:white;background-color: green;"), dateInput("eventDate","Event Date"), textInput("eventDescr","Event")),
                    #tags$div(
                    #tags$br()),
                    tags$div(
                      tags$br()),
                    DT::DTOutput("pharmacy_byFarm"),
                    tags$div(
                      tags$br()),
                    tags$div(
                      tags$br()),
                    tags$div(
                      tags$br()),
                    tags$div(
                      tags$hr()),
                    selectInput("tableEdits","table", choices = c("products", "feedList", "batchNumbers", "pharmacy", "farmList", "inFeed", "feed_mills", "keeper")),
                    DT::DTOutput("edit_table"),
                    tags$div(
                      tags$br()),
                    tags$div(
                      tags$hr())
                  ),
                  tabPanel("VHP",splitLayout(checkboxInput("include_VHP","Include  VHPU",FALSE),radioButtons('rbt_VHP',"type of report", c('VHP'='Veterinary Health Plan', 'VHPU' = "Veterinary Health Plan Update", "Report" = "Report"),inline = TRUE)),
                           splitLayout(actionButton("new_vet","change vet"), actionButton("updateCredentials","update credentials")),
                           selectInput("vet_responsible","vet",c("Iain" = 1, "Hannah" = 2, "Steve" = 3, "Swiss Pete" = 4), multiple = F),
                           tags$div(
                             tags$br()),
                           splitLayout(actionButton("goButton1", "Save"),textOutput("lastUpdated")),
                           tags$div(
                             tags$br()),
                           h4("Report", style = "color:blue"),
                           tags$div(
                             tags$br()),
                           textAreaInput("reportAPs", label = "Key/Action points", rows=5, cols=100, width = "100%"),
                           tags$div(
                             tags$br()),
                           textAreaInput("report", label = "Main body of report", rows=10, cols=100, width = "100%"),
                           tags$div(
                             tags$br()),
                           checkboxInput("chbx_includeDeleted", "include deleted batches", FALSE),
                           DT::DTOutput("batch_table"),
                           verbatimTextOutput("batch_tableResult"),
                           splitLayout(cellWidths = c("400px", "300px","100px"), actionButton("addComment", "add comment/adjust mortality"),textInput("add_comment", "add comment")),
                           splitLayout(verbatimTextOutput("batch_problemsResult"),verbatimTextOutput("batch_tailsResult")),
                           splitLayout(verbatimTextOutput("cbgResultDisease"),verbatimTextOutput("cbgResultTails")),
                           DT::DTOutput("batch_comments"),
                           awesomeCheckbox(
                             inputId = "chbx_include_mortality",
                             label = "include mortality and daily gain in report for grow out units", 
                             value = FALSE,
                             status = "warning"
                           ),
                           #checkboxInput("chbx_include_mortality", "include mortality and daily gain in report",FALSE),
                           plotlyOutput("farm_mortality"),
                           tags$div(
                             tags$br()),
                           tags$div(
                             tags$br()),
                           tags$div(
                             tags$hr()),
                           plotlyOutput("farm_ADG"),
                           tags$div(
                             tags$br()),
                           tags$div(
                             tags$br()),
                           tags$div(
                             tags$hr()),
                           
                           awesomeCheckbox(
                             inputId = "cbx_source",
                             label = "include performance data as a source unit", 
                             value = FALSE,
                             status = "warning"
                           ),
                           
                           DT::DTOutput("batch_comments_source"),
                           tags$div(
                             tags$br()),
                           tags$div(
                             tags$br()),
                           tags$div(
                             tags$hr()),
                           plotlyOutput("weanData"),
                           splitLayout(cellWidths = c("65%", "35%"),plotlyOutput("mortalityData"),
                           DT::DTOutput("mortality_league")),
                           #plotlyOutput("weanData2"),
                           plotlyOutput("totalPigs"),
                           plotlyOutput("total_pigs_weaned"),
                           plotlyOutput("total_pigs_weaned_batch"),
                           tags$div(
                             tags$br()),
                           
                           
                           
                           ########### Sow performance commented out
                           #h4("Record sow performance data", style = "color:blue"),
                           #p("To add a sow to a farm select farm in farms list, type the sow code into the appropriate box and click add sow,
                             #if a sow with that code (not culled) already exists the sow will not be added. If you add a week served in the 
                             #appropriate box then a service will be added as well but only if the sow doesn't already exisits.
                             
                             #To add a service week to a sow that has been servrd before select sow in sow list type the service week into the appropriate box and click next service"),
                           
                           #tags$style("#sowList_selected {font-size:20px;color:red;display:block; }"),
                           #textOutput("sowList_selected"),
                           #DT::DTOutput("sowList"),
                           #splitLayout(textInput("sow_code", "sow code"), textInput("batch_id", "batch name, can leave blank"), textInput("sow_location", "sow location, can leave blank"), textInput("week_id", "week to be served yyyyww")),
                           #splitLayout(actionButton("refreshSows", "refresh"), actionButton("nextServices", "next service"), actionButton("addSow", "add sow"), checkboxInput("include_all_sows", "include all sows", F)),
                           #tags$div(
                             #tags$br()),
                           #tags$div(
                             #tags$br()),
                           #tags$div(
                             #tags$br()),
                           #tags$div(
                            #tags$br()),
                           h4("Search", style = "color:blue"),
                           splitLayout(cellWidths = c("160px","70px", "60px", "100px"),textInput("searchTextBox",""), actionButton("searchBtn", "Search"), actionButton("help9", "Help",style = "color:white;background-color: green;"), uiOutput("deleteVisitButton")),
                           DTOutput("searchResultsTable"),
                           value = "VHP"),
                  tabPanel("Abattoir Surveillance",
                           tags$div(
                             tags$br()),
                           splitLayout(cellWidths = c("30%", "70%"),checkboxInput("include_BPHS","Include AIMs Report",FALSE), tagList("URL link:", a("AIMs Input", href="https://www.dropbox.com/s/kvlagvl15enlqs7/aimsinput.numbers?dl=1"))),
                           splitLayout(actionButton("goButton2", "Save"),textOutput("lastUpdated2")),
                           
                           
                           
                           tags$div(
                             tags$br()),
                           uiOutput("report_BPHS"),
                           tags$div(
                             tags$hr()),
                           #actionButton("calculate_BPHS", "Calculate!"),
                           checkboxInput("chbx_foo","see uploaded file",TRUE),
                           conditionalPanel(
                             condition = "input.chbx_foo == true",
                             uiOutput("update_BPHSSelect"),
                             #h5("Import farm names from uploaded spreadsheet into farm selectbox"),
                             tags$div(
                               tags$br()),
                             #DT::dataTableOutput("foo")
                             #uiOutput("Btn_importRos")
                           ),
                           tags$div(
                             tags$br()),
                           checkboxInput("chbx_last_abattoir","see abattoir reports today or of quarter selected", value = FALSE),
                           conditionalPanel(
                             condition = "input.chbx_last_abattoir == true",
                             DT::dataTableOutput("table_LastReported"),
                             tags$div(
                               tags$br()),
                             splitLayout(actionButton("deleteExaminationButton", "Delete Examination", style = "color:white;background-color: orange;"),
                                         actionButton("softDeleteFarmButton", "Soft Delete Examination"),
                                         actionButton("help2", "Help",style = "color:white;background-color: green;")
                                         )),
                           tags$div(
                             tags$br()),
                           h4("Events", style = "color:blue"),
                           tags$div(
                             tags$hr()),
                           splitLayout(checkboxInput("chbx_addEvent","chbx_addEvent"), uiOutput('recalculateEvent'), uiOutput("deleteEventButton")),
                           DT::dataTableOutput("events"),
                           tags$div(
                             tags$br()),
                           splitLayout(cellWidths = c("75%", "25%"),h5("Reports, tick checkbox for those you want to see in report table must always be included." , style = "color:blue"),actionButton("calculate_HTS", "Calculate", style = "color:white;background-color: blue;")),
                           tags$div(
                             tags$hr()),
                           checkboxInput("include_BPHS_density","include density"),
                           conditionalPanel(
                             condition = "input.include_BPHS_density == true",
                             plotOutput("plot_BPHS4")),
                           checkboxInput("include_BPHS_plot","include summary plot"),
                           conditionalPanel(
                             condition = "input.include_BPHS_plot == true",
                             conditionalPanel(
                               "output.fileUploaded",
                               radioButtons("rbtn_includeMean", "", c("mean","scores","mean and scores"), selected = "mean", inline = TRUE)
                             ),
                             downloadButton('downloadPlot1', 'Download Plot'),
                             plotOutput("plot_BPHS")),
                           checkboxInput("include_BPHS_Timeline","include timeline"),
                           conditionalPanel(
                             condition = "input.include_BPHS_Timeline == true",
                             downloadButton('downloadPlot3', 'Download Plot'),
                             splitLayout(cellWidths = c("40%", "40%","20%"), radioButtons("rbt_my_farm_smooth", "Smooth or discrete", c("both" = "smooth","discrete"="discrete","smooth"="no mess"), selected = "smooth", inline = TRUE),sliderInput("bendy2","bendyness",1,12,5),checkboxInput("chx_SE_Abattoir","show standard error"),radioButtons("rbt_gam", "smoothing type", c("gam"="gam","glm" ="glm"),"glm")),
                             conditionalPanel(
                               "output.fileUploaded",uiOutput("groupings_TL")),
                             #checkboxInput("chbx_add_AbattoirData","Add Abattoir Data",FALSE),
                             plotOutput("plot_BPHS3"),
                             #splitLayout (cellWidths = c("30%", "30%"), checkboxInput("include_HealthData", "Add health data to report",FALSE),checkboxInput("chbx_dataPointsHealth", "Add data points",FALSE)),
                             #conditionalPanel(
                               #condition = "input.include_HealthData == true",
                               #selectInput("graphs_healthData","What graphs:",choices = c("pigs condemmed"= "ggZ","pigs slaughtered"="ggB","percentage plucks condemmed"="ggX", "plucks condemmed" = "ggY"), multiple =T)),
                             #plotlyOutput("health_plot"),
                             #tags$div(
                               #tags$br()),
                             #tags$div(
                               #tags$br()),
                             tags$div(
                               tags$br()),
                             tags$div(
                               tags$br()),
                             tags$div(
                               tags$br()),
                             tags$div(
                               tags$br()),
                             tags$div(hr()),
                             tags$div(
                               tags$br()),
                             tags$div(
                               tags$br())),
                           checkboxInput("include_BPHS_table","include summary table"),
                           conditionalPanel(
                             condition = "input.include_BPHS_table == true",
                             checkboxInput("include_BPHS_targets","include targets"),
                             conditionalPanel(
                               condition = "input.include_BPHS_targets == true",
                               numericInput("PleurisyT", "pleurisy target",20),
                               numericInput("PericarditisT", "pericarditis target",5),
                               numericInput("RetainedT", "retained target",1),
                               numericInput("MPT", "mycoplasma target",10),
                               numericInput("MPavT", "average mycoplasma target",1),
                               numericInput("MST", "milk spot target",1),
                               numericInput("APPT", "pleuropneumonia target",1),
                               numericInput("EP10T", "severe mycoplasma target",0)
                             )),
                           DT::dataTableOutput("table_BPHS"),
                           checkboxInput("include_BPHS_pleurisy","include pleurisy breakdown"),
                           conditionalPanel(
                             condition = "input.include_BPHS_pleurisy == true",
                             downloadButton('downloadPlot5', 'Download Plot'),
                             plotOutput("plot_BPHS5")),
                           checkboxInput("include_BPHS_benchmark","include benchmark"),
                           conditionalPanel(
                             condition = "input.include_BPHS_benchmark == true",
                             downloadButton('downloadPlot2', 'Download Plot'),
                             checkboxInput("chbx_groupByQuarters","Group by date?", TRUE),
                             plotOutput("plot_BPHS2")),
                           value = "BPHS"
                  ),
                  #tabPanel(title = "Surveillance Time Line", value = "Timeline",
                           #checkboxInput("include_DS","include  disease surveillance",FALSE),
                           #textInput("comments_DS","comments","no comments"),
                           #splitLayout(checkboxInput("timeLine_DS","include time line", TRUE),
                                       #checkboxInput("reportList_DS","include report", TRUE)),
                           #DT::DTOutput("table_ds"),
                           #splitLayout(cellWidths = c("25%", "75%"),
                                       #checkboxInput("SE","include standard error",FALSE),
                                       #radioButtons("Values","include values",c("none"="none","all user farms"="allFarms", "selected farms" ="justSelected" ),inline=TRUE)
                           #),
                           #uiOutput("Values"),
                           #plotOutput("plot_DS")
                  #),
                   #tabPanel("Medicine Book",
                  #checkboxInput("include_MB","include  medicine book",FALSE),
                  #textInput("comments_MB","comments","no comments"),
                  #splitLayout(
                  #checkboxInput("usage_MB","include usage chart", TRUE),
                  #checkboxInput("programList_MB","include program list", TRUE)
                  #),
                  #checkboxInput("split_by_farm","split by farm",FALSE),
                  #plotOutput("MB_plot"),DT::DTOutput("MB_table"),value = "MB"
                  #),
                  #tabPanel(value="Medication",title="Medication",
                           #checkboxInput("include_Med","include in feed medication report",FALSE),
                           #downloadLink('download_medData', 'Download Medication'),
                           #actionButton("exportMedicationButton", "Export!"),
                           #actionButton("goButton4", "Save"), radioButtons("rbtn_extended_scriptList","script list",c("short" = "short","long" = "long"), selected = "long"),
                           #tags$div(
                             #tags$br()),
                           #uiOutput("comments_Med"),
                           #uiOutput("comments_Med2"),
                           #uiOutput("comments_Med3"),
                           #h5("If you dont want the section to show please leave comments section
                                      #completely blank if you want the section to show but have no comments
                                      #please add a blank space"),
                           #tags$div(
                             #tags$br()),
                           #DT::DTOutput("medication_table"),
                           #DT::DTOutput("table_medUsage"),
                           #DT::DTOutput("poars_table"),
                           #DT::DTOutput("vaccine_table")
        
                  #),
                  #tabPanel(value = "Lab",title = "Laboratory",
                           #checkboxInput("include_Lab","include laboratory reports",FALSE),
                           #checkboxInput("include_Lab2","include additional laboratory investigation",FALSE),
                           #checkboxInput("include_Lab3","include third laboratory investigation",FALSE),
                           #uiOutput("comments_Lab"),          
                           #uiOutput("comments_Lab2"),
                           #uiOutput("comments_Lab3"),
                           #uiOutput("actions_lab1"),uiOutput("actions_lab2"),uiOutput("actions_lab3"),
                           #DT::DTOutput("laboratory_table"),
                           #splitLayout(checkboxInput("include_lab_plot","include plot",FALSE),
                                       #checkboxInput("include_lab_plot_line","add gradient",FALSE)),
                           #plotOutput ("lab_plot")
                  #),
                  tabPanel(
                    value = "vaccineSchedule",title = "Vaccine programs",
                    splitLayout(checkboxInput('include_vaccSchedule', 'include vaccination schedule', FALSE),textInput("farm_type_vaccination","farm type", "sow")),
                       checkboxGroupButtons(
                        inputId = "cbgVaccSchedule1",
                        label = "Vaccinations Gilts",
                        choiceNames = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(gilts == T) %>% data.frame() %>% pull(label),
                        choiceValues = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(gilts == T) %>% data.frame() %>% pull(id),
                        selected = NULL,
                        status = "primary",
                        checkIcon = list(
                          yes = icon("ok", 
                                     lib = "glyphicon"),
                          no = icon("remove",
                                    lib = "glyphicon"))
                      ),
                    checkboxGroupButtons(
                      inputId = "cbgVaccSchedule2",
                      label = "Vaccinations Sows",
                      choiceNames = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(sows ==T) %>% data.frame() %>% pull(label),
                      choiceValues = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(sows ==T) %>% data.frame() %>% pull(id),
                      selected = NULL,
                      status = "primary",
                      checkIcon = list(
                        yes = icon("ok", 
                                   lib = "glyphicon"),
                        no = icon("remove",
                                  lib = "glyphicon"))
                    ),
                    checkboxGroupButtons(
                      inputId = "cbgVaccSchedule3",
                      label = "Vaccinations Boars",
                      choiceNames = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(boars ==T) %>% data.frame() %>% pull(label),
                      choiceValues = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(boars ==T) %>% data.frame() %>% pull(id),
                      selected = NULL,
                      status = "primary",
                      checkIcon = list(
                        yes = icon("ok", 
                                   lib = "glyphicon"),
                        no = icon("remove",
                                  lib = "glyphicon"))
                    ),
                    checkboxGroupButtons(
                      inputId = "cbgVaccSchedule4",
                      label = "Vaccinations Sows",
                      choiceNames = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(piglets ==T) %>% data.frame() %>% pull(label),
                      choiceValues = suppressWarnings(tbl(pool, "vaccinationSchedule")) %>% filter(piglets ==T) %>% data.frame() %>% pull(id),
                      selected = NULL,
                      status = "primary",
                      checkIcon = list(
                        yes = icon("ok", 
                                   lib = "glyphicon"),
                        no = icon("remove",
                                  lib = "glyphicon"))
                    ),
                    #uiOutput("cbgVaccSchedule1"),
                    #uiOutput("cbgVaccSchedule2"),
                    #uiOutput("cbgVaccSchedule3"),
                    #uiOutput("cbgVaccSchedule4"),
                    actionButton("addVaccSchedule","add schedule")
                  ),
                 tabPanel(
                 value = "Staff",title = "Staff",
                 checkboxInput('include_training', 'Include Training', FALSE),
                 textInput("addStaff", "add new staff"),actionButton("addStaffBtn", "add" ),
                 checkboxInput("cbSeeAll", "include previous hires", F),
                 DT::DTOutput("training"),
                 #uiOutput("cbgTraining"),
                 checkboxGroupButtons(
                   inputId = "cbgTraining",
                   label = "Training",
                   choices = c("Euthanaisa captive bolt", "Euthanaisa rifle and shot gun",
                               "Welfare, identification and treatment of ill pigs", "Handling pigs", "Safe use of medicines","Ear tagging/notching","Slap marking","Tattooing","Tail docking and tooth reduction", "Nose ringing"),
                   selected = NULL,
                   status = "primary",
                   checkIcon = list(
                     yes = icon("ok", 
                                lib = "glyphicon"),
                     no = icon("remove",
                               lib = "glyphicon"))
                 ),
                 verbatimTextOutput("cbgTrainingResult"),
                 actionButton("trainingBtn", "add" ), actionButton("deleteStaff", "your fired")
                 ),
                 tabPanel(
                   value = "TBR",title = "Tail Biting Report",
                   splitLayout(checkboxInput('include_TBR', 'Include Tails', FALSE),checkboxInput('free_range', 'Free range', FALSE)),
                   radioButtons("farmType_tails", "Farm Type", c("rearer", "breeding", "7 - 40 kgs" = "nursery")),
                   actionButton("goButton15", "Save"),
                   textAreaInput("report_TBR", label = "", rows = 10,cols=100, width = "100%"),
                   #textInput("addStaff", "add new staff"),actionButton("addStaffBtn", "add" ),
                   #checkboxInput("cbSeeAll", "include previous hires", F),
                   DT::DTOutput("dtTails"),
                   #uiOutput("cbgTraining"),
                   #verbatimTextOutput("cbgTrainingResult"),
                   #actionButton("trainingBtn", "add" ), actionButton("deleteStaff", "your fired")
                   plotlyOutput("ggTails"),
                   plotlyOutput("ggTails2")
                 ),
                 
                 
                 
                 tabPanel(
                   value = "TBR2",title = "Tail Biting Derogation",
                   #splitLayout(checkboxInput('include_TBR', 'Include Tails', FALSE),checkboxInput('free_range', 'Free range', FALSE)),
                   #radioButtons("farmType_tails", "Farm Type", c("rearer", "breeding", "7 - 40 kgs" = "nursery")),
                   #actionButton("goButton15", "Save"),
                   #textAreaInput("report_TBR", label = "", rows = 10,cols=100, width = "100%"),
                   #textInput("addStaff", "add new staff"),actionButton("addStaffBtn", "add" ),
                   #checkboxInput("cbSeeAll", "include previous hires", F),dateInput("visit_Date", "Date", today())
                   checkboxInput('include_TBR2', 'Include derogation report', FALSE),
                   tags$div(
                     tags$br()),
                   splitLayout(airDatepickerInput("derogationDate", "date",value = today()),actionButton("add_Derogation","Add"),actionButton("append_Derogation","Save")),
                   tags$div(
                     tags$br()),
                   selectInput("derogations","",choices = tbl(pool,"derogations") %>% pull(date)),
                   tags$div(
                     tags$br()),
                   textAreaInput("report_derogation", label = "", rows=10, cols=100, width = "100%"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   h4("Risk factors identified", style = "color:blue"),
                   tags$div(
                     tags$br()),
                   verbatimTextOutput("ORtempo"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   tableOutput("OR_table"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   plotlyOutput("derogation_plot3"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   DT::DTOutput("derogation_table2"),
                   tags$hr(style="border-color: purple;"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   DT::DTOutput("derogation_table1"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   plotlyOutput("derogation_plot2"),
                   #uiOutput("cbgTraining"),
                   #verbatimTextOutput("cbgTrainingResult"),
                   #actionButton("trainingBtn", "add" ), actionButton("deleteStaff", "your fired")
                   #plotlyOutput("ggTails"),
                   tags$hr(style="border-color: purple;"),
                   plotlyOutput("derogation_plot1")
                 ),
                 
               
                 tabPanel(
                   value = "pharmacy",title = "Pharmacy",
                   dateInput("dispDate", "date dispensed",value = today()),
                   selectInput("from_pharmacy","from",c("","Pharmacy","Peter Anderson","Robert S","Mark Cook","Iain M", "Steve Youngs", "Peter T", "George Mitchell", "Hannahs Van", "Midland Supplies")),
                   #uiOutput("farms_pharmacy"), 
                   selectInput("farms_pharmacy","farm",c("",(suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name)))),
                   splitLayout(checkboxInput("chbx_addProduct", "add New Product",FALSE),textInput("addProduct","add New Product") , selectInput("sb_productType","what is it?",suppressWarnings(tbl(pool, "products")) %>% pull(type) %>% unique()), numericInput("addPack","add pack size(ml or grams)",0), numericInput("addWD","withdrawal",""), actionButton("addProduct_Btn", "add")),
                   #uiOutput("products_pharmacy"),
                   selectInput("products_pharmacy","products",c("",suppressWarnings(tbl(pool, "products")) %>% pull(product))),

                   DTOutput("edit_BN_table"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   splitLayout(checkboxInput("chbx_addBN", "add or edit \nBatch Number",FALSE) ,hidden(textInput("addBN","batch number")),hidden(actionButton("addBN_Btn", "add"))),
                   #uiOutput("BN_pharmacy"),
                   selectInput("BN_pharmacy","batch numbers",c("","none")),
                   numericInput("dispQty", "Quantity - not BOXES", 0),
                   selectInput("disease_pharmacy","disease",c("","anti-inflamatory, pain killer","coughing, respiratory","meningitis","lame, not mycoplasma","scour, not salmonella","salmonella", "mycoplasma lameness", "oedema disease", "post weaning scour","ileitis", "HBS (bloody guts)", "tail bitten", "wounds", "worms, mange", "sick pen", "MMA", "vaccine", "reproductive","leptospirosis", "stock item")),
                   #verbatimTextOutput("auth_output"),
                   splitLayout(hidden(actionButton('addPharmacy','submit', style = "color:white;background-color: green;")),hidden(downloadButton('deliveryNote','Print Note', style = "color:white;background-color: orange;")),checkboxInput("cbxDeliveryNote","DeliveryNote", F), hidden(actionButton('approvePharmacy','approve', style = "color:white;background-color: orange;"))),
                   tags$div(
                     tags$br()),
                   selectizeInput("textDelivery","special instructions",choices = "hello", options = list(create = TRUE)),
                   
                   tags$div(
                   tags$br()),
                   tags$div(
                     tags$br()),
                   actionButton('clearPharmacy', 'Clear Rows'),
                   DTOutput("pharmacy_table"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   splitLayout(actionButton("fillFromVan", "Load", style = "color:white;background-color: green;"),actionButton("resolvePharmacy", "Add Resolution", style = "color:white;background-color: green;"),textInput("resolution","Resolution" ),actionButton('deletePharmacy', 'delete', style = "color:white;background-color: red;")),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   DTOutput("pharmacy_table_approved"),
                   verbatimTextOutput("pharmacy_tableResult"),
                   airMonthpickerInput(
                     inputId = "disp_date",
                     label = "Select range of months:",
                     range = TRUE, value = c(Sys.Date(), Sys.Date()+30)
                   ),
                   verbatimTextOutput(outputId = "disp_date"),
                   DT::DTOutput("price_by_farm"),
                   splitLayout(downloadButton('downloadBea', 'Download Beas spreadsheet'),downloadButton('downloadSam', 'Download Samss spreadsheet'),downloadButton('downloadSam2', 'Download Sams other spreadsheet'), downloadButton('downloadZoe', 'Download Zoes spreadsheet')),
                 ),
                 tabPanel(
                   value = "scripts",title = "Scripts",
                   splitLayout(checkboxInput('include_headedLetter', 'Include Script', FALSE),checkboxInput('two_POMs', 'Tick if script has two POMs', FALSE)),
                   hidden(radioButtons("POM_number", "POM number", c("first antibiotic" = 1, "second antibiotic" = 2))),
                   dateInput("date_script", label = tags$span(style="color: blue;","date dispensed"),value = today()),
                   selectInput("vet_responsible_script","vet",c("Iain" = 1, "Hannah" = 2, "Steve" = 3, "Swiss Pete" = 4), multiple = F),
                   selectInput("farms_script",label = tags$span(style="color: blue;","farm"), c("",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame() %>% select(name))),            
                   
                  selectInput("sb_feed",label = tags$span(style="color: blue;","feed name"),c("",suppressWarnings(tbl(pool, "feedList")) %>% pull(feed))),
                   splitLayout(hidden(textInput("new_feed", label = tags$span(style="color: red;","new feed"))),checkboxInput('add_feed', 'Tick if want to add feed', FALSE), hidden(actionButton("action_add_feed", "go ahead and add feed",style = "color:white;background-color: red;"))),
                   hidden(textInput("new_feed_mill",label = tags$span(style="color: red;","add a new mill leave blank if mill already entered"))),
                   hidden(selectInput("new_feed_type",label = tags$span(style="color: red;","what type of feed is it"), choices = c("creep" = 1, "weaner" = 2, "grower" = 3, "finisher" = 4, "gilt" = 5, "dry sow" = 6, "lactating sow" = 7, "birds" = 9))),
                   selectInput("manufacturer_script",label = tags$span(style="color: blue;","manufacturer"),choices = c("",suppressWarnings(tbl(pool,"feed_mills")) %>% pull(mill))),
                   
                   numericInput("feedQty_script",label = tags$span(style="color: blue;","feed quantity in tonnes"),0.5,min=1,max=100),
                   selectInput("infeed_script", label = tags$span(style="color: blue;","proprietory name"),c("",suppressWarnings(tbl(pool, "inFeed")) %>% pull(product))),
                   checkboxInput("cbx_inFeedMeta", "to be used metaphylactically", F),
                   numericInput("inclusion_script", label = tags$span(style="color: blue;","inclusion grams/tonne"),10,min=1,max=10,000),
                   textInput("instructions_script", "Special instructions to farmer"),
                   numericInput("pigNumbers_script","Approx. number to be treated",1,min=1,max=10,000),
                   #uiOutput("farms_script"),
                   #selectInput("farms_script","farm",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame() %>% select(name)),
                  radioButtons("rbtn_keeper", "keeper", choices = tbl(pool, "keeper") %>% pull(keeper), selected = "peddars",, inline = TRUE),
                    checkboxInput('cbxDeliverElsewhere', 'To be delivered elsewhere', FALSE),
                   radioButtons("rbtn_script", "Type of animal", c("pigs","game birds", "dogs", "cats", "horses", "cattle"), selected = "pigs", inline = TRUE),
                   #uiOutput("farms_script_delivery"),
                   
                  selectInput("farms_script_delivery","delivery farm",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% collect() %>% data.frame() %>% select(name)),
                   numericInput("ref_id_script","reference to main script",0),
                  textOutput("script_tobeSubmitted"),
                  tags$head(tags$style("#script_tobeSubmitted{color: red;
                                 font-size: 20px;
                                 font-style: italic;
                                 }"
                  )
                  ),
                  tags$div(
                    tags$br()),
                  actionButton('addScript', 'send for approval',style = "color:white;background-color: green;"),
                   #actionButton('approveScript', 'approve',style = "color:white;background-color: red;"),
                   #uiOutput("approveScriptBtn"),
                  hidden(actionButton('approveScript', 'approve',style = "color:white;background-color: orange;")),
                   actionButton('refreshTables', 'refresh',style = "color:white;background-color: green;"),
                   #uiOutput("deleteScriptButton"),
                  actionButton("deleteScriptButton", "Delete Script", style = "color:white;background-color: red;"),
                  selectInput("disease_script","disease",c("","coughing, respiratory","meningitis","lame, not mycoplasma","scour, not salmonella","salmonella", "mycoplasma lameness", "oedema disease", "ileitis/brachyspira spp", "Haemorrhagic Bowel Syndrome (HBS)", "worms mange", "reproductive", "leptospirosis")),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   DTOutput("script_table"),
                   actionButton('mailScript', 'emailed',style = "color:white;background-color: green;"),
                   
                  
                  #uiOutput("downloadReportBtn2"),
                  downloadButton('downloadReport2',style = "color:white;background-color: green;"),
                   DTOutput("script_table2"),
                   #uiOutput("deleteScriptButton2"),
                  splitLayout(actionButton("deleteScriptButton2", "Delete Approved Script", style = "color:white;background-color: red;"),
                   #uiOutput("script_load_Btn"),
                  actionButton("script_load", "load script", style = "color:white;background-color: orange;"),actionButton("resolveScript", "resolve medication", style = "color:white;background-color: green;"),textInput("resolution_script","Resolution")),
                  splitLayout(checkboxInput("cbx_duplicate_script", "reprint script?",FALSE),hidden(downloadButton("duplicateScript", "Print selected script", style = "color:white;background-color: green;"))),
                  DTOutput("script_table3")
                 ),
                 
                 
                 
                 
                 #########

                 
                 
                 tabPanel(
                    value = "prescriptions",title = "Prescriptions",
                    splitLayout(checkboxInput('include_headedLetter2', 'Include Prescription', FALSE),checkboxInput("chbx_companion", "companion animal", F), textInput("owner_prescription", "owner")),
                    dateInput("date_prescription", label = tags$span(style="color: blue;","date prescribed"),value = today()),
                    textInput("name_prescription", label = tags$span(style="color: blue;","name the prescription"), "prescription"),
                    numericInput("pigNumbers_prescription",label = tags$span(style="color: blue;","to treat up to"),25000,min=1,max=10,000),
                    tags$div(
                      tags$br()),
                    splitLayout(cellWidths = c("150px", "80px", "150px","120px"), actionButton('addPrescription', 'create prescription',style = "color:white;background-color: orange;"),
                                actionButton('refreshPrescriptionTable', 'refresh',style = "color:white;background-color: green;"),
                                actionButton('deletePrescription', 'delete prescription',style = "color:white;background-color: red;"),
                                actionButton('retirePrescription', 'mark as done',style = "color:white;background-color: orange;")
                    ),
                    tags$div(
                      tags$br()),
                    DTOutput("prescription_table"),
                    tags$hr(style="border-color: purple;"),
                    numericInput("qty_prescription",label = tags$span(style="color: green;","quantity in packs"),1,min=1,max=100),
                    selectInput("product_prescription", label = tags$span(style="color: green;","proprietory name"),c("",suppressWarnings(tbl(pool, "products")) %>% pull(product))),
                    textInput("dosage_prescription", label = tags$span(style="color: green;","dose rate mg/kg")),
                    textInput("instructions_prescription", "Special instructions", value = "none"),
                    splitLayout(cellWidths = c("15%", "85%"), checkboxInput('prescriptionDetails_pro', 'prophylaxis', FALSE),checkboxInput('prescriptionDetails_meta', 'metaphylaxis', FALSE)),
                    radioButtons("rbtn_prescription", "Type of animal", c("pigs","game birds", "dogs", "cats", "horses", "goats"), selected = "pigs", inline = TRUE),
                    tags$head(tags$style("#script_tobeSubmitted{color: red;
                                 font-size: 20px;
                                 font-style: italic;
                                 }"
                   )
                   ),
                   tags$div(
                     tags$br()),
                  actionButton('addPrescriptionDetails', 'add details',style = "color:white;background-color: orange;") ,
                  actionButton('deletePrescriptionDetail', 'delete selected details',style = "color:white;background-color: orange;"),
                  
                   #uiOutput("deletePrescriptButton"),
                   #selectInput("disease_prescript","disease",c("","coughing, respiratory","meningitis","lame, not mycoplasma","scour, not salmonella","salmonella", "mycoplasma lameness", "oedema disease", "ileitis/brachyspira spp", "Haemorrhagic Bowel Syndrome (HBS)", "worms", "reproductive")),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   #uiOutput("downloadReportBtn2"),
                   DTOutput("prescription_table2"),
                  tags$div(
                    tags$br()),
                  tags$div(
                    tags$br()),
                  actionButton('loadPrescription', 'load selected prescription',style = "color:white;background-color: orange;"),
                  actionButton('loadPrescription2', 'duplicate selected prescription',style = "color:white;background-color: orange;"),
                  
                   DTOutput("prescription_table3")
                   #uiOutput("deletePrecriptionButton2"),
                   #DTOutput("prescription_table3")
                 ),
                 
                
                 ################################################################################
                 
                 
                 
                 tabPanel(
                   value = "ARP",title = "Antibiotic Reduction Plan",
                   splitLayout(checkboxInput('include_ARP', 'include antibiotic reduction plan', FALSE), actionButton("help1", "Help",style = "color:white;background-color: green;")),
                   #splitLayout(actionButton('import_toSlaughter', 'import sales'),actionButton('import_transfers', 'import transfers'), actionButton('import_beas','import beas spreadsheet')),
                   actionButton('import_beas','import beas spreadsheet'),
                   textOutput("records_sent_pharmacy"),
                   #DT::DTOutput("NAfarms"),
                   #DT::DTOutput("NAsources"),
                   #DT::DTOutput("notTransfers"),
                   #DT::DTOutput("transfers"),
                   #DT::DTOutput("transfers_ammended"),
                   airMonthpickerInput(
                     inputId = "ARP_date_range",
                     label = "Select range of months:",
                     range = TRUE, value = c(Sys.Date()-180, Sys.Date()+30)
                   ),
                   verbatimTextOutput(outputId = "res_range"),
                   #uiOutput("farms_delivery"),
                   pickerInput(
                     inputId = "farms_delivery",
                     label = "Select/deselect all options", 
                     choices = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% pull(name),
                     options = list(
                       `actions-box` = TRUE,
                       `live-search`=TRUE), 
                     multiple = TRUE
                   ),
                   checkboxInput("include_scriptReport", "script report for Jim", FALSE),
                   DT::DTOutput("script_byFarm2"),
                   DT::DTOutput("pharmacy_byFarm2"),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   pickerInput(
                     inputId = "dose_rates", 
                     label = "Antibiotic dose rates:", 
                     choices = suppressWarnings(tbl(pool, "products")) %>% filter(type %in% c("antibiotic", "anti-inflamatory")) %>% arrange(product) %>% pull(product), 
                     options = pickerOptions(
                       actionsBox = TRUE, 
                       size = 10,
                       selectedTextFormat = "count > 3"
                     ), 
                     multiple = TRUE
                   ),
                   tags$div(
                     tags$br()),
                   tags$div(
                     tags$br()),
                   plotlyOutput("mgsAB"),
                   #uiOutput("btn_saveARP"),
                   hidden(actionButton("goButton5", "Save")),
                   textAreaInput("report_ARP", label = "", rows = 10,cols=100, width = "100%"),
                   DT::DTOutput("table_crownMilling"),
                 ),
                  tabPanel(
                    value = "newsLetter",title = "News Letters",
                    fluidRow(
                      column(8, align="center", offset = 2,
                             textInput("title_newsLetter", label="Title",value = "", width = "100%"),
                             tags$style(type="text/css", "#string { height: 50px; width: 100%; text-align:center; font-size: 20px; font-style: bold; display: block;}")
                      )),
                    #textInput("Title","title_newsLetter"),
                    
                    textInput("tags_newsLetter", "Tags"),
                    #uiOutput("report_newsLetter"),
                    textAreaInput("report_newsLetter", label = "", value = "", rows=10, cols=80),
                    splitLayout(actionButton('add_newsLetter', 'Add News Letter'),
                    actionButton('delete_newsLetter', 'Delete News Letter'), actionButton('insert_newsLetter', 'Insert News Letter')),
                    checkboxInput("chbx_include_newsLetter","News Letter",FALSE),
                    #wds_newsLetter = data.frame(values[["wds_newsLetter"]]),
                    conditionalPanel(
                      condition = "input.chbx_include_newsLetter == true",
                      DT::DTOutput("newsLetter"))
                  ),
                 #tabPanel(
                   #value = "BloodResults", title = "HaemoCue",
                   #tags$div(
                     #tags$br()),
                   #actionButton("haemoglobinInput","import results into database"),
                   #actionButton("deleteCollection","delete selected collection"),
                   #tags$div(
                     #tags$br()),
                   #DT::DTOutput("Tom"),
                   #tags$div(
                     #tags$br()),
                   #checkboxInput("include_haemocue","Include haemocue",FALSE),
                   #DT::DTOutput("Thumb"),
                   #radioButtons("rbtn_Hb_farm_industry","summary Farm or Industry",choices = c("industry" = "industry", "farm" = "farm"), selected = "farm",inline = TRUE),
                   #plotOutput("rainbowplot2"),
                   #radioButtons("chbxHaemocue", "are there more than 20 samples in a single age group", choices = c("no"="sensible", "yes" = "tooMuchBlood"), selected = "tooMuchBlood", inline = TRUE),
                   #plotlyOutput("BR_barChart"),
                   #plotOutput("bloodBoxPlot"),
                   #checkboxInput("include_haemocue_ireland","Include haemocue summary results",FALSE),
                   #plotOutput("rainbowplot")
                 #),
                 #tabPanel(
                   #value = "invoices",title = "Invoices",
                   #checkboxInput("chbx_invoice","Invoice",FALSE),
                   #actionButton("generateInvoice", "Generate Invoice"),
                   #actionButton("deleteInvoice", "Delete Invoice"),
                   #actionButton("markSent", "Mark Sent"), actionButton("help12", "help", style = "color:white;background-color: green;"),
                   #dateInput("invoiceDate", "Invoice Date",value = today()),
                   #numericInput("fee", "Fee", 0),
                   #textInput("comments_fee", "Comments"),
                   #actionButton("generatevisitsGiven", "Generate Visits Entitled"),
                   #uiOutput("farms_invoices"),
                   #numericInput("visitsE", "Visits Entitled To:", 0),
                   #numericInput("visitsR", "Free Visits Recieved:", 0),
                   #checkboxInput("charge", "Charge:", T),
                   #DT::DTOutput("Invoice"),
                   #checkboxInput("inclSent", "Include Sent:", F),
                   #DT::DTOutput("Faela"),
                   #actionButton("transfer2Visits", "Transfer"), actionButton("help9", "Help,style = "color:white;background-color: green;")
                   #splitLayout(cellWidths = c("120px","120px","120px","120px"),actionButton("transfer2Visits", "Transfer"), uiOutput("deleteVisitButton2"), actionButton("hideInvoice", "Hide Invoice",style = "color:white;background-color: orange;"), uiOutput("addBiocheckDetails"), uiOutput("addTBRADetails")),
                   #DT::DTOutput("ToDo")
                   #),
                 #tabPanel(
                   #value = "lab_submissions",title = "Lab Submissions",
                   #checkboxInput("chbx_submission","Lab Submissions",FALSE),
                   #radioButtons("rbtn_submission","", choices = c("submission form" = "Lab","invoice" = "Agrihealth")),
                   #splitLayout(cellWidths = c("170px","70px"), actionButton("generateLabSubmission", "Generate Submission"), actionButton("help4", "Help",style = "color:white;background-color: green;")), 
                   #tags$div(
                     #tags$br()),
                   #splitLayout(cellWidths = c("170px","70px"),actionButton("deleteSubmission", "Delete Submission", style = "color:white;background-color: orange;"), actionButton("help5", "Help",style = "color:white;background-color: green;")),
                   #uiOutput("submissionID"),
                   #actionButton("deleteInvoice", "Delete Invoice"),
                   #actionButton("markSent", "Mark Sent"),
                   #dateInput("invoiceDate", "Invoice Date",value = today()),
                   #splitLayout(cellWidths = c("120px","120px"), numericInput("fee_postage", "Fee Postage", NULL, width = "90px"), numericInput("fee_Lab", "Fee Lab", NULL, width = "90px")),
                   #textInput("laboratory", "Laboratory"),
                   #textInput("description_Lab", "Description"),
                   #textInput("tests_Lab", "Tests"),
                   #textInput("comments_Lab", "Comments"),
                   #actionButton("generatevisitsGiven", "Generate Visits Entitled"),
                   #uiOutput("farms_invoices"),
                   #numericInput("visitsE", "Visits Entitled To:", 0),
                   #numericInput("visitsR", "Free Visits Recieved:", 0),
                   #checkboxInput("charge_Lab", "Charge:", T),
                   #DT::DTOutput("labSubmission"),
                   #DT::DTOutput("Louise"),
                 #tags$div(
                     #tags$br()),
                     #splitLayout(cellWidths = c("100px","60px"),actionButton("addReport", "add report"), actionButton("help6","Help",style = "color:white;background-color: green;")),
                 #textInput("lab_report_name","name"),
                  #textInput("lab_report_description","description"),
                   #textInput("lab_report_hyperlink","hyperlink"),
                   #splitLayout(cellWidths = c("90px","90px","600px"),actionButton("generateLabReports", "Reports"),actionButton("deleteLabReports","delete",style = "color:white;background-color: orange;"),uiOutput("tab")),
                   #DT::DTOutput("tabl2"),
                 #tags$div(
                 #tags$br(),
                 #tags$hr(),
                #tags$br()),
                   #actionButton("addDataReport", "Import HIPRA data"),
                 #tags$div(
                   #tags$br()),
                   #splitLayout(cellWidths = c("110px","200px","200px"),
                   #radioButtons("rbtn_lab", "By Date or Farm", c("farm"="name","date"="Date")),
                   #uiOutput("lab_select"),
                   #uiOutput("farms_lab"),
                               #br(),br(),br(),br(),br(),br(),br(),br(),br(),br(),br()),
                   #tags$head(tags$style(HTML("
                                             #.shiny-split-layout > div {
                                             #overflow: visible;
                                             #}
                                             #"))),
                   #plotlyOutput("labData_plot", width = "100%", height = "50%")
                 #)
                  tabPanel(
                    value = "fieldsman",title = "Fieldsman",
                    plotOutput("mortality_monthly"),
                    splitLayout(checkboxInput("include_fieldReport","Include field report",FALSE), checkboxInput("include_sowReport","Include report by Source",FALSE), hidden(downloadButton('downloadReport3', "Download", style = "color:white;background-color: green;")),hidden(checkboxInput("chbx_includeDeleted2", "Include deleted batches", FALSE)), checkboxInput("group", "Group pigs", FALSE),checkboxInput("reveal_sold", "Show sold pigs", FALSE)),
                    tags$div(
                      tags$br()),
                    splitLayout(cellWidths = c("15%","15%","10%","15%","10%","10%","10%"),actionButton("refreshField_report","Refresh"),actionButton("next_farm","next farm"),actionButton('clearFieldReport', 'Clear Rows'),actionButton("close_batch2","Record without Closing",style = "color:white;background-color: orange;"),actionButton("close_batch","Close Batch",style = "color:white;background-color: red;"),actionButton("delete_batch","Delete Batch",style = "color:white;background-color: red;"),actionButton("help16", "Help",style = "color:white;background-color: green;")),
                    tags$div(
                    tags$br()),
                    tags$div(
                    tags$br()),
                    tags$style("#changesmade {font-size:20px;
               color:red;
               display:block; }"),
                    textOutput("changesmade"),
                    #splitLayout(actionButton("delete_batch","Delete",style = "color:white;background-color: red;"),actionButton("help17", "Help",style = "color:white;background-color: green;")),
                    DTOutput("field_report"),
                    #actionButton("addField_report","add"),
                    #dateInput("dateIn", "date delivered",value = today()),
                    #actionButton("createGroup", "create group"),
                    #DTOutput("grouping_table"),
                    tags$div(
                    tags$br(),
                    tags$hr()),
                    radioButtons("in_or_out","In or out", c("In"="pigs_in","out"="pigs_out", "In and out" = "pigs_inout")),
                    airDatepickerInput("dateIn", "date delivered",value = today()),
                    selectInput("farms_fieldsman","Farm pigs delivered to",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name), multiple = TRUE),
                    selectInput("farms_source2","source farm",c("",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name)), selected = NULL),
                    #selectInput("deliveredTo","farm pigs delivered to",c("",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name)),selected = NULL),
                    numericInput("source_pigs", "number of pigs delivered", 0),
                    numericInput("source_weight", "average weight", 0),
                    actionButton("addBatch", "Submit",style = "color:white;background-color: green;")
                    ),
                tabPanel(
                  value = "farmer",title = "Farmer",
                  checkboxInput("displayMB", "Display last 18 months of treatments as Medicine Book", F),
                  selectInput("farms_farmer","farm recording",suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% arrange(name) %>% distinct(name) %>% pull(name), multiple = FALSE),
                  DTOutput("batches_farmer"),
                  tabsetPanel(
                  tabPanel(
                    value = "mortality",title = "Mortality",
                    airDatepickerInput("deathDay", "Date died",value = today()),
                    numericInput("numofPigs_farmer","How many",1),
                    selectInput("onsetofDeath_farmer","Onset",c("Sudden","Short","Long")),           
                    selectInput("typeofDeath_farmer","Why",c("Meningitis", "Glassers","Cull","Tail bitten","Not Known")),
                    actionButton("addMortality_farmer", "Add",style = "color:white;background-color: green;"),
                    actionButton("confirmMortality_farmer", "Confirm",style = "color:white;background-color: orange;"),
                    actionButton("deleteMortality_farmer", "Delete",style = "color:white;background-color: red;"),
                    tags$div(
                      tags$br(),
                      tags$br()),
                    DTOutput("mortality_farmer")
                    ),
                  tabPanel(
                    value = "medicine",title = "Medicine",
                    tags$div(
                      tags$br(),
                      tags$br()),
                    splitLayout(hidden(actionButton("finished_delivery","finished",style = "color:white;background-color: orange;")),textInput("farmer_resolution","Resolution"), checkboxInput("chbx_seeFinished", "See Finished",FALSE)),
                    DTOutput("drugs_table"),
                    tags$div(
                      tags$br(),
                      tags$br()),
                    airDatepickerInput("trtDay", "Date treated",value = today()),
                    numericInput("trtNumPigs","Number of pigs",1),
                    numericInput("trtVolume","Total",1),
                    textInput("trtLocation","Location"),           
                    textInput("trtMark","Mark"),
                    selectInput("disease_farmer","Reason",c("","anti-inflamatory, pain killer","coughing, respiratory","meningitis","lame, not mycoplasma","scour, not salmonella","salmonella", "mycoplasma lameness", "oedema disease", "post weaning scour","ileitis", "HBS (bloody guts)", "tail bitten", "wounds", "worms, mange", "sick pen", "MMA", "vaccine", "reproductive","leptospirosis", "stock item")),
                    splitLayout(actionButton("addTreatment","Add treatment", style = "color:white;background-color: green;"),actionButton("deleteTreatment","Delete treatment", style = "color:white;background-color: red;")),
                    DTOutput("treatments_table"),
                    tags$div(
                      tags$br()),
                    tags$hr(style="border-color: purple;"),
                    tags$div(
                      tags$br()),
                    tags$div(
                      tags$br()),
                    DTOutput("medicine_book")
                  ),
                  tabPanel(
                    tags$div(
                      tags$br(),
                      tags$br()),
                    hidden(actionButton("addTails","Add",style = "color:white;background-color: orange;")),
                    #DTOutput("drugs_table"),
                    #tags$div(
                    #tags$br(),
                    #tags$br()),
                    airDatepickerInput("tailDay", "Date occured",value = today()),#,airDatepickerInput("trtDay2", "date finished course",value = today())),
                    #numericInput("trtNumPigs","number of pigs",1),
                    #numericInput("trtVolume","total",1),
                    #textInput("trtLocation","Location"),           
                    #textInput("trtMark","Mark"),
                    selectInput("tailSeverity","Severity",c("Mild","Moderate","Severe")),
                    textInput("tailLocation","Location"),
                    textInput("tailComment","Comment"),
                    #splitLayout(actionButton("addTreatment","add treatment"),actionButton("deleteTreatment","delete treatment", style = "color:white;background-color: red;"),actionButton("loadTreatment","load treatment"),),
                    hidden(actionButton("deleteTails","Delete",style = "color:white;background-color: orange;")),
                    DTOutput("tails_table"),
                    title = "Tail biting",padding =  2
                  ),
                  tabPanel(
                    tags$div(
                      tags$br(),
                      tags$br()),
                    airDatepickerInput("visit_date", "Date",value = today()),#,airDatepickerInput("trtDay2", "date finished course",value = today())),
                    selectizeInput("visit_person","Visitor","",, options = list(create = TRUE)),
                    textInput("visit_plate","License plate"),
                    numericInput("visit_pigFree","Pig Free Days",0),
                    #textInput("visit_plate","License plate",""),
                    textInput("visit_idShown","ID shown","Yes"),
                    textInput("visit_photography","Photography", "No"),
                    selectizeInput("visit_last","Last visit", ""),
                    textInput("visit_reason","Reason", ""),
                    #var_reason = input$visit_reason
                    #splitLayout(actionButton("addTreatment","add treatment"),actionButton("deleteTreatment","delete treatment", style = "color:white;background-color: red;"),actionButton("loadTreatment","load treatment"),),
                    splitLayout(actionButton("visit_add","Add Visit",style = "color:white;background-color: orange;"),actionButton("visit_delete","delete visit",style = "color:white;background-color: red;")),
                    DTOutput("visit_table"),
                    title = "Visit Book",padding =  2
                  )
                  )
                  )
                
###########end tab
      ) # tabset panel
    ) #main
  ) # sidebarlayout
))) # fluid page and shiny