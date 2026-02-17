###VHP Anual
####### disease surveillance ##############

#GLMApps 2025-10-22 Start ###############################
# ---- Load .Renviron from project directory ----
if (Sys.getenv("DB_HOST") == "") {
  renv_path <- file.path(getwd(), ".Renviron")
  if (file.exists(renv_path)) {
    message("â Loading .Renviron from ", renv_path)
    readRenviron(renv_path)
  } else {
    message("â ï¸ .Renviron file not found in ", getwd())
  }
  # ---- Optional: verify the environment ----
  message("ð Environment test:")
  message("DB_HOST: ", Sys.getenv("DB_HOST"))
  message("DB_NAME: ", Sys.getenv("DB_NAME"))
  message("DB_USER: ", Sys.getenv("DB_USER"))
  message("DB_PASS: ", ifelse(Sys.getenv("DB_PASS") != "", "***", "(empty)"))
  
  # ----Test Environment variables are available
  message("Environment test: ", Sys.getenv("DB_HOST"))
}
#GLMApps 2025-10-22 End #################################

#GLMApps 2025-10-29 Start ###############################

# ---- Ensure Pandoc is available for RMarkdown ----

# Define the standard Windows Pandoc installation path
pandoc_path <- "C:/Program Files/Pandoc"

# Check if the path exists before setting it
if (dir.exists(pandoc_path)) {
  Sys.setenv(RSTUDIO_PANDOC = pandoc_path)
} else {
  warning("Pandoc not found at 'C:/Program Files/Pandoc'. Please install Pandoc or adjust the path.")
}

# Optional sanity check (helpful in logs)
if (requireNamespace("rmarkdown", quietly = TRUE)) {
  message("Pandoc detected at: ", rmarkdown::find_pandoc()$dir)
} else {
  warning("rmarkdown package not found. Please install it with install.packages('rmarkdown').")
}
#GLMApps 2025-10-29 End ###############################

#library(dplyr)
library("DT")
#library(ggplot2)
library(RCurl)
library(glue)
library(reshape2)
#library(dtplyr)
#library(binom)
library(scales)
library(png)
library(grid)
#library(purrr)
#library(lubridate)
#library(XML)
library(gridExtra)
#library(rdrop2)
library(rsconnect)
#library(binom)
#library(XML)
library(rvHPDT)
library(repmis)
library(pander)
library(splines)
#library(ggvis)
#library(googleVis)
#library(tidyr)
library(RColorBrewer)
#library(stringr)
#library(shinyIncubator)
library(grDevices)
library(gtable)
library(xml2)
library("mgcv")
#library("DT")
library("plotly")
library(htmltools)
require("shiny")
library("rmarkdown")
library(randomcoloR)
library(RMySQL)
library(pool)
library(DBI)
library(toOrdinal)
library(shinyjs)
library(rsconnect)
library(tidyverse)
library(ggrepel)
library("shinydashboard")
#library("shinycssloaders")
library(shinyauthr)
library("tinytex")
library(stringi)
#library(shiny)
library(shinymanager)
library(scrypt)
library(shinyWidgets)
library(RSQLite)
#library(markdown)
library(kableExtra)
library(lme4)



#GLMApps 2025-10-22 Start ###############################
#Original Pool statement  
#pool <- dbPool(
#  drv = RMySQL::MySQL(),
#  dbname = "Test_01",
#  host = "masterusername.czvvuqb3rmy8.eu-west-1.rds.amazonaws.com",
#  username = "masterUsername",
#  password = "passwordAgri"
#)

pool <- dbPool(
  drv = RMySQL::MySQL(),
  dbname   = Sys.getenv("DB_NAME"),
  host     = Sys.getenv("DB_HOST"),
  user     = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASS"),
  port     = 3306
)
#GLMApps 2025-10-22 End #################################


onStop(function() {
  poolClose(pool)
})

options(mysql = list(
  "host" = "rds-mysql-10mintutorial.czvvuqb3rmy8.eu-west-1.rds.amazonaws.com",
  "port" = 3306,
  "user" = "masterUsername",
  "password" = "passwordAgri"
))
databaseName <- "Test_01"

#pool <- dbPool(
  #drv = RMySQL::MySQL(),
  #dbname = "Test_01",
  #host = "shinyrestored06may.czvvuqb3rmy8.eu-west-1.rds.amazonaws.com",
  #username = "masterUsername",
  #password = "Julieamazon123"
#)



  rv <- reactiveValues(result = "Initial Result")

  getOrdinalNumber1 <- function(num) {
    result <- ""
    if (!(num %% 100 %in% c(11, 12, 13))) {
        result <- switch(as.character(num %% 10), 
            "1" = {paste0(num, "st")}, 
            "2" = {paste0(num, "nd")},
            "3" = {paste0(num, "rd")},
            paste0(num, "th"))
    } else {
        result <- paste0(num, "th")
    }
    result
  }
  
  getQuarters <- function(x) {
    return(paste(ifelse(as.numeric(substring(x, 6, 7)) <4,"Q1",ifelse(as.numeric(substring(x, 6, 7)) < 7,"Q2",ifelse(as.numeric(substring(x, 6, 7)) < 10,"Q3","Q4"))),as.numeric(substring(x, 1, 4))))
  }
  
  substrRight <- function(x, n){
    substr(x, nchar(x)-n+1, nchar(x))
  }
  
  getFarmID = function (x) {
    ##req(credentials()$user_auth)
    mm = suppressWarnings(tbl(pool, "farmList")) %>% filter(vet_code == "Peddars") %>% data.frame()
    if (x %in% mm$name) {
      mm = filter(mm, name %in% x) %>% pull(farm_id)
      return(mm)
    } else {
      return(x)
    }
  }  
  
  
  prepareAIMs = function (var_comments = F, var_normal = T, var_EP0 = F) {
    if (var_comments == F) {
      wds_farm_exam = tbl(pool, "examinations") %>% left_join(tbl(pool,"farmList"),by = "farm_id") %>% select(examination_id, DateAssessed, name, normal, EP0, Country, slap_mark)
    } else {
      wds_farm_exam = tbl(pool, "examinations") %>% left_join(tbl(pool,"farmList"),by = "farm_id") %>% select(examination_id, DateAssessed, name, normal, EP0, Country, slap_mark, comments)  
    }
    if (var_normal == T) {
      wds_farm_exam = wds_farm_exam %>% filter(normal == T) 
    }
    wdsMonthTotals = suppressWarnings(tbl(pool, "BPHS_pig")) %>% 
      group_by (examination_id, quarters) %>%  
      summarise(epLungs=sum(EP>0), plLungs=sum(PL>0), pcLungs=sum(PC>0), ppcLungs=sum(PPC>0), ppaLungs=sum(PPA>0), msLungs = sum(MS >0), viralLungs=sum(Viral>0), retainedLungs=sum(retained>0),ep10Lungs=sum(ep10>0),TotalEP=sum(EP),pigs_examined=n(),  pl2lungs =  sum(PL>1)) %>% 
      mutate(ProportionEP = epLungs/(pigs_examined-retainedLungs),ProportionPL = plLungs/(pigs_examined-retainedLungs), ProportionAPP = (ppaLungs + ppcLungs)/(pigs_examined-retainedLungs), ProportionMS = msLungs/pigs_examined, ProportionEP10 = ep10Lungs/(pigs_examined-retainedLungs), ProportionPC = pcLungs/(pigs_examined-retainedLungs), ProportionViral = viralLungs/(pigs_examined-retainedLungs), retained = retainedLungs/pigs_examined, AvEP = TotalEP/(pigs_examined-retainedLungs), ProportionPL2 = pl2lungs/(pigs_examined-retainedLungs), pigs = pigs_examined) %>%
      select(examination_id, quarters,ProportionPL, ProportionEP, ProportionPC, ProportionEP10, ProportionAPP, retained, ProportionMS, ProportionViral, AvEP, ProportionPL2, pigs) %>% 
      inner_join(wds_farm_exam, by = "examination_id") %>% 
      mutate(ProportionAPP = ifelse(normal==0,NA,ProportionAPP), retained = ifelse(normal==0,NA,retained))
    if (var_EP0 == T) {
      wdsMonthTotals = wdsMonthTotals %>% mutate(AvEP = ifelse(EP0==1,NA,AvEP),ProportionEP10 = ifelse(EP0==1,NA,ProportionEP10),ProportionEP = ifelse(EP0==1,NA,ProportionEP))
    }
    return(wdsMonthTotals)
  }
  
  
  
str_break = function(x, width = 80L) {
  n = nchar(x)
  if (n <= width) return(x)
  n1 = seq(1L, n, by = width)
  n2 = seq(width, n, by = width)
  if (n %% width != 0) n2 = c(n2, n)
  substring(x, n1, n2)
}


#prepareAIMs = function (var_comments = F, var_normal = T, var_EP0 = F) {
  #conn <- poolCheckout(pool)
 # mm = ifelse(var_comments == F,"t1.slap_mark", "t1.slap_mark, t2.comments")
 # nn = ifelse(var_normal == T, paste0("WHERE t2.normal = ",1),"")
  #sql = sprintf("SELECT t2.examination_id, t2.DateAssessed, t1.name, t2.normal, t2.EP0, t2.Country,  %s
        #        FROM examinations t2
        #        JOIN farmList t1 on t1.farm_id = t2.farm_id
        #        %s", mm, nn)
  #wds_farm_exam = dbGetQuery(conn, sql) %>% collect()
  #poolReturn(conn)
  #wdsMonthTotals = suppressWarnings(tbl(pool, "BPHS_pig")) %>% 
    #group_by (examination_id, quarters) %>%  
    #summarise(epLungs=sum(EP>0), plLungs=sum(PL>0), pcLungs=sum(PC>0), ppcLungs=sum(PPC>0), ppaLungs=sum(PPA>0), msLungs = sum(MS >0), viralLungs=sum(Viral>0), retainedLungs=sum(retained>0),ep10Lungs=sum(ep10>0),TotalEP=sum(EP),pigs_examined=n(),pl2lungs =  sum(PL>1), tails =  sum(Tail>0)) %>% 
    #mutate(ProportionEP = epLungs/(pigs_examined-retainedLungs),ProportionPL = plLungs/(pigs_examined-retainedLungs), ProportionAPP = (ppaLungs + ppcLungs)/(pigs_examined-retainedLungs), ProportionMS = msLungs/pigs_examined, ProportionEP10 = ep10Lungs/(pigs_examined-retainedLungs), ProportionPC = pcLungs/(pigs_examined-retainedLungs), ProportionViral = viralLungs/(pigs_examined-retainedLungs), retained = retainedLungs/pigs_examined, AvEP = TotalEP/(pigs_examined-retainedLungs), ProportionPL2 = pl2lungs/(pigs_examined-retainedLungs), tails = tails/pigs_examined, pigs = pigs_examined) %>%
    #select(examination_id, quarters,ProportionPL, ProportionEP, ProportionPC, ProportionEP10, ProportionAPP, retained, ProportionMS, ProportionViral, AvEP, ProportionPL2, pigs, tails) %>% 
    #collect() %>% 
    #inner_join(wds_farm_exam, by = "examination_id") %>% 
    #mutate(ProportionAPP = ifelse(normal==0,NA,ProportionAPP), retained = ifelse(normal==0,NA,retained))
  #if (var_EP0 == T) {
    #wdsMonthTotals = wdsMonthTotals %>% mutate(AvEP = ifelse(EP0==1,NA,AvEP),ProportionEP10 = ifelse(EP0==1,NA,ProportionEP10),ProportionEP = ifelse(EP0==1,NA,ProportionEP))
  #}
  #return(wdsMonthTotals)
#}

countRows = function(x) {
  conn <- poolCheckout(pool)
  res = dbSendQuery(conn, statement = paste0("SELECT COUNT(*) FROM ",x))
  mm = fetch(res, n = -1)
  poolReturn(conn)
  return(as.integer(mm))
}

#preparePharmacy <- function (var_delete = 0, var_appoved = 0) {
  #conn <- poolCheckout(pool)
  #mm = paste0("WHERE t2.deleted = ",var_delete)
  #sql = sprintf("SELECT t2.id, t2.from, t1.name, t2.date, t2.product_id, t4.product,  t2.batch_number, t4.wd, t3.price, t3.expiry, t2.quantity, t2.disease, t2.user, t2.resolution
               # FROM pharmacy t2
               # JOIN farmList t1 on t1.farm_id = t2.farm_id
               # JOIN batchNumbers t3 on t3.batch_number = t2.batch_number AND t3.product_id = t2.product_id
               # JOIN products t4 on t4.id = t2.product_id
               # %s",mm
               # )
  #wds_pharmacy = dbGetQuery(conn, sql)
  #if (var_appoved == 0) {
   # wds_pharmacy = wds_pharmacy %>% anti_join(tbl(pool, "pharmacy_approvals") %>% data.frame(), by = c("id" = "pharmacy_id"))
  #} else if (var_appoved == 1) {
    #wds_pharmacy = wds_pharmacy %>% inner_join(tbl(pool, "pharmacy_approvals") %>% select(pharmacy_id, "approved_by" = user) %>% data.frame(), by = c("id" = "pharmacy_id"))
  #}
  #poolReturn(conn)
  #wds_pharmacy
#}


preparePharmacy7 <- function (var_delete = 0, var_appoved = 0) {
  wds_pharmacy = tbl(pool, "pharmacy") %>% filter(deleted == F) %>% select(id, from, date, product_id, batch_number, quantity, farm_id, disease, user, resolution) %>% 
    inner_join(tbl(pool, "farmList") %>% select(name, farm_id), by = "farm_id") %>% 
    inner_join(tbl(pool, "batchNumbers") %>% select(batch_number, product_id, price, expiry), by = c("batch_number" = "batch_number", "product_id" = "product_id")) %>% 
    inner_join(tbl(pool, "products") %>% select(id, product, wd), by = c("product_id" = "id")) %>% 
    select(id, from, name, date, product_id, product, batch_number, wd, price, expiry, quantity, disease, user, resolution)
  if (var_appoved == 0) {
    wds_pharmacy = wds_pharmacy %>% anti_join(tbl(pool, "pharmacy_approvals"), by = c("id" = "pharmacy_id"))
  } else if (var_appoved == 1) {
    wds_pharmacy = wds_pharmacy %>% inner_join(tbl(pool, "pharmacy_approvals") %>% select(pharmacy_id, "approved_by" = user), by = c("id" = "pharmacy_id"))
  }
  wds_pharmacy
}

prepareScripts <- function (var_approved = FALSE, var_mailed = FALSE, var_cph = 0) {
  conn <- poolCheckout(pool)
  nn = ""
  if (var_cph == 1) {
    nn = ", t1.cph, t5.type"
  }
  mm = paste0("WHERE t2.approved = ",var_approved, " AND t2.mailed = ",var_mailed)
  sql = sprintf("SELECT t2.id, t2.ref_id, t1.name%s, t6.name AS deliveredTo, t2.date, t5.feed, t3.product, t2.pig_numbers, t2.inclusion, t4.active, t4.concentration, t3.wd, t2.feed_qty1, t2.feed_qty2, t3.authorisation_num, t2.mill, t2.instructions, t2.disease, t2.meta, t2.resolution, t2.vet 
                FROM scripts_peddars t2
                JOIN farmList t1 on t1.farm_id = t2.farm_id
                JOIN feedList t5 on t2.feed_id = t5.id
                JOIN inFeed t3 on t2.product_id = t3.id
                JOIN activeIngredients t4 on t4.inFeed_id = t3.id
                JOIN farmList t6 on t2.farm_id_delivery = t6.farm_id
                %s
                ORDER BY t2.id DESC", nn, mm)
  wds_scripts = dbGetQuery(conn, sql)
  poolReturn(conn)
  wds_scripts 
}

divide_evenly = function (n, x) {
  s = trunc(x/n)
  n2 = x - trunc(x/n) * n
  return(c(rep(s,n - n2), rep(s+1,n2)))
}

prepareBatches <- function (var_farm, deleted = FALSE) {
  #var_deleted = as.integer(var_deleted)
  var_deleted = FALSE
  if (isolate(length(deleted))!= 0) {
    var_deleted = isolate(deleted)
  }
  if (var_deleted == FALSE) {
    mm = paste0("WHERE t2.name = '",var_farm,"' AND t1.deleted = ",var_deleted)
    nn = ""
  } else if (var_deleted == TRUE) {
    mm = paste0("WHERE t2.name = '",var_farm,"'")
    nn = paste0(", t1.deleted")
  }
  conn <- poolCheckout(pool)
  sql = sprintf("SELECT t1.id, t2.name, t3.name AS 'source', t1.date, t1.pigs, t1.av_weight, t1.mortality %s 
                FROM batch_peddars t1
                JOIN farmList t2 on t1.farm_id = t2.farm_id
                JOIN farmList t3 on t1.source_id = t3.farm_id
                %s ORDER BY date DESC", nn, mm)
  wds_batches = dbGetQuery(conn, sql)
  poolReturn(conn)
  wds_batches
  }



####################################################################################################
####################################################################################################

# functions

trim <- function (x) gsub("^\\s+|\\s+$", "", x)
trim.trailing <- function (x) sub("\\s+$", "", x)


# read in datasets

values = reactiveValues()

prepareVHP <-  function () {
  conn <- poolCheckout(pool)
  sql = sprintf("SELECT t1.id, t1.visit_id, t1.input_actions1,t1.input_actions2,
                t1.report, t1.laboratory,
                t1.BPHS, t2.farm_id, t2.date, t2.type, t3.name, t1.Medication
                FROM visit_reports t1
                JOIN visits t2 on t2.visit_id = t1.visit_id
                JOIN farmList t3 on t3.farm_id = t2.farm_id
                WHERE vet_code = 'Peddars'")
                
                mm = dbGetQuery(conn, sql) %>% mutate(id = paste0(name, type, date))
                poolReturn(conn)
return(mm)
}


spitOutScriptTable = function (var_approved = 0,var_mailed = 0, var_search = F) {
  DT::renderDT({
    var_caption =  ifelse(var_approved == 0,"scripts requested",ifelse(var_mailed == 0, "scripts approved not mailed","scripts mailed")) 
    var_scrolly = ifelse(var_mailed == 1, "600", "150")
    #aa = prepareScripts(var_approved, var_mailed)
    #aa = which(is.na(aa$resolution))
    #print(aa)
    prepareScripts(var_approved, var_mailed) %>%
      mutate(vet = ifelse(vet == 1,"Iain",ifelse(vet == 2, "Hannah", ifelse(vet == 3, "Steve","Peter")))) %>%
      datatable(caption = var_caption,escape = FALSE, rownames = FALSE, selection = 'single', options = list(scrollY = var_scrolly,
                                                                                                                     scrollX = TRUE,
                                                                                                                     fillContainer = T,
                                                                                                                     class = "display",
                                                                                                                     searching = var_search,
                                                                                                                     paging = FALSE
      )
      ) %>%
      formatStyle("resolution", target = 'row', backgroundColor = styleEqual(NA, "lightblue")) #%>%
      #formatStyle(3, target = 'row', backgroundColor = styleEqual(, "red"))
  })
}







#preparePOARs <-  function () {
  #conn <- poolCheckout(pool)
  #sql = sprintf("SELECT t1.InputDate, t3.name, t1.ClientAccNo, t2.product, t2.active, t1.Qty, t2.concentration, t2.hundred_kg_daily_dose, t2.pack_size, t2.type, t1.Quarters
                #FROM poars t1
                #JOIN products t2 on t2.product_id = t1.product_id
                #JOIN farmList t3 on  t3.client_number = t1.ClientAccNo")
  #mm = dbGetQuery(conn, sql) %>% collect() %>% rename(Date = InputDate) %>%
    #mutate(DailyDoses = as.numeric(concentration)*as.numeric(pack_size)/(hundred_kg_daily_dose)) %>% 
    #select(Date, "Name" = name, ClientAccNo, product, active, WD, Qty, DailyDoses, pack_size, type, Quarters)
  #poolReturn(conn)
  #return(mm)
#}

#preparePOARs <-  function () {
  #conn <- poolCheckout(pool)
  #sql = sprintf("SELECT t1.InputDate, t3.name, t1.ClientAccNo, t2.product, t2.active, t2.WD, t1.Qty, t2.concentration, t2.hundred_kg_daily_dose, t2.pack_size, t2.type, t1.Quarters
                #FROM poars t1
                #JOIN products t2 on t2.product_id = t1.product_id
                #JOIN farmList t3 on  t3.client_number = t1.ClientAccNo")
  #mm = dbGetQuery(conn, sql) %>% collect() %>% rename(Date = InputDate) %>%
    #mutate(DailyDoses = as.numeric(concentration)*as.numeric(pack_size)/(hundred_kg_daily_dose)) %>% 
    #select(Date, "Name" = name, ClientAccNo, product, active, WD, Qty, DailyDoses, pack_size, type, Quarters)
  #poolReturn(conn)
  #return(mm)
#}



#prepareFeedAMs <-  function () {
  #conn <- poolCheckout(pool)
  #sql = sprintf("SELECT t1.EffDate, t4.name, t1.ClientAccNo, t1.FeedName, t2.product, t2.active, t2.concentration, t2.DoseRate, t1.KgPerTon, t2.type, t3.feedType, t1.Quarters
                #FROM scripts t1
                #JOIN InFeed3 t2 on t2.id = t1.product_id
                #JOIN feedTypes t3 on t3.FeedName = t1.FeedName
                #JOIN farmList t4 on t1.ClientAccNo = t4.client_number")
  #aa = data.frame("feedType" = c("creep","link","weaner", "grower","finisher"),"feedFactor" = c(3.5,6.3,12,35,190), stringsAsFactors = FALSE)
  #mm = dbGetQuery(conn, sql) %>% collect() %>% rename(Date = EffDate) %>% left_join(aa, by = "feedType") %>%
    #mutate(DailyDoses = as.numeric(concentration)*feedFactor*KgPerTon/(12*DoseRate*100)) %>% 
    #select(Date, "Name" = name, product, active, DailyDoses, type)
  #poolReturn(conn)
  #return(mm)
#}

#prepareScripts <- function () {
  #conn <- poolCheckout(pool)
  #sql = sprintf("SELECT  t3.name, t1.ClientAccNo, t1.EffDate, t1.FeedName, t2.product, t1.KgPerTon, t1.Disease, t1.Quarters, t1.Month, t2.Alias, t2.inclusion1, t2.indication, t2.WD
                #FROM scripts t1
                #JOIN InFeed3 t2 on t2.id = t1.product_id
                #JOIN farmList t3 on  t3.client_number = t1.ClientAccNo")
  #mm = dbGetQuery(conn, sql) %>% collect() %>% arrange(as.character(EffDate)) %>%
    #mutate (Quarters = factor(Quarters, ordered = TRUE)) %>% rename(Farm = name) %>% data.frame()
  #poolReturn(conn)
  #return(mm)
#}

dfUsers = suppressWarnings(tbl(pool, "users"))

#prepareDiseaseStatus <- function () {
  #wds_farmList = suppressWarnings(tbl(pool, "farmList") %>% select(farm_id, slap_mark, name) %>% collect())
  #wds_diseaseStatus = suppressWarnings(tbl(pool, "diseaseStatus") %>% collect() %>% left_join(wds_farmList, by = "farm_id") %>% select(ID, name, slap_mark, attribute, value, date1, date2))
  #wds_diseaseStatus$slap_mark = factor(wds_diseaseStatus$slap_mark)
  #wds_diseaseStatus$attribute = factor(wds_diseaseStatus$attribute)
  #return(wds_diseaseStatus)
#}


img <- readPNG(file.path(paste0(getwd(),"/www/Peddars_Pigs.png")))
img2 <- readPNG(file.path(paste0(getwd(),"/www/logo_Red_Tractor.png")))


#prepareInjectables <- function () {
  #conn <- poolCheckout(pool)
  #sql = sprintf('SELECT  t1.*,t2.product, t2.WD, CONCAT(t2.product, ", ", t1.dose, " ",t1.treatment_course, ", ",t2.WD, " days withdrawal ")  AS theLot
              #FROM injectables t1
              #JOIN products t2 on t2.product_id = t1.product_id')
  #mm = dbGetQuery(conn, sql) 
  #poolReturn(conn)
  #return(mm)
#}

#prepareVaccinations = function () {
  #conn <- poolCheckout(pool)
  #sql = sprintf('SELECT  t1.*, CONCAT(t1.Name, ". ", t1.Dose, ", to  ",t1.Target)  AS theLot
                #FROM vaccinations t1')
  #mm = dbGetQuery(conn, sql) 
  #poolReturn(conn)
  #return(mm) 
#}

#prepareHealthData = function (condems = F, var_grouping = F) {
  #conn <- poolCheckout(pool)
  #mm = suppressWarnings(tbl(pool, "rosHealth"))
  #if (condems == F) {
  # plucks
  #mm = mm %>% collect() %>%  mutate(Date = as.Date(as.character(Date)))
    #if (var_grouping == T) {
      #mm$Date = ymd(format(as.Date(mm$Date), "%Y-%m-01"))
    #}
    #mm = mm %>% group_by(Date, Slap.No.) %>%
    #summarise("Total" = sum(as.numeric(Kill.Supply.No.), na.rm = TRUE),"Pleurisy" = sum(as.numeric(Pleurisy.No), na.rm = TRUE), "Milk.Spot" = sum(as.numeric(Milk.Spot), na.rm = TRUE), "Hearts" = sum(as.numeric(Hearts), na.rm = TRUE)) #%>%
 
  #} else {
    #condemnationsprint
    #mm = mm %>% collect() %>% mutate(Date = as.character(Date),Slap.No. = as.character(Slap.No.))
    #mm_names = names(mm)[c(2,4,6,10:33)]  
    #mm = select(mm, one_of(mm_names)) %>% data.frame()
    #mm$Date = ymd(format(as.Date(mm$Date), "%Y-%m-01"))
    #mm = mm %>% group_by(Date, Slap.No.) %>% summarise_all(funs(sum(., na.rm = TRUE)))
  #}
  #poolReturn(conn)
  #return(mm)
#}

#user_base <- data.frame(
  #user = c("User", "User2"),
  #password = c("pass", "pass22"), 
  #permissions = c("admin", "standard"),
  #name = c("User One", "User Two"),
  #stringsAsFactors = FALSE,
  #row.names = NULL
#ÃÂ©)

img1 <-  rasterGrob(as.raster(readPNG("./www/IainMortimer.png")), interpolate = FALSE)
img4 <-  rasterGrob(as.raster(readPNG("./www/Signature3.png")), interpolate = FALSE)
img6 <- readPNG(file.path(paste0(getwd(),"/www/Peddars_Pigs.png")))
img7 <- rasterGrob(as.raster(readPNG("./www/Signature7.png")), interpolate = FALSE)
img8 <- readPNG(file.path(paste0(getwd(),"/www/pig.png")))
img11 <- rasterGrob(as.raster(readPNG("./www/PeteThomson.png")), interpolate = FALSE)
img12 <- rasterGrob(as.raster(readPNG(file.path(paste0(getwd(),"/www/Peddars_Pigs.png")))), interpolate = FALSE)
img13 <- rasterGrob(as.raster(readPNG(file.path(paste0(getwd(),"/www/Peddars_PigsMill.png")))), interpolate = FALSE)
img14 <- rasterGrob(as.raster(readPNG(file.path(paste0(getwd(),"/www/HannahCowen.png")))), interpolate = FALSE)


values[["img1"]] = img1
values[["img4"]] = img4
values[["img6"]] = img6
values[["img7"]] = img7
values[["img8"]] = img8
values[["img11"]] =img11
values[["img12"]] =img12
values[["img13"]] =img13
values[["img14"]] = img14
