setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

library(tidyverse)
library(data.table)
library(openxlsx)
try(library(sf))
try(attachNamespace('sf'))
try(attachNamespace('data.table'))
try(attachNamespace('tidyverse'))

#Edit Parameters Here
file.CTL <- "Q:\\Projects\\14064\\_Run\\112_RMSFinal_1A\\PL_v2.52_2040.ctl"
project.routeid <- "909-95"
project.routesuffix <- "P"
FG.check <- c("901","902","906","901-95") #Routes with GTFS route_type 1
PFG.check <- c(as.character(seq(from = 920, to = 940)),as.character(seq(from = 9901, to = 9911))) #Routes with GTFS route_type 0

# Create Input Tables -----------------------------------------------------

path.Run <- gsub(basename(file.CTL),"",file.CTL)


CTL <- function(file_CTL){
  ctlread <- fread(file_CTL)
  colnames(ctlread) <- "Main"
  ctlread <- ctlread %>% 
    separate_wider_delim(cols = "Main",delim = "=",names = c("Parameter","Value"))
  return(ctlread)
}

CTL.gtfs <- temp.ctl.gtfs <- CTL(file.CTL)[13:552,] %>% 
  mutate(num = as.numeric(str_replace_all(str_sub(Parameter,start = nchar(Parameter)-2,end = nchar(Parameter)),"[()]","")),
         Parameter = str_replace_all(str_sub(Parameter,1,end = nchar(Parameter)-3),"[()]","")) %>% 
  filter(grepl("GTF",Parameter)) %>% 
  pivot_wider(id_cols = "num",names_from = "Parameter",values_from = "Value") %>% 
  group_by(GTFFileDataSuffix) %>% 
  mutate(Scenario = case_when(num == min(num) ~ "Existing",
                              num == min(num) + 4 ~ "No-Build",
                              .default = "Build")) %>% 
  filter(!(GTFFileDataSuffix == "")) %>% 
  pivot_wider(id_cols = c("GTFFileDataSuffix","GTFCalendarDay"),
              names_from = "Scenario",
              values_from = "GTFFileDataPrefix") %>% 
  filter(!(Existing == "" & `No-Build` == "" & Build == ""))


# Validate GTFS -----------------------------------------------------------


#Check Calendar Dates
check_GTFS_CD <- function(table_GTFS){
  print("Checking Calendar Dates")
  GTFS_CD <- do.call(rbind,lapply(unique(table_GTFS$GTFFileDataSuffix),function(i){
    print(i)
    CD.table.iter <- table_GTFS %>% 
      filter(GTFFileDataSuffix == i) %>% 
      pivot_longer(cols = c("Existing","No-Build","Build"),
                   names_to = "Scenario",
                   values_to = "Folder") %>% 
      mutate(CDinRange = F,
             MessageType = NA,
             Error = NA)
    CD.table.iter$GTFCalendarDay <- as.numeric(CD.table.iter$GTFCalendarDay)
    for(g in unique(CD.table.iter$Folder[CD.table.iter$Folder != ""])){
      print(g)
      if(file.exists(file.path(path.Run,"Inputs",g,"calendar.txt"))){
        cd.g <- fread(file.path(path.Run,"Inputs",g,"calendar.txt"))
        cd.g.start <- max(cd.g$start_date)
        cd.g.end <- min(cd.g$end_date)
        CD.table.iter$CDinRange[CD.table.iter$Folder == g] <- (CD.table.iter$GTFCalendarDay[CD.table.iter$Folder == g] >= cd.g.start & 
                                                                 CD.table.iter$GTFCalendarDay[CD.table.iter$Folder == g] <= cd.g.end)
        CD.table.iter$MessageType[CD.table.iter$Folder == g & CD.table.iter$CDinRange == F] <- "Error"
        CD.table.iter$Error[CD.table.iter$Folder == g & CD.table.iter$CDinRange == F] <- "CTL Calendar Date not in GTFS calendar.txt range."
      }
      else if(file.exists(file.path(path.Run,"Inputs",g,"calendar_dates.txt"))){
        cd.g <- fread(file.path(path.Run,"Inputs",g,"calendar_dates.txt")) %>% 
          filter(exception_type == 2)
        CD.table.iter$CDinRange[CD.table.iter$Folder == g] <- (!(CD.table.iter$GTFCalendarDay[CD.table.iter$Folder == g] %in% cd.g$date))
        CD.table.iter$MessageType[CD.table.iter$Folder == g & CD.table.iter$CDinRange == F] <- "Warning"
        CD.table.iter$Error[CD.table.iter$Folder == g & CD.table.iter$CDinRange == F] <- "CTL Calendar Date in GTFS calendar_dates.txt exception."
      } else {
        CD.table.iter$CDinRange[CD.table.iter$Folder == g] <- T
      }}
      return(CD.table.iter)
  })) %>% 
    ungroup() %>% 
    filter(Folder != "" & !is.na(Error)) %>%
    mutate(route_id = "N/A") %>% 
    relocate(route_id,.after = Folder) %>% 
    select(Scenario,Folder,route_id,MessageType,Error)
}

#Check scenario duplicate routes
check_GTFS_routedupe <- function(table_GTFS){
  print("Checking Duplicate Routes")
  routedupe.table.folders <- table_GTFS %>% 
    pivot_longer(cols = c("Existing","No-Build","Build"),
                 names_to = "Scenario",
                 values_to = "Folder")
  GTFS_routedupe <- do.call(rbind,lapply(unique(routedupe.table.folders$Scenario),function(i){
    print(i)
    GTFS_byscen <- routedupe.table.folders %>% 
      filter(Scenario == i & Folder != "")
    GTFS_routedupe_byscen <- rbindlist(lapply(unique(GTFS_byscen$Folder),function(g){
      print(g)
      GTFS_routedupe_GTFS <- fread(file.path(path.Run,"Inputs",g,"routes.txt")) %>% 
        select(route_id) %>% 
        mutate(Folder = g,
               Scenario = i)
      #print(colnames(GTFS_routedupe_GTFS))
      GTFS_routedupe_GTFS$route_id <- as.character(GTFS_routedupe_GTFS$route_id)
      if(file.exists(file.path(path.Run,"Inputs",g,"editlist.txt"))){
        GTFS_routedupe_editlist <- fread(file.path(path.Run,"Inputs",g,"editlist.txt"),fill = T,blank.lines.skip = T)[,1:2]
        colnames(GTFS_routedupe_editlist) <- c("command","parameter1")
        GTFS_routedupe_editlist <- GTFS_routedupe_editlist %>% 
          select(command,parameter1) %>% 
          filter(command == "ExcludeRoute")
        GTFS_routedupe_editlist$parameter1 <- as.character(GTFS_routedupe_editlist$parameter1)
        GTFS_routedupe_GTFS <- GTFS_routedupe_GTFS %>% 
          filter(!(route_id %in% GTFS_routedupe_editlist$parameter1))
      } else {
        print(paste0("No Editlist for Folder ",g))
      }
      return(GTFS_routedupe_GTFS)
    }))
    GTFS_routedupe_byscen.check <- GTFS_routedupe_byscen %>% 
      group_by(route_id,Scenario) %>%
      summarise(count = n()) %>% 
      filter(count > 1)
    error.GTFS_routedupe_byscen <- GTFS_routedupe_byscen %>% 
      filter(route_id %in% GTFS_routedupe_byscen.check$route_id) %>% 
      relocate(route_id,.after = Scenario) %>% 
      relocate(Folder,.after = Scenario) %>% 
      mutate(MessageType = "Error",
             Error = "Duplicate route_id detected in Scenario GTFS Folders. Update editlist.txt accordingly.")
  }))
}

check_GTFS_routetypes <- function(table_GTFS,FG_check,PFG_check){
  print("Checking Route Types")
  GTFS_RT <- do.call(rbind,lapply(unique(table_GTFS$GTFFileDataSuffix),function(i){
    print(i)
    RT.table.iter <- table_GTFS %>% 
      filter(GTFFileDataSuffix == i) %>% 
      pivot_longer(cols = c("Existing","No-Build","Build"),
                   names_to = "Scenario",
                   values_to = "Folder") %>% 
      mutate(FGStatusCorrect = T,
             MessageType = NA,
             Error = NA) %>% 
      select(-GTFCalendarDay)
    GTFS_RT_bind <- do.call(rbind,lapply(unique(RT.table.iter$Folder[RT.table.iter$Folder != ""]),function(g){
      RT.GTFS.iter <- fread(file.path(path.Run,"Inputs",g,"routes.txt")) %>% 
        select(route_id,route_type)
      RT.GTFS.iter$route_id <- as.character(RT.GTFS.iter$route_id)
      print(g)
      RT.GTFS.iter <- RT.GTFS.iter %>% 
        mutate(FGStatusCorrect = case_when(
          route_id == project.routeid & i == project.routesuffix ~ ifelse(route_type == 3,F,T),
          route_id %in% FG_check ~ ifelse(route_type == 1,T,F),
          route_id %in% PFG_check ~ ifelse(route_type == 0,T,F),
          route_id == "888" ~ ifelse(route_type == 2,T,F),
          .default = ifelse(route_type == 3,T,F))) %>% 
        filter(FGStatusCorrect == F) %>% 
        mutate(Scenario = "N/A",
               Folder = g,
               MessageType = "Warning",
               Error = ifelse(route_id == project.routeid & i == project.routesuffix,
                              "Project is coded as Type 3 (Regular Bus/Hwy BRT) - Use Type 0 for ABRT and Type 1 for LRT",
                              paste0("GTFS Route Type not coded as expected (LRT=1,ABRT=0,HwyBRT=3), got route type ",route_type)))
    return(RT.GTFS.iter)
  })) %>% 
    ungroup() %>% 
    filter(Folder != "" & !is.na(Error)) %>% 
    select(Scenario,Folder,route_id,MessageType,Error)
  }))
}

GTFS <- rbind(check_GTFS_CD(CTL.gtfs),
                        check_GTFS_routedupe(CTL.gtfs),
                        check_GTFS_routetypes(CTL.gtfs,FG.check,PFG.check)) %>% 
  arrange(MessageType)

# Check Fares -------------------------------------------------------------

check_Fares_XFR <- function(table_GTFS){
  xfr_table <- table_GTFS %>% 
    mutate(suffix2 = GTFFileDataSuffix,
           Found = F) %>% 
    pivot_wider(id_cols = "GTFFileDataSuffix",
                names_from = "suffix2",
                values_from = "Found")
  xfr_table[is.na(xfr_table)] <- F
  xfr_table <- xfr_table %>% 
    pivot_longer(cols = colnames(xfr_table)[colnames(xfr_table) != "GTFFileDataSuffix"],
                 names_to = "suffix2",
                 values_to = "Found") %>% 
    rename(suffix1= GTFFileDataSuffix)
  fares <- fread(file.path(path.Run,"Inputs","STOPS_Fare_Structure.ctl"),fill = T)[,1]
  colnames(fares) <- "Line"
  fares <- fares %>% 
    filter(grepl("XferFare",Line)) %>% 
    mutate(Line = str_replace_all(Line,"=",",")) %>% 
    separate_wider_delim(cols = "Line",
                         delim = c(","),
                         names = c("XferType","route1","suffix1","route2","suffix2","value")) %>% 
    mutate(suffix1 = str_replace_all(suffix1,"&",""),
           suffix2 = str_replace_all(suffix2,"&",""))
  fare.join <- left_join(xfr_table,fares,by = c("suffix1","suffix2")) %>% 
    mutate(MessageType = "Error",
           Error = paste0("Transfer not coded between suffices ",suffix1," & ",suffix2)) %>% 
    filter(is.na(value)) %>% 
    ungroup() %>% 
    select(MessageType,Error)
  return(fare.join)
}

Fares <- check_Fares_XFR(CTL.gtfs) %>% 
  arrange(MessageType)


# Check Stations ----------------------------------------------------------

check_Stations <- function(run_path,project_suffix){
  stations <- sf::st_read(file.path(run_path,"Inputs\\STOPSStations.shp")) %>% 
    as.data.frame() %>% 
    select(-geometry)
  stations.nostatgrp <- stations %>% 
    filter(STAT_GRP == 0) %>% 
    select(STOP_ID1,STATION,STATIONSEQ) %>% 
    mutate(MessageType = "Error",
           Error = "Station group not assigned - should match district number (or relevant stop group if suffix uses grouped route counts)")
  stations.negseq <- stations %>% 
    filter(STATIONSEQ < 0) %>% 
    select(STOP_ID1,STATION,STATIONSEQ) %>% 
    mutate(MessageType = "Warning",
           Error = "Negative stop sequence, suggest changing to 999 if non-project, or correct order if project")
  stations.nonewstations <- if(length(stations$STOP_ID1[stations$NEWSTATION != 0]) == 0){
    data.frame(STOP_ID1 = "N/A",
                  STATION = "N/A",
                  STATIONSEQ  = "N/A",
                  MessageType = "Error",
                  Error = "New stations not coded. New stations to be evaluated must be coded as NEWSTATION = 1")
  } else {
    data.frame(STOP_ID1 = "N/A",
                  STATION = "N/A",
                  STATIONSEQ  = "N/A",
                  MessageType = "Error",
                  Error = "New stations not coded. New stations to be evaluated must be coded as NEWSTATION = 1") %>% 
      filter(MessageType != "Error")}
  stations.newstationsnotproj <- stations %>% 
    filter(NEWSTATION != 0)
  stations.newstationsnotproj[is.na(stations.newstationsnotproj)] <- ""
  stations.newstationsnotproj <- stations.newstationsnotproj %>% 
    mutate(stopidsall = paste0(STOP_ID1,STOP_ID2,STOP_ID3,STOP_ID4)) %>% 
    filter(!grepl(paste0("&",project_suffix),stopidsall)) %>% 
    select(STOP_ID1,STATION,STATIONSEQ) %>% 
    mutate(MessageType = "Error",
           Error = "New Stations coded outside of designated project - remove new station not associated with the project")
  stationserrorlist <- rbind(stations.nostatgrp,
                             stations.negseq,
                             stations.nonewstations,
                             stations.newstationsnotproj)
  return(stationserrorlist)
}

Stations <- check_Stations(path.Run,project.routesuffix) %>% 
  arrange(MessageType)



# Validate Districts File -------------------------------------------------

check_Districts <- function(path_Run){
  if(file.exists(paste0(path_Run,"Districts\\A2_DistrictZone.shp"))){
    districts.sf <- st_read(paste0(path_Run,"Districts\\A2_DistrictZone.shp")) %>% 
      as.data.frame()
  } else {
    districts.sf <- st_read(paste0(path_Run,"Districts\\AC_DistrictZone.shp")) %>% 
      as.data.frame()
  }
  # try(colnames(districts.sf)[grepl("ST_CO_TAZ",colnames(districts.sf))] <- "ST.CO.TAZ")
  try(colnames(districts.sf) <- str_replace_all(colnames(districts.sf),"_","."))
  districts.noID <- districts.sf %>% 
    filter(DISTRICT == 0) %>% 
    select(ST.CO.TAZ,DISTRICT) %>% 
    mutate(MessageType = "Error",
           Error = "District not defined")
  districts.LSAD.sum <- districts.sf %>% 
    group_by(ST.CO.TAZ) %>% 
    summarise(Count = n()) %>% 
    filter(Count > 1) %>% 
    ungroup()
  districts.LSAD.dupe <- districts.sf %>% 
    left_join(y = districts.LSAD.sum,by = "ST.CO.TAZ") %>% 
    filter(Count > 1) %>% 
    select(ST.CO.TAZ,DISTRICT) %>% 
    mutate(MessageType = "Error",
           Error = "Duplicate LSAD-TRANS identifiers - Must be unique and reflected in field ST-CO-TAZ. MAKE THIS CHANGE IN A227_d00.shp (or appropriate state) field [LSAD_TRANS], then regenerate through STOPS.")
  districtserrorlist <- rbind(districts.noID,districts.LSAD.dupe) %>% 
    arrange(MessageType)
  return(districtserrorlist)
}

Districts <- check_Districts(path.Run)


# Write Error List --------------------------------------------------------

if(dir.exists(file.path(path.Run,"Validation Files"))){
} else {
  dir.create(file.path(path.Run,"Validation Files"),recursive = T);
}

Category <- c("GTFS","Districts","Stations","Fares")
Errors <- c(ifelse(is.null(length(GTFS$Error[GTFS$MessageType == "Error"])),
                       0,
                       length(GTFS$Error[GTFS$MessageType == "Error"])),
                ifelse(is.null(length(Districts$Error[Districts$MessageType == "Error"])),
                       0,
                       length(Districts$Error[Districts$MessageType == "Error"])),
                ifelse(is.null(length(Stations$Error[Stations$MessageType == "Error"])),
                       0,
                       length(Stations$Error[Stations$MessageType == "Error"])),
                ifelse(is.null(length(Fares$Error[Fares$MessageType == "Error"])),
                       0,
                       length(Fares$Error[Fares$MessageType == "Error"])))
Warnings <- c(ifelse(is.null(length(GTFS$Error[GTFS$MessageType == "Warning"])),
                        0,
                        length(GTFS$Error[GTFS$MessageType == "Warning"])),
              ifelse(is.null(length(Districts$Error[Districts$MessageType == "Warning"])),
                     0,
                     length(Districts$Error[Districts$MessageType == "Warning"])),
                 ifelse(is.null(length(Stations$Error[Stations$MessageType == "Warning"])),
                        0,
                        length(Stations$Error[Stations$MessageType == "Warning"])),
                 ifelse(is.null(length(Fares$Error[Fares$MessageType == "Warning"])),
                        0,
                        length(Fares$Error[Fares$MessageType == "Warning"])))
Overview <- data.frame(Category,Errors,Warnings)

#Write Workbook
WB <- buildWorkbook(list(Overview = Overview,GTFS = GTFS,Districts = Districts,Stations = Stations,Fares = Fares),asTable = T,table_Style = "TableStyleMedium1",colWidths = "auto")
saveWorkbook(WB,file.path(path.Run,"Validation Files",paste0("InputValidation_",basename(path.Run),"_",Sys.Date(),".xlsx")),overwrite = T)
cat(paste0("Saved workbook to: ",path.Run,"Validation Files\\",paste0("InputValidation_",basename(path.Run),"_",Sys.Date(),".xlsx")),'\n')
