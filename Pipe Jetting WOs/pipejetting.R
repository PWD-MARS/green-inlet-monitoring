#Pipe Jetting Work Orders

library(tidyverse)
library(pool)
library(DBI)
library(lubridate)
library(RPostgres)

marsDBCon <- tryCatch({
  dbPool(
    drv = RPostgres::Postgres(),
    host = "PWDMARSDBS1",
    port = 5434,
    dbname = "mars_prod",
    user= Sys.getenv("admin_uid"),
    password = Sys.getenv("admin_pwd"),
    timezone = NULL)},
  error = function(e){e})

cw_con <- DBI::dbConnect(odbc::odbc(),
                         Driver = "ODBC Driver 17 for SQL Server",
                         Server = "PWDCWSQLPROD", #New Cityworks Location
                         Database = "PWD_Cityworks",
                         uid = Sys.getenv("cw_uid"),
                         pwd= Sys.getenv("cw_pwd"))


#Pipe jetting work orders can be found with the following criteria, according to
# Anthony Molina-Santiago in an email:
# Asset Group = Green
# Asset Type = GSWIINSPECTIONRUNS
# WO types = Subsurface Maintenance 
# Location = SMP ID you are interested in
smp_ids <- c('1-1-1', '1-3-1', '171-1-1', '171-2-1', 
             '179-5-1', '439-1-1', '488-5-1', '1006-1-1')

smp_ids_collapsed <- paste0("('", paste(smp_ids, collapse = "', '"), "')")

pjquery <- paste0("select wo.WORKORDERID, DESCRIPTION, LOCATION, WOADDRESS, ACTUALSTARTDATE, ACTUALFINISHDATE,
                   CANCEL, APPLYTOENTITY, ASSETGROUP, TEXT1, woc.COMMENTS, woc.SEQID from azteca.workorder wo 
                   left join azteca.wocomment woc on wo.WORKORDERID = woc.WORKORDERID
                   where assetgroup = 'Green' and
                   description = 'SUB-SURFACE MAINTENANCE' and
                   applytoentity = 'GSWIINSPECTIONRUNS' and
                   ((location in ", smp_ids_collapsed, ")
                    or (wo.woaddress in ", smp_ids_collapsed, ")) and
                   cancel = 'N' and 
                   actualfinishdate is not null") 

pjwo <- dbGetQuery(cw_con, pjquery) 

comments <- pjwo |>
  group_by(WORKORDERID) |>
  arrange(SEQID) |>
  mutate(COMMENTS = str_replace(COMMENTS, pattern = ",", replacement = " ; ")) |>
  summarize(COMMENTS_all = paste(COMMENTS, collapse = ";"))

customfieldquery <- paste0("select WORKORDERID, CUSTFIELDID, CUSTFIELDNAME, CUSTFIELDVALUE
                           from azteca.wocustfield 
                           where workorderid in (", paste(pjwo$WORKORDERID, collapse = ","), ")
                           and custfieldid in (2035, 2287, 2032, 2037)")
customfields <- dbGetQuery(cw_con, customfieldquery)
customfields$CUSTFIELDNAME[customfields$CUSTFIELDID == 2032] <- "WO SUBTYPE" 
customfields <- select(customfields, -CUSTFIELDID) |>
  pivot_wider(names_from = "CUSTFIELDNAME", values_from = "CUSTFIELDVALUE", values_fill = "")

pjwo_withcomments <- select(pjwo, -COMMENTS, -SEQID) |>
  unique() |>
  left_join(comments)

entities <- dbGetQuery(cw_con, paste0("select WORKORDERID, ENTITYUID, ENTITYTYPE from azteca.workorderentity where
                       WORKORDERID in (", paste(pjwo_withcomments$WORKORDERID, collapse = ","), ") and
                       ENTITYUID like '%-20-05'"))

pjwo_complete <- left_join(pjwo_withcomments, entities, by = "WORKORDERID")|> 
  left_join(customfields) |>
  filter(!is.na(ENTITYUID))

old_dates <- read_csv(folderpath <- "//pwdoows/OOWS/Watershed Sciences/GSI Monitoring/06 Special Projects/40 Green Inlet Monitoring/MARS Analysis/graph_dates.csv"
) %>% filter(graph_text == "Pipe Jetting", graph == TRUE, !is.na(wo_number)) %>%
  select(system_id, wo_number)

old_dates$wo_number %>% strsplit(split = "/") -> splitted
data.frame(system_id = NULL, WORKORDERID = NULL) -> oldwos

 for(i in 1:length(splitted)){
    for(j in 1:length(splitted[[i]])){
      oldwo <- data.frame(system_id = old_dates$system_id[i], WORKORDERID = splitted[[i]][j])
      oldwos <- bind_rows(oldwos, oldwo)
    }
 }

pjvuwo <- filter(pjwo_complete, ACTUALFINISHDATE < ymd('2024-01-01'))
pjvuhits <- filter(pjvuwo, WORKORDERID %in% oldwos$WORKORDERID)
pjvumisses <- filter(pjvuwo, !(WORKORDERID %in% oldwos$WORKORDERID))
pjnew <- filter(pjwo_complete, ACTUALFINISHDATE >= ymd('2024-01-01'))

vusporphans <- filter(oldwos, !(WORKORDERID %in% pjwo_complete$WORKORDERID))

missedwoquery <- paste0("select wo.WORKORDERID, DESCRIPTION, LOCATION, WOADDRESS, ACTUALSTARTDATE, ACTUALFINISHDATE,
                   CANCEL, APPLYTOENTITY, ASSETGROUP, TEXT1, woc.COMMENTS, woc.SEQID from azteca.workorder wo 
                   left join azteca.wocomment woc on wo.WORKORDERID = woc.WORKORDERID where
                   wo.workorderid in ('", paste(vusporphans$WORKORDERID, collapse = "','"), "')") 

missedwos <- dbGetQuery(cw_con, missedwoquery)
missedcomments <- missedwos |>
  group_by(WORKORDERID) |>
  arrange(SEQID) |>
  mutate(COMMENTS = str_replace(COMMENTS, pattern = ",", replacement = " ; ")) |>
  summarize(COMMENTS_all = paste(COMMENTS, collapse = ";"))
missedwos_withcomments <- select(missedwos, -COMMENTS, -SEQID) |>
  unique() |>
  left_join(comments)

customfieldquery_missed <- paste0("select WORKORDERID, CUSTFIELDID, CUSTFIELDNAME, CUSTFIELDVALUE
                           from azteca.wocustfield 
                           where workorderid in (", paste(missedwos$WORKORDERID, collapse = ","), ")
                           and custfieldid in (2035, 2287, 2032, 2037)")
customfields_missed <- dbGetQuery(cw_con, customfieldquery_missed)
customfields_missed$CUSTFIELDNAME[customfields_missed$CUSTFIELDID == 2032] <- "WO SUBTYPE" 
customfields_missed <- select(customfields_missed, -CUSTFIELDID) |>
  pivot_wider(names_from = "CUSTFIELDNAME", values_from = "CUSTFIELDVALUE", values_fill = "")

missedentities <- dbGetQuery(cw_con, paste0("select WORKORDERID, ENTITYUID, ENTITYTYPE from azteca.workorderentity where
                       WORKORDERID in (", paste(missedwos_withcomments$WORKORDERID, collapse = ","), ")"))

missedwos_complete <- left_join(missedwos_withcomments, missedentities, by = "WORKORDERID")|>
  filter(!is.na(ENTITYUID)) |>
  left_join(customfields_missed)

missedwos_withreasons <- mutate(missedwos_complete, 
  MISSEDGUESS = paste0(ifelse(CANCEL != 'N', "WO Cancelled! ", ""),
                    ifelse(!(LOCATION %in% smp_ids | WOADDRESS %in% smp_ids), "Location and WOADDRESS are an SMP ID! ", ""),
                    ifelse(DESCRIPTION != "SUB-SURFACE MAINTENANCE", "DESCRIPTION is not 'SUB-SURFACE MAINTENANCE'! ", ""),
                    ifelse(APPLYTOENTITY != "GSWIINSPECTIONRUNS", "Asset is not an inspection run! ", ""),
                    ifelse(str_detect(ENTITYUID, "\\.*-20-05", negate = TRUE), "Asset is not a -20-05 distribution pipe! ", ""))) |>
  mutate(MISSEDWHY = ifelse(MISSEDGUESS == "", "IDK lol", MISSEDGUESS)) |>
  select(-MISSEDGUESS)

write.csv(pjvuhits, file = "Pipe Jetting WOs/yesgso_yesvusp.csv", row.names=FALSE)
write.csv(missedwos_withreasons, file = "Pipe Jetting WOs/nogso_yesvusp.csv", row.names=FALSE)
write.csv(pjvumisses, file = "Pipe Jetting WOs/yesgso_novusp.csv", row.names=FALSE)
write.csv(pjnew, file = "Pipe Jetting WOs/newones.csv", row.names=FALSE)



