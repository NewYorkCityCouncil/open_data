library(tidyverse)
library(jsonlite)
library(httr)
source("../../tokens.R")

########################################################################################
# Created by: Anne Driscoll
# Created onb: 12/16/2025
# Last edited on: 12/16/2025
#
# Get the history of committee meetings
########################################################################################

reformat_data = function(d) {
  d = d %>% 
    rename(event_id = EventId, 
           committee = EventBodyName, 
           meeting_date = EventDate,
           meeting_time = EventTime, 
           meeting_location = EventLocation,
           note = EventComment,
           agenda_status = EventAgendaStatusName,
           minutes_status = EventMinutesStatusName,
           modified_date = EventLastModifiedUtc, 
           url = EventInSiteURL) %>%
    dplyr::select(event_id, committee,
                  meeting_date, meeting_time, meeting_location, note,
                  agenda_status, minutes_status, modified_date, url)
  
  return(d)
}


################################################################################
# set up for loop 
################################################################################

months = seq(as.Date("1990/1/1"), Sys.Date()+31, "months")
months = paste0(months, "T00:00:00")

list_data = as.list(rep(NA, length(months)-1))


################################################################################
# begin loop
################################################################################

pb = txtProgressBar(min = 0, max = length(list_data), style = 3)
for (i in 1:length(list_data)) {
  
  start_date = months[i]
  end_date = months[i+1]
  
  # get data
  events = GET(paste0("https://webapi.legistar.com/v1/nyc/events/", 
                      "?$filter=EventDate+ge+datetime'",
                      start_date,
                      "'+and+EventDate+lt+datetime'",
                      end_date,
                      "'&token=", legistar_key),
               user_agent(legistar_agent)) %>%
    `[[`('content') %>%
    rawToChar() %>%
    fromJSON()
  
  # check that we didn't get nothing
  if (is.null(nrow(events))) {next}
  
  
  # check that we didn't get 1000
  if (nrow(events) == 1000) {
    print(paste0("WE HIT 1000!!!! For start_date = ", start_date))
    break
  }
  
  # format response
  events = reformat_data(events)
  
  # add data to list
  list_data[[i]] = events
  setTxtProgressBar(pb, i)
}
close(pb)


################################################################################
# merge the historic data
################################################################################

empty = !lengths(list_data) > 1
historic_data = rbindlist(list_data[!empty])
historic_data = historic_data %>% 
  arrange(desc(modified_date))


################################################################################
# save out the historic data
################################################################################

write_csv(historic_data, file.path("..", "data", "output", "legistar", 
                                   "meetings",
                                   paste0(Sys.Date(), "_legistar_meetings.csv")))
