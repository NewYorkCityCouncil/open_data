library(readr)
library(jsonlite)
library(httr)
library(dplyr)

legistar_key = Sys.getenv("LEGISTAR_KEY", unset = "LEGISTAR_KEY_PLACEHOLDER")
if (legistar_key == "LEGISTAR_KEY_PLACEHOLDER" || legistar_key == "") stop("Legistar key not set")

legistar_agent = Sys.getenv("LEGISTAR_AGENT", unset = "LEGISTAR_AGENT_PLACEHOLDER")
if (legistar_agent == "LEGISTAR_AGENT_PLACEHOLDER" || legistar_agent == "") stop("Legistar agent not set")

########################################################################################
# Created by: Anne Driscoll
# Created on: 12/1/2026
#
# Update the history of legistar meetings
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
# set up to pull
################################################################################

start_date = Sys.Date() - 1

meetings = GET(paste0("https://webapi.legistar.com/v1/nyc/events/", 
                            "?$filter=EventLastModifiedUtc+ge+datetime'",
                            start_date,
                            "T00:00:00'&token=", legistar_key),
               user_agent(legistar_agent)) %>%
  `[[`('content') %>%
  rawToChar() %>%
  fromJSON() 

if (length(meetings) > 0) {
  
  # format response
  meetings = reformat_data(meetings)
  
  # get past meetings and reformat
  dir = "../data/output/legistar/meetings/"
  files = list.files(dir)
  files = files[grepl("[0-9]", files)]
  file = max(files)
  
  past_records = read.csv(paste0(dir, file)) %>% 
    filter(!event_id %in% meetings$event_id)
  comb_records = meetings %>% 
    rbind(past_records) %>% 
    arrange(desc(meeting_date))
  
  new_file = paste0("../data/output/legistar/meetings/", 
                    format(Sys.Date(), "%Y-%m-%d"), 
                    "_legistar_meetings.csv")
  write_csv(comb_records, new_file)
  write_csv(comb_records,  paste0("../data/output/legistar/meetings/", 
                                  "cumulative_legistar_meetings.csv"))
  
} else {
  message("No meeting records modified since ", start_date, "; nothing to update")
}
