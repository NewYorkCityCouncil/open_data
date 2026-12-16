library(tidyverse)
library(jsonlite)
library(httr)
source("../../tokens.R")

########################################################################################
# Created by: Anne Driscoll
# Created on: 11/25/2026
# Last edited on: 12/16/2026
#
# Get the history of committee meeting votes
# events -> event items -> votes
########################################################################################

base_url = "https://webapi.legistar.com/v1/nyc"
stopifnot(nzchar(legistar_key))

# query the API and return a data frame (empty tibble if there is nothing)
get_legistar = function(path, query = list(), allow_404 = FALSE) {
  response = RETRY("GET", paste0(base_url, path),
                   query = c(query, list(token = legistar_key)),
                   times = 5, pause_base = 2,
                   terminate_on = c(400, 401, 403, 404),
                   timeout(60),
                   user_agent(legistar_agent))
  
  if (allow_404 && status_code(response) == 404) {return(tibble())}
  stop_for_status(response)
  
  d = fromJSON(content(response, as = "text", encoding = "UTF-8"))
  if (is.null(nrow(d))) {return(tibble())}
  
  return(as_tibble(d))
}

reformat_events = function(d) {
  d %>%
    dplyr::select(event_id = EventId,
                  committee = EventBodyName,
                  meeting_date = EventDate,
                  meeting_time = EventTime)
}

reformat_items = function(d) {
  d %>%
    dplyr::select(event_item_id = EventItemId,
                  event_id = EventItemEventId,
                  agenda_sequence = EventItemAgendaSequence,
                  matter_id = EventItemMatterId,
                  matter_file = EventItemMatterFile,
                  matter_name = EventItemMatterName,
                  matter_type = EventItemMatterType,
                  item_title = EventItemTitle,
                  action = EventItemActionName,
                  passed = EventItemPassedFlagName,
                  tally = EventItemTally)
}

reformat_votes = function(d) {
  d %>%
    dplyr::select(vote_id = VoteId,
                  event_item_id = VoteEventItemId,
                  person_id = VotePersonId,
                  person_name = VotePersonName,
                  vote_value_id = VoteValueId,
                  vote = VoteValueName,
                  vote_result = VoteResult,
                  modified_date = VoteLastModifiedUtc)
}


################################################################################
# set up for loop
################################################################################

months = seq(as.Date("1990/1/1"), Sys.Date()+31, "months")

# each finished month is saved here, so a rerun picks up where it left off
cache_dir = file.path("..", "..", "data", "output", "votes_cache")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)


################################################################################
# begin loop
################################################################################

pb = txtProgressBar(min = 0, max = length(months)-1, style = 3)
for (i in 1:(length(months)-1)) {
  
  setTxtProgressBar(pb, i)
  
  start_date = months[i]
  end_date = months[i+1]
  cache_file = file.path(cache_dir, paste0("votes_", start_date, ".rds"))
  
  # skip saved months, but always re-pull recent ones since they can change
  if (file.exists(cache_file) && end_date < Sys.Date() - 90) {next}
  
  # 1. get events
  events = get_legistar(
    "/events",
    query = list(`$filter` = paste0(
      "EventDate ge datetime'", start_date, "T00:00:00'",
      " and EventDate lt datetime'", end_date, "T00:00:00'")))
  
  # check that we didn't get 1000
  if (nrow(events) == 1000) {
    stop("WE HIT 1000!!!! For start_date = ", start_date)
  }
  
  if (nrow(events) == 0) {
    saveRDS(tibble(), cache_file)
    next
  }
  events = reformat_events(events)
  
  # 2. get event items for each event
  items = map(events$event_id, function(id) {
    d = get_legistar(paste0("/events/", id, "/eventitems"))
    if (nrow(d) == 0) {return(NULL)}
    reformat_items(d)
  }) %>%
    bind_rows()
  
  # only items with a pass/fail outcome; this skips headings etc. and
  # saves a lot of calls. remove this filter to query every item.
  if (nrow(items) > 0) {
    items = items %>% filter(!is.na(passed))
  }
  
  if (nrow(items) == 0) {
    saveRDS(tibble(), cache_file)
    next
  }
  
  # 3. get votes for each event item
  votes = map(items$event_item_id, function(id) {
    d = get_legistar(paste0("/eventitems/", id, "/votes"), allow_404 = TRUE)
    if (nrow(d) == 0) {return(NULL)}
    reformat_votes(d)
  }) %>%
    bind_rows()
  
  # attach item and meeting information to each vote
  if (nrow(votes) > 0) {
    votes = votes %>%
      left_join(items, by = "event_item_id") %>%
      left_join(events, by = "event_id")
  }
  
  saveRDS(votes, cache_file)
}
close(pb)


################################################################################
# merge the historic data
################################################################################

historic_data = list.files(cache_dir, pattern = "\\.rds$", full.names = TRUE) %>%
  map(readRDS) %>%
  bind_rows()

stopifnot(nrow(historic_data) > 0)

historic_data = historic_data %>%
  relocate(vote_id, event_id, event_item_id, committee, meeting_date,
           meeting_time) %>%
  arrange(desc(modified_date))


################################################################################
# save out the historic data
################################################################################

write_csv(historic_data, file.path("..", "..", "data", "output",
                                   "votes_historic.csv"))