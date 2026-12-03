library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)

#importing and assigning data
path          <- "event_ipt_MamGroup.xlsx"
threshold_min <- 30

events <- read_excel(path, sheet = "Sampling Events")
occ    <- read_excel(path, sheet = "Associated Occurences")
stopifnot(ncol(events) == 15, ncol(occ) == 16)

#colors for slopes to be reused throughout analysis
side_colours <- c("North slope" = "#1B9E77", "South slope" = "#D95F02")

#cleaning events table
events <- events %>%
  select(eventID = 1, cameraID = 4, effort_text = 6, lat = 10, lon = 11) %>%
  mutate(
    eventID     = str_trim(eventID),
    side        = if_else(startsWith(eventID, "NS"), "North slope", "South slope"),
    lon         = -abs(lon),                     
    camera_days = unname(sapply(str_extract(effort_text, "^[0-9]+(/[0-9]+)?"),
                          function(x) eval(parse(text = x)))))

#cleaning occurrences table
occ <- occ %>%
  select(eventID = 1, eventDate = 4, clock_time = 5, commonName = 8, scientificName = 9) %>%
  filter(!is.na(eventID)) %>%
  mutate(
    eventID        = str_trim(eventID),
    commonName     = str_trim(commonName),
    scientificName = str_trim(scientificName),
    datetime = as.POSIXct(paste(eventDate, format(clock_time, "%H:%M:%S", tz = "UTC")),
                          format = "%d/%m/%y %H:%M:%S", tz = "UTC")) %>%
  left_join(select(events, eventID, cameraID, side), by = "eventID")

cat("Events in the photo sheet but missing from Sampling Events:\n")
print(setdiff(occ$eventID, events$eventID))
cat("Events with no photos (they still count towards effort):\n")
print(setdiff(events$eventID, occ$eventID))

#turning photos into detections                                
detections <- occ %>%
  arrange(datetime) %>%
  group_by(cameraID, scientificName) %>%
  mutate(gap_min      = as.numeric(difftime(datetime, lag(datetime), units = "mins")),
         detection_id = cumsum(is.na(gap_min) | gap_min > threshold_min)) %>%
  group_by(cameraID, side, commonName, scientificName, detection_id) %>%
  summarise(start = min(datetime), .groups = "drop") %>%
  mutate(hour = as.numeric(format(start, "%H")) + as.numeric(format(start, "%M")) / 60)

cat("Photos:", nrow(occ), " Sightings:", nrow(detections), "\n")

#summary per camera                               
camera_summary <- events %>%
  group_by(cameraID, side, lat, lon) %>%
  summarise(camera_days = sum(camera_days), .groups = "drop") %>%
  left_join(detections %>% group_by(cameraID) %>%
              summarise(detections = n(), species = n_distinct(scientificName)),
            by = "cameraID") %>%
  mutate(across(c(detections, species), ~ replace_na(.x, 0)),
         per_100_camera_days = round(100 * detections / camera_days, 1))
print(camera_summary)

effort_by_side <- events %>% group_by(side) %>% summarise(camera_days = sum(camera_days))

#detection rates by side & species
rates <- detections %>%
  count(side, commonName, name = "detections") %>%
  complete(side, commonName, fill = list(detections = 0)) %>%    
  left_join(effort_by_side, by = "side") %>%
  mutate(per_100_camera_days = round(100 * detections / camera_days, 1))
print(rates)
