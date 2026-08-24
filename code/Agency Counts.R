
library(dplyr)
library(tidyr)
library(here)

# Reference a CSV file in the "Data" folder

DC_Mentions <- read.csv(here("Data", "processed_text_results.csv"))

aliases <- read.csv(here("Data", "Aliases.csv"))

aliases$Subagency.Tag <- gsub(",", "", aliases$Subagency.Tag ) #remove commas in alias names
aliases<- aliases %>% 
  mutate(agency_vars.acronym = ifelse(agency_vars.acronym == "", NA, agency_vars.acronym)  # Replace empty strings with NA
  )

#convert unix time stamps to year
#convert to date/time
DC_Mentions$date <- as.POSIXct(DC_Mentions$Unix.Timestamp / 1000, origin = "1970-01-01", tz = "UTC")  
DC_Mentions$year <- format(DC_Mentions$date, "%Y")  # Extract year

# crosswalk
###Crosswalk ICPSR

crosswalk <- read.csv(here("Data", "bioguide_icpsr_crosswalk.csv"))

#rename the new column

crosswalk <- crosswalk %>%
  rename(BioGuide.ID = bioguide_id)


DC_Mentions <- DC_Mentions %>%
  left_join(crosswalk %>% select(BioGuide.ID, icpsr_id), by = "BioGuide.ID")


sum(is.na(DC_Mentions$icpsr_id))

#remove territories and DC
DC_Mentions <- DC_Mentions %>%
  filter(!BioGuide.ID %in% c("S001177", "N000147", "F000010", "P000596", "P000610", "R000600", "S001204", "C000380"))

sum(is.na(DC_Mentions$icpsr_id)) # NAs = 0!

# calculate total letters per member/year (before expanding rows for each agency mentioned)
letter_totals <- DC_Mentions %>%
  group_by(icpsr_id, year) %>%
  summarise(total_letters = n(), .groups = "drop")


#subagency_tags column as character
DC_Mentions$subagency_tags <- as.character(DC_Mentions$subagency_tags)

DC_Mentions<- DC_Mentions %>%
  mutate(subagency_tags = trimws(subagency_tags))  # Remove extra spaces


#split `subagency_tags` into multiple rows
DC_Mentions_Expanded <- DC_Mentions %>%
  separate_rows(subagency_tags, sep = ", ") %>% # Split on ", " to create separate rows
  select(-agency_vars.acronym, -main_agency_tags)

#### remerge in from aliases
  
DC_Mentions_Expanded <- DC_Mentions_Expanded %>% 
  left_join(aliases %>% 
              select(Subagency.Tag, agency_vars.acronym, Main.Agency.Tag) %>%
              distinct(Subagency.Tag, .keep_all = TRUE),  # Ensure no duplicates for Subagency.Tag
            by = c("subagency_tags" = "Subagency.Tag")) %>%
  select(-found_aliases)
  
  




#count subagency occurrences per member/year
Subagency_Counts <- DC_Mentions_Expanded %>%
  group_by(icpsr_id, year, subagency_tags) %>%
  summarise(count = n(), .groups = "drop") %>%
  mutate(subagency_tags = ifelse(is.na(subagency_tags), "No Subagency Mentioned", subagency_tags)) %>%
  group_by(icpsr_id, year) %>%
  left_join(letter_totals, by = c("icpsr_id", "year")) %>%
  ungroup()

write.csv(Subagency_Counts, here("Data", "Subagency_Counts.csv"))

#count main agency occurrences per member/year
MainAgency_Counts <- DC_Mentions_Expanded %>%
  group_by(icpsr_id, year, Main.Agency.Tag) %>%
  summarise(count = n(), .groups = "drop") %>%
  mutate(Main.Agency.Tag = ifelse(is.na(Main.Agency.Tag), "No Main Agency Mentioned", Main.Agency.Tag)) %>%
  group_by(icpsr_id, year) %>%
  left_join(letter_totals, by = c("icpsr_id", "year")) %>%
  ungroup()

write.csv(MainAgency_Counts, here("Data", "Main_Agency_Counts.csv"))

#count corr agency occurrences per member/year
Corr_Agency_Counts <- DC_Mentions_Expanded %>%
  group_by(icpsr_id, year, agency_vars.acronym) %>%
  summarise(count = n(), .groups = "drop") %>%
  mutate(agency_vars.acronym = ifelse(is.na(agency_vars.acronym), "No Main Agency Mentioned", agency_vars.acronym)) %>%
  group_by(icpsr_id, year) %>%
  left_join(letter_totals, by = c("icpsr_id", "year")) %>%
  ungroup()

write.csv(Corr_Agency_Counts, here("Data", "Corr_Agency_Counts.csv"))



