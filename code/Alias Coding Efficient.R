##### Packages ######
library(tidyverse)
library(dplyr)
library(tm)
library(SnowballC)
library(here)
library(stringr)

#load data and aliases

DC_All <- read.csv(here("Data", "DC_All.csv"))
aliases <- read.csv(here("Data", "Aliases.csv"))

aliases$Subagency.Tag <- gsub(",", "", aliases$Subagency.Tag ) #remove commas in subagency aliases


aliases<- aliases %>% 
    mutate(agency_vars.acronym = ifelse(agency_vars.acronym == "", NA, agency_vars.acronym)  #replace empty strings with NA
)


#preprocess text - do NOT change the case
preprocess_text <- function(text) {
  text <- gsub("[[:punct:]]", "", text)  #remove punctuation - important for coding acronyms correctly
  text <- gsub("\\s+", " ", text)  #normalize spaces
  return(text)
}

DC_All$Body <- preprocess_text(DC_All$Body)

# #Create subsets for testing
# DC_All <- DC_All[51:76,]
# DC_All <- DC_All[1:100,]


#split aliases by subagency and main agency tags
subagency_patterns <- split(aliases$Alias, aliases$Subagency.Tag)
main_agency_patterns <- split(aliases$Alias, aliases$Main.Agency.Tag)

#precompute regex patterns for each subagency
subagency_regex_patterns <- lapply(names(subagency_patterns), function(subagency) {
  aliases <- subagency_patterns[[subagency]]
  
  acronyms <- aliases[grepl("^[A-Z]{2,}$", aliases)]  #id acronyms
  full_names <- aliases[!(grepl("^[A-Z]{2,}$", aliases))]  #id full names
  
  list(
    subagency = subagency,
    acronym_pattern = paste0("\\b(", paste(acronyms, collapse = "|"), ")\\b"),
    full_name_pattern = paste0("\\b(", paste(full_names, collapse = "|"), ")\\b")
  )
})
names(subagency_regex_patterns) <- names(subagency_patterns)  #preserve subagency names

#find aliases in a single text
find_subagency_aliases <- function(text, subagency_regex_patterns) {
  matches <- list()
  
  for (entry in subagency_regex_patterns) {
    subagency <- entry$subagency
    acronym_pattern <- entry$acronym_pattern
    full_name_pattern <- entry$full_name_pattern
    
    #regex using precomputed patterns - for computational efficiency
    found_acronyms <- regmatches(text, gregexpr(acronym_pattern, text, perl = TRUE))[[1]]
    found_full_names <- regmatches(text, gregexpr(full_name_pattern, text, ignore.case = TRUE, perl = TRUE))[[1]]
    
    found_aliases <- unique(c(found_acronyms, found_full_names))
    
    if (length(found_aliases) > 0) {
      matches <- append(matches, lapply(found_aliases, function(alias) list(alias = alias, subagency = subagency)))
    }
  }
  
  return(matches)
}

#process a single text and return results
process_single_text <- function(text, index) {
  # Print progress every 10,000th text
  if (index %% 5000 == 0) {
    cat("Processing text", index, "\n")  # Print progress
  }
  
  matches <- find_subagency_aliases(text, subagency_regex_patterns)
  
  #extract found aliases, excluding blanks
  found_aliases <- if (length(matches) == 0) NA else {
    aliases <- sapply(matches, function(x) x$alias)
    aliases <- aliases[aliases != ""]  # Remove empty aliases
    if (length(aliases) == 0) NA else paste(aliases, collapse = ", ")
  }
  
  #extract subagency tags, excluding blanks
  subagency_tags <- if (length(matches) == 0) NA else {
    valid_subagencies <- unique(sapply(matches, function(x) {
      if (x$alias != "") x$subagency else NA
    }))
    valid_subagencies <- valid_subagencies[!is.na(valid_subagencies)]
    if (length(valid_subagencies) == 0) NA else paste(valid_subagencies, collapse = ", ")
  }
  
  #return a data frame with consistent column names
  return(data.frame(index = index, found_aliases = found_aliases, subagency_tags = subagency_tags, stringsAsFactors = FALSE))
}

##standardize column names to shorter ones

#ensure consistent column names for each data frame
standardize_column_names <- function(df) {
  colnames(df) <- c("index", "found_aliases", "subagency_tags")  # Short column names
  return(df)
}

#apply function to each text entry
results_list <- mapply(process_single_text, DC_All$Body, seq_along(DC_All$Body), SIMPLIFY = FALSE)

#standardize column names
results_list <- lapply(results_list, standardize_column_names)

#standardize columns
results_list <- lapply(results_list, function(df) {
  df[] <- lapply(df, as.character)  #Convert all columns to character
  rownames(df) <- NULL  #Remove row names
  return(df)
})

#combine into single data frame
library(dplyr)
final_results <- bind_rows(results_list)



final_results <- final_results %>%
  
  #split found_aliases by commas, making each part an individual alias to match
  separate_rows(found_aliases, sep = ", ") %>%
  
  #perform the left join to bring in all aliases, acronyms, and main agency tags
  left_join(aliases %>% select(Alias, agency_vars.acronym, Main.Agency.Tag), 
            by = c("found_aliases" = "Alias")) %>%
  
  #group by 'index' to ensure we consolidate all rows for each index into one
  group_by(index) %>%
  
  #concatenate the relevant values for each `index`
  mutate(
    found_aliases = paste(found_aliases, collapse = ", "),  # Reconstruct found_aliases with all values
    matched_acronyms = paste(agency_vars.acronym, collapse = ", "),  # Concatenate all acronyms
    main_agency_tags = paste(Main.Agency.Tag, collapse = ", ")  # Concatenate all main agency tags
  ) %>%
  
  #remove duplicates after concatenation by splitting and re-joining the string
  mutate(
    matched_acronyms = sapply(strsplit(matched_acronyms, ", "), function(x) paste(unique(x), collapse = ", ")),
    main_agency_tags = sapply(strsplit(main_agency_tags, ", "), function(x) paste(unique(x), collapse = ", ")),
    found_aliases = sapply(strsplit(found_aliases, ", "), function(x) paste(unique(x), collapse = ", "))
  ) %>%
  
  #clean up leading commas and spaces
  mutate(
    matched_acronyms = str_trim(gsub("^,\\s*|\\s*,$", "", matched_acronyms)),
    main_agency_tags = str_trim(gsub("^,\\s*|\\s*,$", "", main_agency_tags)),
    found_aliases = str_trim(gsub("^,\\s*|\\s*,$", "", found_aliases))
  ) %>%
  
  #remove the text "NA," from concatenated strings
  mutate(
    matched_acronyms = gsub("\\bNA,\\s*", "", matched_acronyms),
    main_agency_tags = gsub("\\bNA,\\s*", "", main_agency_tags),
    found_aliases = gsub("\\bNA,\\s*", "", found_aliases)
  ) %>%
  
  #ungroup after mutation to flatten the data
  ungroup() %>%
  
  #clean up by removing redundant columns
  select(-agency_vars.acronym, -Main.Agency.Tag) %>% 
  
  rename(agency_vars.acronym = matched_acronyms) %>% 
  
  distinct(index, .keep_all = TRUE)



#combine the processed results columns with original data
df_final <- cbind(DC_All, final_results)

#save final results
write.csv(df_final, here("Data", "processed_text_results.csv"))

