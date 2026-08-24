

load(here::here("data", "corr_counts2.Rdata"))

# aggregate to corr counts to main agency 
corr_main <- corr_counts |>
  group_by(main_agency_acronym, icpsr, chamber, year) |> 
  summarise(corr_count = sum(per_icpsr_chamber_year_agency_type)) |> 
  ungroup() |> 
  group_by(icpsr, year ) |> 
  mutate(corr_total = sum(corr_count))

corr_main %<>% 
  mutate(corr_percent = (corr_count/corr_total))

save(corr_main, file = here::here("data", "corr_main.Rdata"))


# aggregate policy counts to main agency 
corr_main_policy <- corr_counts |>
  filter(TYPE %in% c(4,5)) |>
  group_by(main_agency_acronym, icpsr, chamber, year) |> 
  summarise(corr_policy = sum(per_icpsr_chamber_year_agency_type)) |> 
  ungroup() |> 
  group_by(icpsr, year ) |> 
  mutate(corr_total_policy = sum(corr_policy))

corr_main_policy %<>% 
  mutate(corr_policy_percent = (corr_policy/corr_total_policy))

save(corr_main_policy, file = here::here("data", "corr_main_policy.Rdata"))

# aggregate constituent counts to main agency 
corr_main_constituent <- corr_counts |>
  filter(TYPE %in% c(1,2,3)) |>
  group_by(main_agency_acronym, icpsr, chamber, year) |> 
  summarise(corr_constituent = sum(per_icpsr_chamber_year_agency_type)) |> 
  ungroup() |> 
  group_by(icpsr, year ) |> 
  mutate(corr_total_constituent = sum(corr_constituent))

corr_main_constituent %<>% 
  mutate(corr_constituent_percent = (corr_constituent/corr_total_constituent))

save(corr_main_constituent, file = here::here("data", "corr_main_constituent.Rdata"))


#crosswalk 
load(here::here("data", "crosswalk.rda"))

# problems? 
crosswalk |> distinct(main_agency_acronym, mainagency_tags)  |> 
  add_count(mainagency_tags, sort = T) |> filter(n>1)

# aggregate to corr counts to main agency 
inbox_main <- here::here("data", "Main_Agency_Counts.csv") |>
  read_csv() |> 
  # rename to match crosswalk 
  rename(mainagency_tags = Main.Agency.Tag) |> 
  left_join(crosswalk |> distinct(main_agency_acronym, mainagency_tags)) |> 
  # filter to agencies in corr data 
  filter(main_agency_acronym %in% corr_main$main_agency_acronym) |>
  group_by(icpsr = icpsr_id, year, main_agency_acronym) |> 
  # roll up to department / main agency level in case it was not already 
  summarise(inbox_count = sum(count),
            inbox_total = sum(total_letters)) |> 
  ungroup() 

inbox_main %<>% mutate(icpsr_year = paste(icpsr, year, sep = "_")) 

zeros <- inbox_main |> 
  expand(icpsr_year, main_agency_acronym)

inbox_main %<>% full_join(zeros) %>% 
  mutate(icpsr = coalesce(icpsr, str_remove(icpsr_year, "_.*") |> as.double() ),
         year = coalesce(year, str_remove(icpsr_year, ".*_")|> as.double() ) ,
         inbox_count = replace_na(inbox_count, 0)
         ) %>% 
  ungroup()  %>% 
  group_by(icpsr, year)  %>% 
  # roll up to department / main agency level in case it was not already 
  fill(inbox_total, .direction = "updown") %>% 
  mutate(inbox_any_agency = sum(inbox_count, na.rm = T)) %>%
  ungroup() 

inbox_main %<>% arrange(icpsr_year) %>% 
  mutate(inbox_percent = (inbox_count/inbox_any_agency))

# check 
inbox_main |> filter(!main_agency_acronym %in% corr_main$main_agency_acronym)
corr_main |> filter(!main_agency_acronym %in% inbox_main$main_agency_acronym)

save(inbox_main, file = here::here("data", "inbox_main.Rdata"))


inbox_corr_main <- full_join(inbox_main, corr_main) |> 
  full_join(corr_main_constituent) |> 
  full_join(corr_main_policy)


save(inbox_corr_main, file = here::here("data", "inbox_corr_main.rda"))



inbox_corr_main %<>% full_join(crosswalk |> select(main_agency_acronym, department_agency_acronym))


