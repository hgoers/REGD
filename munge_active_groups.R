library(tidyverse)
library(googlesheets4)

groups_raw <- read_sheet("1wegiBYxtxUw6QrYl93tg_nEZyvTb4La8hA0leDN1Ktc")
groups_full_names <- readxl::read_excel(here::here("app", "ucdp-actor-231 2.xlsx")) |> 
  janitor::clean_names()

groups_df <- groups_raw |> 
  pivot_longer(startyear:endyear4, 
               names_to = "conflict_period", 
               values_to = "year", 
               values_drop_na = T) |> 
  distinct(conflict_id, side_a, side_b, side_b_id, territory_name, conflict_period, year) |> 
  left_join(
    select(groups_full_names, side_b_id = actor_id, name_orig_full_eng)
  ) |> 
  mutate(conflict_period = str_remove(conflict_period, "startyear|endyear")) |> 
  group_by(conflict_id, side_a, side_b, side_b_id, name_orig_full_eng, territory_name, conflict_period) |> 
  summarise(year = paste(year, collapse = " - ")) |> 
  group_by(side_a, side_b, side_b_id, name_orig_full_eng, territory_name) |> 
  summarise(year = paste(year, collapse = ", ")) |> 
  mutate(group_name_unique = glue::glue("{side_b} in {str_remove(side_a, 'Government of ')}"),
         multi_names = if_else(side_b != name_orig_full_eng, 1, 0),
         search_string_start = if_else(
           multi_names == 1, 
           glue::glue('("{name_orig_full_eng}" OR "{side_b}") AND "{side_a}"'),
           glue::glue('"{side_b}" AND "{side_a}"')
         )) |> 
  arrange(side_b)

write_csv(groups_df, "app/active_groups.csv")
