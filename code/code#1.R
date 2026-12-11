# Loading packages needed for analysis
library(dplyr) 
library(tidyr)
library(readr)
library(ggplot2)
library(tidyverse)
library(stringr)

# Importing datasets

## Teams dataset
teams <- read.csv("teams.csv")

##FIFA Ranking Dataset
fifa_ranking <- read.csv("fifa_ranking.csv")

## Teams Stats dataset
team_key_stats <- read.csv("team_key_stats.csv")
## attempts at goal
attemps_at_goal <- read.csv("attempts_at_goal.csv")

View(attemps_at_goal)
# EDA & Data wrangling
### Cleaning FIFA ranking table
clean_rank <- fifa_ranking %>%
  select(RK,Team)%>%  # subsetting needed columns
  separate_wider_delim(cols = RK,
                       delim = " ",
                       names = 'RK',
                       too_many = 'drop')
clean_rank <- clean_rank |>
  mutate(Final_rank= case_when(
    Team == "ESP" ~ 1,
    Team == "ARG" ~ 2,
    Team == "ENG" ~ 3 ,
    Team == "FRA" ~ 4,
    Team == "NOR" ~ 5,
    Team == "BEL" ~ 6,
    Team == "MAR" ~ 7,
    Team ==  "SUI" ~ 8,
    Team == "MEX" ~ 9,
    Team == "COL" ~ 10,
    Team == "BRA" ~ 11,
    Team == "USA" ~ 12,
    Team == "POR" ~ 13,
    Team == "CAN" ~ 14,
    Team == "EGY" ~ 15,
    Team =="PAR" ~ 16,
    Team == "NED" ~ 17,
    Team == "GER" ~ 18,
    Team == "CIV" ~ 19,
    Team == "CRO" ~ 20,
    Team == "JPN" ~ 21,
    Team == "AUS" ~ 22,
    Team == "COD" ~ 23,
    Team == "GHA" ~ 24,
    Team == "ECU" ~ 25,
    Team == "RSA" ~ 26,
    Team == "SWE" ~ 27,
    Team == "AUT" ~ 28,
    Team == "BIH" ~ 29,
    Team == "ALG" ~ 30,
    Team == "SEN" ~ 31,
    Team == "CPV" ~ 32,
    Team == "IRN" ~ 33,
    Team == "KOR" ~ 34,
    Team == "TUR" ~ 35,
    Team == "SCO" ~ 36,
    Team == "URU" ~ 37,
    Team == "KSA" ~ 38,
    Team == "CZE" ~ 39,
    Team == "NZL" ~ 40,
    Team == "QAT" ~ 41,
    Team ==  "CUW" ~ 42,
    Team == "PAN" ~ 43,
    Team == "JOR" ~ 44,
    Team == "HTI" ~ 45,
    Team == "UZB" ~ 46,
    Team == "TUN" ~ 47,
    Team == "IRQ" ~ 48
  ))
  


clean_rank <- clean_rank |>
  select(Team,Initial_rank,Final_rank) |>
  arrange(Final_rank) |>
  filter(!is.na(Final_rank)) |>
  mutate(
    seed_group = case_when(
      Initial_rank >= 1  & Initial_rank <= 12 ~ "Seeds 1-12",
      Initial_rank >= 13 & Initial_rank <= 24 ~ "Seeds 13-24",
      Initial_rank >= 25 & Initial_rank <= 36 ~ "Seeds 25-36",
      Initial_rank >= 37 & Initial_rank <= 48 ~ "Seeds 37-48")
  )
View(clean_rank)

glimpse(clean_rank)
summary(clean_rank)
### Joining tables FIFA ranking and teams to get team with their initial ranking
teams_with_rank <-
  
  left_join(clean_rank,teams, by= c('Team' = 'team_id')) %>% # joining on team is team id with the rank
  drop_na(team_name) # removing cases that have na values for team_name entirely from dataset

View(teams_with_rank) 
glimpse(teams_with_rank)
summary(teams_with_rank)
team_stats_wide <- team_key_stats %>%
  filter(team_id != "CONTEST") %>%
  select(match_id, team, team_id, metric, value) %>%
  pivot_wider(
    names_from  = metric,
    values_from = value
  )

View(team_stats_wide)
glimpse(team_stats_wide)
summary(team_stats_wide)

d <- team_key_stats %>% filter(team_id != "CONTEST")
View(d) # 32 entries per match meaning we have 16 varibale per team


#  "16 (4)" -> 16, "57.1%" -> 57.1, "107.3 km" -> 107.3
main_vals <- d %>%
  transmute(team, match_id,
            metric = str_remove(metric, "\\s*\\(.*\\)"),
            v = parse_number(raw))

# number in brackets, e.g. "16 (4)" -> 4 (only where brackets exist)
bracket_vals <- d %>%
  filter(str_detect(raw, "\\(")) %>%
  transmute(team, match_id,
            metric = paste(str_remove(metric, "\\s*\\(.*\\)"), "-",
                           str_extract(metric, "(?<=\\().*(?=\\))")),
            v = as.numeric(str_extract(raw, "(?<=\\()[0-9.]+(?=\\))")))

country_avg_stats <- bind_rows(main_vals, bracket_vals) %>%
  group_by(country = team, metric) %>%
  summarize(avg = round(mean(v, na.rm = TRUE), 2), .groups = "drop") %>%
  pivot_wider(names_from = metric, values_from = avg, names_prefix = "avg_")

write_csv(country_avg_stats, "country_avg_stats.csv") # Saving new dataset locally

View(country_avg_stats)
glimpse(country_avg_stats)
summary(country_avg_stats)


# Subsetting needed variables of interest; exploration




View(clean_rank)


vars_of_interesr <- country_avg_stats |>
  select(country,avg_xG,avg_Goals,avg_Possession,`avg_Pass Completion %`, `avg_Completed Line Breaks`, `avg_Completed Line Breaks`,`avg_Defensive Pressures Applied`) 
view(vars_of_interesr)
## calculating a new variables by dividinng on target attempts by at goal

goals <- country_avg_stats |>
  select(country, avg_Goals, avg_xG) |>
  mutate(accuracy = avg_Goals - avg_xG)
View(goals)
View(teams
     )


country_avg_stats <- country_avg_stats |>
  mutate(
    xG_difference = avg_Goals - avg_xG,
    absolute_xG_difference = abs(xG_difference)
  ) |>
  mutate(efficiency = (avg_Goals / avg_xG) * 100) |>
  mutate(efficiency = round(efficiency,2))
View(country_avg_stats)
