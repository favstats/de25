source("utils.R")
source("R/meta-insights.R")
source("R/dashboard-targeting.R")
source("R/snapshot.R")


# ?get_targeting
# get_targeting("41459763029", timeframe = "LAST_90_DAYS")
# debugonce(get_targeting)

library(httr)
library(tidyverse)
library(lubridate)
library(httr2)

thecntry <- "DE"


thepkgs <-  installed.packages() %>% as_tibble() %>% pull(Package)


if(!("arrow" %in% thepkgs)){
  
  if (!(Sys.info()[["effective_user"]] %in% c("fabio", "favstats"))) {
    remove.packages("arrow")
  }
  
  Sys.setenv(LIBARROW_MINIMAL = "false")
  Sys.setenv("NOT_CRAN" = "true")
  
  print("##### please install arrow #####")
  
  options(
    HTTPUserAgent =
      sprintf(
        "R/%s R (%s)",
        getRversion(),
        paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])
      )
  )
  if (!(Sys.info()[["effective_user"]] %in% c("fabio", "favstats"))) {
    suppressMessages(
      suppressWarnings(
        install.packages(
          "arrow",
          repos = "https://packagemanager.rstudio.com/all/__linux__/focal/latest",
          quiet = TRUE
        )
      )
    )
    arrow::install_arrow(verbose = F) # verbose output to debug install errors
  }
  
}





source("R/page-insights.R")

release_day <- as.Date("2025-02-24")

# wtm_data <-
#   openxlsx::read.xlsx("data/Presidential candidates, last 30 days.xlsx", sheet = 2) %>% janitor::clean_names()

uswtm <- read_csv("data/a3e3ccea-dfac-4864-985c-215c5d15e8a7.csv.gzip") %>% 
  bind_rows(read_csv("data/77770fb9-2cd4-4b3e-9c96-9a17ce0f6dfc.csv.gzip")) %>% 
  distinct(advertisers_platforms.advertiser_platform_ref, .keep_all = T)
# count(enti)

wtm_data <-
  uswtm %>% 
  # filter(entities.short_name %in% c("Harris", "Trump", "Dems", "DemPAC", "RepPAC", "Prog", "Con", "GOP")) %>%
  # mutate(entities.short_name = fct_relevel(entities.short_name, c("Harris", "Trump", "Dems", "DemPAC", "RepPAC", "Prog", "Con", "GOP"))) %>% 
  #   arrange(entities.short_name) %>% 
  # distinct(advertisers_platforms.advertiser_platform_ref, .keep_all = T) %>% 
  mutate(party = entities.short_name) %>% 
  # mutate(party = case_when(
  #   entities.short_name == "Dems" ~ "Democrats",
  #   entities.short_name == "GOP" ~ "Republicans",
  #   entities.short_name == "Harris" ~ "Kamala Harris",
  #   entities.short_name == "Trump" ~ "Donald Trump",
  #   T ~ entities.name
  #  )) %>% 
  #     mutate(affiliation = case_when(
  #       entities.short_name == "Harris" ~ "Democratic",
  #       entities.short_name == "Trump" ~ "Republican",
  #       T ~ "Other"
  #     )) %>% 
  mutate(page_id = advertisers_platforms.advertiser_platform_ref) %>% 
  # distinct(entities.color) %>% 
  mutate(color = entities.color) %>% 
  filter(platforms.name == "Facebook") %>% 
  mutate(page_name = name)
# View()

# uswtm %>% count(entities.short_name, platforms.name, sort = T) %>% View()

# rommeta <- readr::read_csv("data/Romania 2024 - meta.csv") %>% 
#   select(page_id, party) %>% 
#   drop_na() %>% 
#   distinct(page_id, .keep_all = T)  %>%
#   mutate_all(as.character) %>% 
#   filter(party != "-") %>% 
#   left_join(wtm_data %>% mutate(party = entities.short_name) %>% select(party, entities.name))

# rommeta %>% count(party) %>% View()

all_dat <- bind_rows(wtm_data) %>%
  distinct(page_id, .keep_all = T) %>%
  add_count(page_name, sort  = T) %>%
  mutate(remove_em = n >= 2 & str_ends(page_id, "0")) %>%
  filter(!remove_em) %>%
  # filter(n >= 2) %>%
  # filter(n >= 2 & str_ends(page_id, "0", negate = T)) %>%
  select(-n)  %>%
  mutate_all(as.character)

# wtm_data %>% 
#   filter(party == "Donald Trump") %>% View()
#   count(party)
# #   
#   uswtm %>% 
#     count(entities.short_name, sort = T) %>% View()

# all_dat %>% count(party, sort = T)
# all_dat %>% nrow

read_election_window <- function(days) {
  url <- sprintf(paste0("https://github.com/favstats/meta_ad_targeting/releases/",
                        "download/%s-last_%d_days/%s.parquet"), thecntry, days, release_day)
  arrow::read_parquet(url) %>%
    select(-page_name, -party, -remove_em) %>%
    left_join(all_dat) %>%
    mutate(tframe = as.numeric(days),
           total_spend_formatted = parse_number(as.character(total_spend_formatted))) %>%
    filter(is.na(no_data))
}
da30 <- read_election_window(30L)
da7 <- read_election_window(7L)
publish_targeting(da7, da30, all_dat, thecntry, release_day, archive = TRUE)
