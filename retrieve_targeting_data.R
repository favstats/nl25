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
library(glue)

inspck <- installed.packages() %>% 
  as_tibble() %>% 
  pull(Package)

if(!("metatargetr" %in% inspck)){
  remotes::install_github('favstats/metatargetr')
}


thecntry <- "NL"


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

probe <- get_page_insights("288295911466", timeframe = "LAST_90_DAYS",
                           include_info = "targeting_info")
if (is.null(probe$ds) || !nrow(probe) || length(unique(probe$ds)) != 1L)
  stop("Date probe has no unambiguous targeting date")
probe_day <- as.Date(probe$ds[[1L]], format = "%Y-%m-%d")
if (is.na(probe_day) || probe_day > Sys.Date()) stop("Invalid targeting probe date")

# wtm_data <-
#   openxlsx::read.xlsx("data/Presidential candidates, last 30 days.xlsx", sheet = 2) %>% janitor::clean_names()


library(httr)

csv_candidate <- tempfile(fileext = ".csv")
tryCatch({
  # thecntry <- "CA"
  url <- "https://data-api.whotargets.me/advertisers-export-csv"
  
  token <- Sys.getenv("WHO_TARGETS_TOKEN")
  
  headers <- add_headers(
    accept = "application/json",
    `accept-language` = "en-US,en;q=0.9,de-DE;q=0.8,de;q=0.7,nl;q=0.6,it;q=0.5,sv;q=0.4,is;q=0.3",
    # authorization = paste("Bearer", token),
    `x-access-token` = token ,
    `content-type` = "application/json",
    priority = "u=1, i",
    `sec-ch-ua` = '"Chromium";v="134", "Not:A-Brand";v="24", "Google Chrome";v="134"',
    `sec-ch-ua-mobile` = "?0",
    `sec-ch-ua-platform` = '"macOS"',
    `sec-fetch-dest` = "empty",
    `sec-fetch-mode` = "cors",
    `sec-fetch-site` = "same-site"
  )
  
  body <- list(
    alpha2 = stringr::str_to_lower(thecntry),
    should_be_emailed = FALSE
  )
  
  response <- POST(url, headers, body = body, encode = "json")
  
  # library(tidyverse)
  
  # vroom::vroom(url(content(response, "parsed")$url))
  
  httr::stop_for_status(response)
  download.file(content(response, "parsed")$url, destfile = csv_candidate, mode = "wb")
}, error = function(e) {
  message("Advertiser refresh unavailable; using the committed advertiser CSV")
  if (!file.exists("wtmdata.csv")) stop("No cached advertiser CSV")
  csv_candidate <<- NULL
})
uswtm <- readr::read_csv(if (is.null(csv_candidate)) "wtmdata.csv" else csv_candidate)

# count(enti)


# uswtm %>% count(entities.name, entities_groups.group_name) %>% View()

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
  filter(platforms.name == "Meta") %>% 
  mutate(page_name = name) %>% 
  filter(party != "Oth")
# View()

# wtm_data %>% count(entities.name)


# uswtm %>% count(entities.short_name, platforms.name, sort = T) %>% View()

# rommeta <- readr::read_csv("data/Romania 2024 - meta.csv") %>% 
#   select(page_id, party) %>% 
#   drop_na() %>% 
#   distinct(page_id, .keep_all = T)  %>%
#   mutate_all(as.character) %>% 
#   filter(party != "-") %>% 
#   left_join(wtm_data %>% mutate(party = entities.short_name) %>% select(party, entities.name))

# rommeta %>% count(party) %>% View()

# bind_rows(wtm_data) %>%
#   # filter(party %in% c("ProL", "ProC")) %>% 
#   # count(page_id)
#   filter(page_id == "6095483909") %>% View()
#   View()

all_dat <- bind_rows(wtm_data) %>%
  
  distinct(page_id, .keep_all = T) %>%
  add_count(page_name, sort  = T) %>%
  mutate(remove_em = n >= 2 & str_ends(page_id, "0")) %>%
  filter(!remove_em) %>%
  # filter(n >= 2) %>%
  # filter(n >= 2 & str_ends(page_id, "0", negate = T)) %>%
  select(-n)  %>%
  mutate_all(as.character)

# all_dat %>% count(party)


# all_dat %>% count(party)

# wtm_data %>% 
#   filter(party == "Donald Trump") %>% View()
#   count(party)
# #   
#   uswtm %>% 
#     count(entities.short_name, sort = T) %>% View()

# all_dat %>% count(party, sort = T)
# all_dat %>% nrow
# getwd()
source("R/targeting-release.R")
pair <- read_targeting_pair(thecntry, probe_day)
# The existing Dutch report is an ID inventory, independent of the snapshot date.
assets_url <- paste0("https://api.github.com/repos/favstats/meta_ad_reports2/releases/tags/",
                     thecntry, "-last_90_days")
assets <- httr2::resp_body_json(httr2::req_perform(httr2::request(assets_url)))$assets
names_rds <- vapply(assets, function(x) x$name, character(1))
names_rds <- names_rds[grepl("^\\d{4}-\\d{2}-\\d{2}\\.rds$", names_rds)]
names_rds <- names_rds[substr(names_rds, 1, 10) <= as.character(pair$day)]
if (!length(names_rds)) stop("Missing Dutch advertiser report")
report_name <- max(names_rds)
message("Using advertiser ID inventory ", report_name, " with release ", pair$day)
report_url <- sprintf("https://github.com/favstats/meta_ad_reports2/releases/download/%s-last_90_days/%s",
                      thecntry, report_name)
report_file <- tempfile(fileext = ".rds")
httr2::req_perform(httr2::request(report_url), path = report_file)
report <- readRDS(report_file)
unlink(report_file)
if (!is.data.frame(report) || !nrow(report) || !("page_id" %in% names(report)))
  stop("Missing or unreadable advertiser IDs in the report")
ids <- unique(as.character(report$page_id))
ids <- setdiff(ids, "0")
if (!length(ids) || anyNA(ids) || !all(grepl("^[0-9]+$", ids))) stop("Invalid report IDs")
da7 <- complete_window(pair$windows[["7"]], ids, 7L, thecntry, pair$day, probe_day)
da30 <- complete_window(pair$windows[["30"]], ids, 30L, thecntry, pair$day, probe_day)
publish_targeting(da7, da30, all_dat, thecntry, pair$day, advertiser_csv = csv_candidate)
