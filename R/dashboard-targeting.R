dashboard_targeting <- function(rows, all_dat) {
  view <- rows %>%
    as_tibble() %>%
    filter(is.na(no_data)) %>%
    select(-party) %>%
    left_join(all_dat %>% select(page_id, party)) %>%
    drop_na(party) %>%
    mutate(internal_id = page_id) %>%
    filter(!(party %in% c("And", "AND", "Reg", "Oth", "Gov", "Sta", "Inv", "Pol"))) %>%
    mutate(party = entities.name) %>%
    drop_na(party) %>%
    mutate(total_spend_formatted = readr::parse_number(as.character(total_spend_formatted))) %>%
    mutate(total_num_ads = readr::parse_number(as.character(total_num_ads))) %>%
    mutate(total_spend_pct = as.numeric(as.character(total_spend_pct))) %>%
    mutate(num_ads = readr::parse_number(as.character(num_ads))) %>%
    mutate(is_exclusion = as.logical(is_exclusion))
  metrics <- c("num_ads", "total_num_ads", "total_spend_pct", "total_spend_formatted")
  if (!all(c("type", "page_id", "party", metrics) %in% names(view)))
    stop("Missing dashboard columns", call. = FALSE)
  usable <- !is.na(view$type) & nzchar(trimws(view$type)) &
    !is.na(view$page_id) & nzchar(trimws(view$page_id)) &
    !is.na(view$party) & nzchar(trimws(view$party))
  for (field in metrics) usable <- usable & is.finite(view[[field]])
  if (!nrow(view) || !all(usable))
    stop("Dashboard has missing or unusable party-targeting rows", call. = FALSE)
  view
}
