library(tidyverse)
library(janitor)
library(httr2)
library(jsonlite)

index <- read.csv("nwtf_index.csv") |> 
  clean_names()

index <- index |> 
  mutate(
    article_id = str_extract(doi, "\\d+$"),
    posted_date = as.Date(posted_date)
  )

fs_username <- Sys.getenv("FSusername")
fs_password <- Sys.getenv("FSpassword")

make_date_chunks <- function(start, end) {
  starts <- seq(start, end, by = "1 year")
  
  tibble(chunk_start = starts) |> 
    mutate(
      chunk_end = pmin(chunk_start + years(1) - days(1), end)
    )
}

date_chunks <- index |> 
  select(article_id, posted_date) |> 
  mutate(today = Sys.Date()) |> 
  mutate(chunks = map2(posted_date, today, make_date_chunks)) |> 
  select(article_id, chunks) |> 
  unnest(chunks)


get_figshare_stats <- function(article_id, start_date, end_date, counter) {
  
  req <- request("https://stats.figshare.com") |> 
    req_url_path("lboro", "breakdown", "day", counter, "article", article_id) |> 
    req_url_query(start_date = as.character(start_date), end_date = as.character(end_date)) |> 
    req_auth_basic(fs_username, fs_password)
  
  resp <- tryCatch(
    req_perform(req),
    error = function(e) {
      message("Failed for article_id ", article_id, " (", counter, ", ", start_date, " to ", end_date, "): ", e$message)
      return(NULL)
    }
  )
  
  if (is.null(resp)) return(NULL)
  
  resp_body_json(resp, simplifyVector = FALSE)
}

stats_results <- date_chunks |> 
  expand_grid(counter = c("views", "downloads")) |> 
  mutate(stats = pmap(
    list(article_id, chunk_start, chunk_end, counter), 
    get_figshare_stats
  ))

write_json(
  stats_results,
  paste0("figshare_stats_", Sys.Date(), ".json"),
  auto_unbox = TRUE,
  pretty = TRUE
)
