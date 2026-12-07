library(httr2)
library(rvest)
library(stringr)
library(fs)

## ---- 1. One function to fetch + parse one gauge ----
get_photo_table <- function(pass, nsn, photo_total = 100) {
  url <- sprintf(
    "https://pvs.nupointsystems.com/api/photo-slider-by-nsn?pass=%s&photo_total=%d",
    pass, photo_total
  )
  html <- request(url) |>
    req_user_agent("Mozilla/5.0") |>
    req_perform() |>
    resp_body_string()
  
  page <- read_html(html)
  a <- page |> html_elements('a[data-fancybox="images"]')
  
  url_img  <- a |> html_attr("href")
  caption  <- a |> html_attr("data-caption")
  fname    <- path_file(url_img)
  
  # timestamp straight from the filename (UTC)
  ts <- str_match(fname, "_(\\d{14})\\.jpg$")[, 2]
  ts <- as.POSIXct(ts, format = "%Y%m%d%H%M%S", tz = "UTC")
  
  data.frame(
    nsn        = nsn,
    datetime_utc = ts,
    file       = fname,
    url        = url_img,
    temp_c     = as.numeric(str_match(caption, "Temperature:\\s*(-?[\\d.]+)")[, 2]),
    battery_v  = as.numeric(str_match(caption, "Battery\\s*([\\d.]+)V")[, 2]),
    trigger    = str_match(caption, "Trigger:\\s*(\\w+)")[, 2],
    lat        = as.numeric(str_match(caption, "Location:\\s*(-?[\\d.]+),")[, 2]),
    lon        = as.numeric(str_match(caption, "Location:\\s*-?[\\d.]+,\\s*(-?[\\d.]+)")[, 2]),
    stringsAsFactors = FALSE
  )
}

## ---- 2. Download, skipping files already on disk ----
download_photos <- function(df, root = "nupoint") {
  d <- path(root, df$nsn[1]); dir_create(d)
  for (i in seq_len(nrow(df))) {
    f <- path(d, df$file[i])
    if (!file_exists(f)) {
      request(df$url[i]) |> req_user_agent("Mozilla/5.0") |> req_perform(path = f)
      Sys.sleep(0.3)   # polite; these links are often satellite-backed
    }
  }
  invisible(d)
}

## ---- 3. Run it ----
pass <- "%F3uq%2C%F7%85cW%03%28m%0A%00"   # the token for this gauge
df <- get_photo_table(pass, nsn = "07OB001", photo_total = 100)

head(df)
download_photos(df)
write.csv(df, "nupoint/07OB001_index.csv", row.names = FALSE)