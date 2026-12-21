# 01_download_data.R | Enel daily prices from Yahoo Finance (ENEL.MI)
# Run from the project root. The supplied CSV is the replication dataset.
# Validate it offline if present. Download only when the file is absent.
# ChatGPT assisted with validation and protection of the supplied dataset.

check_enel_prices <- function() {
  path <- "Data/enel_daily_prices_2021_2026.csv"
  ticker <- "ENEL.MI"
  first_day <- as.Date("2021-12-17")
  last_day <- as.Date("2026-12-17")
  existing <- file.exists(path)

  if (existing) {
    prices <- read.csv(path)
  } else {
    if (!requireNamespace("quantmod", quietly = TRUE)) {
      stop("To download the data, first run install.packages('quantmod').")
    }
    # Yahoo's end date is exclusive. Include the last day of the sample.
    quotes <- quantmod::getSymbols(ticker, src = "yahoo",
                                   from = first_day, to = last_day + 1,
                                   auto.assign = FALSE)
    prices <- data.frame(Date = as.Date(zoo::index(quotes)),
                         zoo::coredata(quotes))
  }

  # These checks refer to the specific sample used in the group project.
  stopifnot(all(c("Date", "ENEL.MI.Close") %in% names(prices)))
  dates <- as.Date(prices$Date)
  close <- prices$ENEL.MI.Close
  stopifnot(
    nrow(prices) == 1271, !anyNA(prices), !anyNA(dates),
    !is.unsorted(dates, strictly = TRUE),
    min(dates) == first_day, max(dates) == last_day,
    is.numeric(close), all(is.finite(close)), all(close > 0),
    abs(tail(close, 1) - 9.991) < 0.0005
  )

  if (existing) {
    message("Existing CSV validated. No download or overwrite.")
  } else {
    dir.create("Data", showWarnings = FALSE)
    write.csv(prices, path, row.names = FALSE)
    message("Downloaded and validated Enel prices saved to ", path)
  }
  cat(sprintf("%d rows | %s to %s | Last close EUR %.3f\n",
              nrow(prices), as.character(first_day), as.character(last_day), tail(close, 1)))
}
check_enel_prices()
