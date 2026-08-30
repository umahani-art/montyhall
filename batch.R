# batch.R
# Render one report per year by passing a different Google Sheets tab (gid)
library(rmarkdown)

KEY <- "1RoiO9bfpbXowprWdZrgtYXG9_WuK3NFemwlvDGdym7E"

build_url <- function(gid) {
  paste0(
    "https://docs.google.com/spreadsheets/d/",
    KEY,
    "/export?gid=",
    gid,
    "&format=csv"
  )
}

# GIDs you provided
GID_2020 <- "1335284952"
GID_2019 <- "1948400967"
GID_2018 <- "169937930"
GID_2017 <- "1505080523"
GID_2016 <- "873598574"

years <- c(2020, 2019, 2018, 2017, 2016)
gids  <- c(GID_2020, GID_2019, GID_2018, GID_2017, GID_2016)

for (i in seq_along(years)) {

  yr  <- years[i]
  gid <- gids[i]
  url <- build_url(gid)

  rmarkdown::render(
    input = "salary-report.Rmd",
    output_file = paste0("ASU-", yr, "-Salary-Report.html"),
    params = list(url = url),
    envir = new.env()
  )
}

cat("Done: check your folder for ASU-2016..2020-Salary-Report.html\n")
