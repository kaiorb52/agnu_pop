
options(timeout = Inf)

download.file(
  "https://digitallibrary.un.org/nanna/record/4060887/files/2026_10_15_votes_ga.csv?withWatermark=0&withMetadata=0&registerDownload=1&version=1",
  destfile = "data/raw/agnu.csv"
)

