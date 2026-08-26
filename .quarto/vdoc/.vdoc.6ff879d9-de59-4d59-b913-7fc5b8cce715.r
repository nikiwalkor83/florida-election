#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
library(dplyr)
library(htmltools)
library(leaflet)
library(readr)
library(sf)
library(stringr)
library(tigris)
library(tidyr)

options(tigris_use_cache = TRUE)
#
#
#
#
#
#
#
#
#
official_results_url <- paste0(
  "https://results.elections.myflorida.com/Index.asp?",
  "ElectionDate=11/8/2022"
)

local_results_file <- "data/florida_governor_2022.csv"
if (!file.exists(local_results_file)) {
  stop("Missing local election data file: ", local_results_file)
}

election_long <- read_csv(local_results_file, show_col_types = FALSE) |>
  mutate(
    candidate = case_when(
      str_detect(str_to_lower(candidate), "desantis") ~ "Ron DeSantis",
      str_detect(str_to_lower(candidate), "crist") ~ "Charlie Crist",
      str_detect(str_to_lower(candidate), "gimenez") ~ "Carmen Jackie Gimenez",
      str_detect(str_to_lower(candidate), "roos") ~ "Hector Roos",
      TRUE ~ candidate
    ),
    party = recode(candidate,
      "Ron DeSantis" = "Republican (REP)",
      "Charlie Crist" = "Democrat (DEM)",
      "Carmen Jackie Gimenez" = "No Party Affiliation (NPA)",
      "Hector Roos" = "Libertarian Party of Florida (LPF)"
    )
  ) |>
  filter(!is.na(votes), !is.na(party))

party_palette <- c(
  "Republican (REP)" = "#c0392b",
  "Democrat (DEM)" = "#2471a3",
  "No Party Affiliation (NPA)" = "#7f8c8d",
  "Libertarian Party of Florida (LPF)" = "#d68910"
)

candidate_details <- election_long |>
  group_by(county) |>
  mutate(
    total_votes = sum(votes),
    vote_percentage = 100 * votes / total_votes
  ) |>
  arrange(desc(votes), .by_group = TRUE) |>
  summarise(
    candidate_chart = paste0(
      '<tr><td><span style="display:inline-block;width:10px;height:10px;background:',
      unname(party_palette[party]),
      ';margin-right:6px;"></span>', candidate,
      '</td><td>', party,
      '</td><td style="text-align:right;">', format(votes, big.mark = ','),
      '</td><td style="text-align:right;">', sprintf('%.2f%%', vote_percentage), '</td></tr>',
      collapse = ""
    ),
    .groups = "drop"
  )

# Clean election data: one winning row per county.
election_results <- election_long |>
  group_by(county) |>
  mutate(
    total_votes = sum(votes),
    vote_percentage = 100 * votes / total_votes,
    winner = votes == max(votes, na.rm = TRUE)
  ) |>
  filter(winner) |>
  summarise(
    candidate = first(candidate),
    party = first(party),
    votes = first(votes),
    vote_percentage = first(vote_percentage),
    total_votes = first(total_votes),
    winner = first(candidate),
    margin = votes - max(election_long$votes[election_long$county == first(county) & election_long$candidate != first(candidate)]),
    .groups = "drop"
  ) |>
  mutate(county = str_remove(county, " County$"))
#
#
#
#
#
#
#
#
normalize_county <- function(x) {
  x |>
    str_to_lower() |>
    str_replace_all("[^a-z]", "")
}

florida_counties <- counties(state = "FL", cb = TRUE, class = "sf") |>
  transmute(county = NAME, geometry, county_key = normalize_county(NAME))

election_results <- election_results |>
  mutate(county_key = normalize_county(county))

county_map_data <- florida_counties |>
  left_join(election_results, by = "county_key", suffix = c("_geo", "")) |>
  mutate(county = county_geo) |>
  left_join(
    candidate_details |>
      transmute(
        county_key = normalize_county(county),
        candidate_chart
      ),
    by = "county_key"
  )

if (nrow(florida_counties) != 67 || n_distinct(election_results$county_key) != 67 ||
    anyNA(county_map_data$candidate)) {
  missing_counties <- county_map_data |>
    filter(is.na(candidate)) |>
    pull(county)
  stop("County join validation failed. Missing: ", paste(missing_counties, collapse = ", "))
}

party_colors <- colorFactor(
  palette = unname(party_palette),
  domain = names(party_palette)
)

county_map_data <- county_map_data |>
  mutate(
    popup = paste0(
      "<strong>", county, " County</strong><br>",
      "Winner: ", winner, "<br>",
      "Party: ", party, "<br>",
      "Votes: ", format(votes, big.mark = ","), "<br>",
      "Vote percentage: ", sprintf("%.2f%%", vote_percentage), "<br>",
      "Margin of victory: ", format(margin, big.mark = ","), " votes<br>",
      "Total governor votes: ", format(total_votes, big.mark = ","),
      "<hr><strong>All contenders</strong>",
      '<table style="width:100%;font-size:0.9em;border-collapse:collapse;">',
      '<tr><th style="text-align:left;">Candidate</th><th style="text-align:left;">Party</th><th>Votes</th><th>%</th></tr>',
      candidate_chart, '</table>'
    )
  )
#
#
#
#
#
#
#
#
leaflet(county_map_data, width = "100%", height = 680) |>
  addTiles(attribution = "&copy; OpenStreetMap contributors") |>
  addPolygons(
     fillColor = ~party_colors(party),
     fillOpacity = 0.9,
    color = "#ffffff",
    weight = 1,
    opacity = 1,
    highlightOptions = highlightOptions(weight = 3, color = "#222222", bringToFront = TRUE),
    label = ~paste0(county, " County: ", winner, " (", sprintf("%.2f%%", vote_percentage), ")"),
    labelOptions = labelOptions(
      direction = "auto",
      sticky = FALSE,
      noHide = FALSE,
      opacity = 0.95,
      textsize = "12px"
    ),
    popup = ~HTML(popup),
    popupOptions = popupOptions(maxWidth = 300)
  ) |>
  addLegend(
    position = "bottomright",
    colors = unname(party_palette),
    labels = names(party_palette),
    title = "Winning party",
    opacity = 0.9
  ) |>
  fitBounds(-87.7, 24.3, -80.0, 31.1)
#
#
#
#
#
#
#
#
#
#
