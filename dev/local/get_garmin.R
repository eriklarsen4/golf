# garmin ct10/connect

library(httr)
library(jsonlite)
install.packages("garminfit")
library(garminfit)

garmin <- utils::unzip(
  zipfile = 'C:/Users/Erik/Desktop/Programming/R/Sports/garmin/GarminConnect_2026_08_01.zip',
  list = T
)

golf_files <- garmin |> 
  dplyr::filter(grepl(x = Name, pattern = 'DI-GOLF', ignore.case = T))

uz_golf_files <- utils::unzip(
  zipfile = 'C:/Users/Erik/Desktop/Programming/R/Sports/garmin/GarminConnect_2026_08_01.zip',
  files = golf_files$Name,
  exdir = 'garmin/garmin_extract/2026-08-01'
)

# scorecard data
garmin |> 
  dplyr::filter(grepl(Name, pattern = 'SCORECARD')) |> 
  dplyr::filter(grepl(Name, pattern = '.json')) |> 
  dplyr::pull(Name) %>%
  paste0(getwd(), '/../garmin/', .) |> 
  jsonlite::read_json(simplifyVector = T) |> 
  purrr::keep_at('data') %>%
  purrr::map_df(.,.f = as.data.frame)

# scorecard metadata
garmin |> 
  dplyr::filter(grepl(Name, pattern = 'SCORECARD')) |> 
  dplyr::filter(grepl(Name, pattern = '.json')) |> 
  dplyr::pull(Name) %>%
  paste0(getwd(), '/../garmin/', .) |> 
  jsonlite::read_json(simplifyVector = T) |> 
  purrr::keep_at('data') %>%
  purrr::map_df(.,.f = as.data.frame) |> 
  dplyr::mutate(date = lubridate::as_date(startTime), .after = formattedEndTime) |> 
  dplyr::full_join(
    DBI::dbGetQuery(conn = con, statement = paste0("SELECT DISTINCT r.player_name AS roundPlayerName, c.course_name, c.lat, c.long, c.course_rating, c.slope, r.tees, r.date, r.tot_gross, r.tot_net FROM rounds AS r INNER JOIN courses AS c ON c.course_name = r.course_name AND c.tees = r.tees ORDER BY date;"))
  ) |> 
  dplyr::relocate(tees, .after = teeBox) |> 
  dplyr::relocate(course_name, .after = courseGlobalId) |> 
  dplyr::relocate(slope, .after = teeBoxSlope) |> 
  dplyr::relocate(course_rating, .after = teeBoxRating) |> 
  dplyr::distinct(date, id, courseGlobalId, course_name, courseSnapshotId, tees, teeBox, course_rating, teeBoxRating, slope, teeBoxSlope, tot_gross, strokes, tot_net, handicappedStrokes)


course_db_garmin_xref_key <- garmin |> 
  dplyr::filter(grepl(Name, pattern = 'SCORECARD')) |> 
  dplyr::filter(grepl(Name, pattern = '.json')) |> 
  dplyr::pull(Name) %>%
  paste0(getwd(), '/../garmin/', .) |> 
  jsonlite::read_json(simplifyVector = T) |> 
  purrr::keep_at('data') %>%
  purrr::map_df(.,.f = as.data.frame) |> 
  dplyr::mutate(date = lubridate::as_date(startTime), .after = formattedEndTime) |> 
  dplyr::full_join(
    DBI::dbGetQuery(conn = con, statement = paste0("SELECT DISTINCT r.player_name AS roundPlayerName, c.course_name, c.lat, c.long, c.course_rating, c.slope, r.tees, r.date FROM rounds AS r INNER JOIN courses AS c ON c.course_name = r.course_name AND c.tees = r.tees ORDER BY date;"))
  ) |> 
  dplyr::relocate(tees, .after = teeBox) |> 
  dplyr::relocate(course_name, .after = courseGlobalId) |> 
  dplyr::relocate(slope, .after = teeBoxSlope) |> 
  dplyr::relocate(course_rating, .after = teeBoxRating) |> 
  dplyr::filter(!is.na(courseGlobalId)) |> 
  dplyr::distinct(courseGlobalId, course_name, courseSnapshotId, tees, teeBox, course_rating, teeBoxRating, slope, teeBoxSlope) |> 
  dplyr::filter(grepl(course_name, pattern = 'Dell'))



# CT10-level DF ----
shots_DF <- garmin |> 
  dplyr::filter(grepl(Name, pattern = 'golf', ignore.case = T)) |> 
  dplyr::filter(grepl(Name, pattern = 'SHOT', ignore.case = T)) |> 
  dplyr::pull(Name) %>%
  paste0(getwd(), '/../garmin/', .) |> 
  jsonlite::read_json(simplifyVector = T) |> 
  # jsonlite::fromJSON() |> 
  purrr::keep_at('data') %>%
  purrr::map_df(., .f = as.data.frame) |> 
  jsonlite::flatten() |> 
  dplyr::mutate(yds = meters / 0.9144) |> 
  as.data.frame() |>
  tidyr::as_tibble(.name_repair = 'universal') |> 
  dplyr::rename_with(~ gsub("\\.([a-zA-Z])", "\\U\\1", ., perl = TRUE)) |> 
  dplyr::group_by(scorecardId) |> 
  dplyr::arrange(scorecardId, holeNumber, shotOrder) |> 
  dplyr::ungroup() |> 
  dplyr::relocate(yds, .after = meters) |> 
  dplyr::rename(club_id = clubId)



# club data ----
club_DF <- garmin |> # club data
  dplyr::filter(grepl(Name, pattern = 'golf', ignore.case = T)) |> 
  dplyr::filter(grepl(Name, pattern = 'club\\_', ignore.case = T)) |> 
  dplyr::pull(Name) %>%
  paste0(getwd(), '/../garmin/', .) |> 
  jsonlite::read_json(simplifyVector = T) |> 
  purrr::keep_at('data') %>%
  purrr::map_df(., .f = as.data.frame) |> 
  dplyr::rename(clubTypeId = value) |> 
  dplyr::filter(grepl(name, pattern = '^Driver|(^3 Wood)|[4-9] Iron|(Pitching|Gap|Sand|Lob) Wedge|Putter')) |> 
  dplyr::full_join(
    garmin |> # club metadata
      dplyr::filter(grepl(Name, pattern = 'golf', ignore.case = T)) |> 
      dplyr::filter(grepl(Name, pattern = 'club\\.', ignore.case = T)) |> 
      dplyr::pull(Name) %>%
      paste0(getwd(), '/../garmin/', .) |> 
      jsonlite::read_json(simplifyVector = T) |> 
      purrr::keep_at('data') %>%
      purrr::map_df(., .f = as.data.frame)
  ) |> 
  dplyr::select(-c(shaftLength:lieAngle,displayRange)) |> 
  dplyr::mutate(club = name,
                club = dplyr::case_when(grepl(club, pattern = 'Dr') ~ 'D',
                                        grepl(club, pattern = '3 W') ~ '3W',
                                        grepl(club, pattern = 'Iron') ~ gsub(club, pattern = '\\sIron', replacement = ''),
                                        grepl(club, pattern = 'Wedge') ~ gsub(club, pattern = '^([A-Z]{1})(.+$)', replacement = '\\1W'),
                                        grepl(club, pattern = 'Putter') ~ 'P')) |> 
  dplyr::relocate(c(club, model), .after = name) |> 
  dplyr::rename(club_id = id) |> 
  dplyr::select(-name, -retired, -deleted) |> 
  dplyr::full_join(
    # DBI::dbGetQuery(conn = con, statement = paste0("SELECT DISTINCT * FROM equipment ORDER BY date, loft;"))
    DBI::dbGetQuery(conn = con, statement = paste0("SELECT DISTINCT date, hole, stroke AS shotOrder, club FROM club_metrics ORDER BY date, hole, stroke;"))
  ) |> 
  dplyr::arrange(date, clubTypeId) |> 
  dplyr::relocate(date, .before = 1) |> 
  dplyr::select(-flexTypeId, -averageDistance, -adviceDistance,-lastModifiedTime, -valid)

shots_DF |> 
  dplyr::full_join(
    club_DF # |> dplyr::select(-c(model, valid, flexTypeId, dplyr::contains("Distance"), head_brand:adjustment_date))
  ) |> 
  dplyr::slice(10) |> 
  dplyr::select(shotOrder, club_id, club)
  # dplyr::filter(date > as.Date('2026-07-01')) |> 
  # dplyr::select(club_id, club, date, lastModifiedTime) |> 
  dplyr::filter(grepl(club, pattern = 'D'))
  dplyr::distinct(club_id, club, date, lastModifiedTime)
  dplyr::filter(grepl(shotType, pattern = 'PUTT') & date > '2026-07-01') |> 
  dplyr::select(-date, -playerProfileId) |> 
  dplyr::group_by(scorecardId) |> 
  dplyr::arrange(scorecardId, shotOrder, holeNumber) |> 
  dplyr::ungroup() |> 
  ggplot2::ggplot() +
  ggplot2::geom_density(aes(x = yds))
  dplyr::summarize(avg_putt_d = mean(yds, na.rm = T),
                   min_putt_d = min(yds, na.rm = T),
                   max_putt_d = max(yds, na.rm = T),
                   sd_putt_d = sd(yds, na.rm = T),
                   n = dplyr::n())


DBI::dbExecute(conn = con, statement = paste0("UPDATE equipment SET weight_dist_dir = 'neutral' WHERE weight_dist_dir IS NOT NULL AND club = 'D';"))
DBI::dbExecute(conn = con, statement = paste0("UPDATE dev_equipment SET weight_dist_dir = 'neutral' WHERE weight_dist_dir IS NOT NULL AND club = 'D';"))

DBI::dbExecute(conn = con, statement = paste0("UPDATE equipment SET shaft_length = 45.5 WHERE club = 'Driver';"))
DBI::dbExecute(conn = con, statement = paste0("UPDATE dev_equipment SET shaft_length = 45.5 WHERE club = 'Driver';"))
DBI::dbExecute(conn = con, statement = paste0("UPDATE equipment SET shaft_length = 43.0 WHERE club = '3W';"))
DBI::dbExecute(conn = con, statement = paste0("UPDATE dev_equipment SET shaft_length = 43.0 WHERE club = '3W';"))

DBI::dbListTables(conn = con)
clubs_DF <- garmin |> 
  dplyr::filter(grepl(Name, pattern = 'golf', ignore.case = T)) |> 
  dplyr::filter(grepl(Name, pattern = 'club\\.', ignore.case = T)) |> 
  dplyr::pull(Name) %>%
  paste0(getwd(), '/../garmin/', .) |> 
  jsonlite::read_json(simplifyVector = T) |> 
  purrr::keep_at('data') %>%
  purrr::map_df(., .f = as.data.frame)

DBI::dbGetQuery(conn = con, statement = paste0("SELECT DISTINCT * FROM courses ORDER BY course_name, tees, hole;"))
