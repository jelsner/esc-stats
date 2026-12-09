fastest_to_top10 <- function(min_debut_year = 1977L,
                             include_cutoff_ties = TRUE,
                             refresh = FALSE) {
  
  # Use the full tournament results when available.
  candidates <- c(
    "data/output/ddc_full_tournament_data_auto.csv",
    "data/output/ddc_team_data.csv",
    "player-team-network/ddc_team_data.csv"
  )
  results_file <- candidates[file.exists(candidates)][1L]
  if (is.na(results_file)) {
    stop("Open esc-stats.Rproj in RStudio, then run the script again.")
  }
  
  events <- read.csv(results_file, stringsAsFactors = FALSE,
                     fileEncoding = "UTF-8")
  stopifnot(all(c("Year", "Division", "Player1", "Player2") %in% names(events)))
  
  # A debut is the first dated Open result in either player column.
  events <- subset(events, trimws(Division) == "Open" & !is.na(Year))
  appearances <- data.frame(
    Player = trimws(c(events$Player1, events$Player2)),
    Year = rep(events$Year, 2L)
  )
  appearances <- subset(appearances,
                        !is.na(Player) & !Player %in% c("", "Unknown"))
  debuts <- aggregate(Year ~ Player, appearances, min)
  names(debuts)[2] <- "DebutYear"
  
  cache <- "data/output/ddc_open_top10_by_year.csv"
  
  if (refresh || !file.exists(cache)) {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop('Run install.packages("jsonlite") in the Console, then click Source again.')
    }
    
    fetch <- function(query) {
      url <- paste0("https://doubledisccourt.com/data/ddc.php?", query)
      tmp <- tempfile()
      on.exit(unlink(tmp))
      download.file(url, tmp, method = "libcurl", mode = "wb", quiet = TRUE,
                    headers = c("X-Requested-With" = "XMLHttpRequest"))
      jsonlite::fromJSON(tmp)
    }
    
    players <- fetch("op=load-player")
    years <- sort(unique(as.integer(fetch("op=get-rankings&allYears=true")$year)))
    if (!length(years) || anyNA(years)) stop("Could not read ranking years.")
    
    standings <- do.call(rbind, lapply(years, function(y) {
      message("Reading Open standings for ", y)
      rows <- fetch(paste0("op=get-rankings&year=", y))
      rows <- subset(rows, division == "O" & as.integer(rank) %in% 1:10)
      if (!nrow(rows)) stop("No Open top-10 standings returned for ", y)
      
      data.frame(
        Year = y,
        PlayerID = rows$player_id,
        Player = trimws(players$name[match(rows$player_id, players$id)]),
        Rank = as.integer(rows$rank)
      )
    }))
    
    if (anyNA(standings)) stop("Incomplete standings. Check the website and retry.")
    dir.create(dirname(cache), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(tmpdir = dirname(cache))
    on.exit(unlink(tmp), add = TRUE)
    write.csv(standings, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (!file.rename(tmp, cache)) stop("Could not save standings to ", cache)
  } else {
    standings <- read.csv(cache, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  }
  
  gaps <- setdiff(seq(min(standings$Year), max(standings$Year)), standings$Year)
  if (length(gaps)) message("Missing ranking years: ", paste(gaps, collapse = ", "))
  
  # Keep each player's earliest observed top-10 year and their rank that year.
  standings <- standings[order(standings$Year, standings$Rank), ]
  first <- standings[!duplicated(standings$PlayerID), ]
  if (anyDuplicated(first$Player)) {
    stop("Two ranked players share a name. Check their identities before joining.")
  }
  first$DebutYear <- debuts$DebutYear[match(first$Player, debuts$Player)]
  bad <- is.na(first$DebutYear) | first$DebutYear > first$Year
  if (any(bad)) {
    warning("Missing or inconsistent debut for: ",
            paste(first$Player[bad], collapse = ", "))
  }
  
  first <- first[!bad & first$DebutYear >= min_debut_year, ]
  first$Years <- first$Year - first$DebutYear
  first$SpeedRank <- as.integer(rank(first$Years, ties.method = "min"))
  first <- first[order(first$Years, first$Player), ]
  
  out <- first[first$SpeedRank <= 20L,
               c("SpeedRank", "Player", "DebutYear", "Year", "Rank", "Years")]
  names(out)[4:5] <- c("FirstTop10Year", "RankThatYear")
  if (!include_cutoff_ties) out <- head(out, 20L)
  rownames(out) <- NULL
  out
}

print(fastest_to_top10(), row.names = FALSE)
