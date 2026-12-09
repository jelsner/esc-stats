fastest_to_topN <- function(top_n = 10L, min_debut_year = 1977L,
                            include_cutoff_ties = TRUE, refresh = FALSE) {
  
  if (length(top_n) != 1L || !is.numeric(top_n) || !is.finite(top_n) ||
      top_n < 1 || top_n != floor(top_n) || top_n > .Machine$integer.max) {
    stop("top_n must be a positive whole number.")
  }
  top_n <- as.integer(top_n)
  
  # Find tournament results relative to the esc-stats project root.
  paths <- c(
    "data/output/ddc_full_tournament_data_auto.csv",
    "data/output/ddc_team_data.csv",
    "player-team-network/ddc_team_data.csv"
  )
  results_file <- paths[file.exists(paths)][1L]
  if (is.na(results_file)) {
    stop("Could not find the tournament CSV. Open esc-stats.Rproj and try again.")
  }
  
  events <- read.csv(results_file, fileEncoding = "UTF-8",
                     stringsAsFactors = FALSE)
  required <- c("Year", "Division", "Player1", "Player2")
  if (!all(required %in% names(events))) {
    stop("Tournament CSV is missing: ",
         paste(setdiff(required, names(events)), collapse = ", "))
  }
  
  # A debut is a player's first dated Open result in either player column.
  events <- subset(events, trimws(Division) == "Open" & !is.na(Year))
  appearances <- data.frame(
    Player = trimws(c(events$Player1, events$Player2)),
    Year = rep(events$Year, 2L)
  )
  appearances <- subset(appearances,
                        !is.na(Player) & !Player %in% c("", "Unknown"))
  if (!nrow(appearances)) stop("No dated Open player appearances found.")
  
  debuts <- aggregate(Year ~ Player, data = appearances, FUN = min)
  names(debuts)[2] <- "DebutYear"
  
  # Reuse previously downloaded standings for this threshold.
  cache <- sprintf("data/output/ddc_open_top%d_by_year.csv", top_n)
  
  if (refresh || !file.exists(cache)) {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop('Run install.packages("jsonlite"), then call fastest_to_topN() again.')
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
    if (!length(years)) stop("The website returned no ranking years.")
    
    standings <- do.call(rbind, lapply(years, function(y) {
      message("Reading Open rankings for ", y)
      rows <- fetch(paste0("op=get-rankings&year=", y))
      rows <- subset(rows, division == "O" &
                       as.integer(rank) >= 1L &
                       as.integer(rank) <= top_n)
      if (!nrow(rows)) stop("No qualifying Open rankings returned for ", y)
      
      data.frame(
        Year = y,
        PlayerID = rows$player_id,
        Player = trimws(players$name[match(rows$player_id, players$id)]),
        Rank = as.integer(rows$rank)
      )
    }))
    
    if (anyNA(standings)) stop("Incomplete standings returned by the website.")
    dir.create(dirname(cache), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(tmpdir = dirname(cache))
    on.exit(unlink(tmp), add = TRUE)
    write.csv(standings, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (!file.rename(tmp, cache)) stop("Could not save standings to ", cache)
  } else {
    standings <- read.csv(cache, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  }
  
  gaps <- setdiff(seq(min(standings$Year), max(standings$Year)), standings$Year)
  if (length(gaps)) message("Missing ranking years: ", paste(gaps, collapse = ", "))
  
  # Find each player's first observed year at or above the chosen threshold.
  standings <- standings[order(standings$Year, standings$Rank), ]
  first <- standings[!duplicated(standings$PlayerID), ]
  if (anyDuplicated(first$Player)) {
    stop("Two ranked players share a name. Resolve their identities before joining.")
  }
  
  first$DebutYear <- debuts$DebutYear[match(first$Player, debuts$Player)]
  bad <- is.na(first$DebutYear) | first$DebutYear > first$Year
  if (any(bad)) {
    warning("Excluded players with missing or inconsistent debuts: ",
            paste(first$Player[bad], collapse = ", "))
  }
  first <- first[!bad & first$DebutYear >= min_debut_year, ]
  
  # Rank by elapsed calendar years. Players with equal times share a rank.
  first$Years <- first$Year - first$DebutYear
  first$SpeedRank <- as.integer(rank(first$Years, ties.method = "min"))
  first <- first[order(first$Years, first$Player), ]
  
  out <- first[first$SpeedRank <= 20L,
               c("SpeedRank", "Player", "DebutYear", "Year", "Rank", "Years")]
  names(out)[4:5] <- c(sprintf("FirstTop%dYear", top_n), "RankThatYear")
  if (!include_cutoff_ties) out <- head(out, 20L)
  rownames(out) <- NULL
  out
}

# Show the fastest players to reach the Open top 5.
fastest_to_topN(5)