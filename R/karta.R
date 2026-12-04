# Koordinater för scenerna, till kartfliken på sidan.
#
# data/scener.csv är en cache: scen (samma korta namn som i scen-menyn), lat,
# lng och varifrån positionen kom. Scener som saknas där slås upp en gång och
# sparas:
#   1. platsen i Göteborg & Co:s kalender (redan hämtad under körningen),
#   2. annars scenens sida på spelning.se (koordinater i JSON-LD),
#   3. annars adressen efter kommatecknet i `plats` ("Brygg, Vasaplatsen 2")
#      via OpenStreetMaps Nominatim (högst en fråga per sekund, enligt deras
#      användarvillkor; resultatet sparas så att samma adress aldrig frågas igen).
# Scener som inte går att placera sparas med tom position och kommer inte med
# på kartan. Rätta eller fyll i för hand direkt i CSV-filen vid behov.

SCEN_CACHE <- "data/scener.csv"
NOMINATIM_MAX <- 15   # högst så många nya uppslag per körning
SPELNING_MAX <- 80    # högst så många scensidor på spelning.se per körning (en per sekund)

kort_plats <- function(x) sub("\\s*\\(.*$|,.*$", "", x)

las_scener <- function() {
  if (!file.exists(SCEN_CACHE))
    return(data.frame(scen = character(), lat = numeric(), lng = numeric(), kalla = character()))
  utils::read.csv(SCEN_CACHE, encoding = "UTF-8", stringsAsFactors = FALSE)
}

gbg_positioner <- function() {
  ev <- tryCatch(gbg_evenemang(), error = function(e) list())
  ut <- lapply(ev, function(e) {
    loc <- if (is.list(e$information$contact)) e$information$contact$location
    if (!is.list(loc) || is.null(loc$lat)) return(NULL)
    data.frame(scen = kort_plats(gbg_plats(e)), lat = as.numeric(loc$lat), lng = as.numeric(loc$lng))
  })
  do.call(rbind, ut)
}

# Position från scenens sida på spelning.se (JSON-LD av typen EventVenue).
# Slugen kommer från hamta_spelning(); saknas den (källan misslyckades) prövas
# namnet som slug. /goteborg/<slug> omdirigeras till rätt ort. Positioner
# utanför Göteborgsområdet avvisas: spelning.se anger t.ex. GSO:s gästspel i
# Dublin som en scen i Göteborg, och då blir positionen tom eller fel.
spelning_position <- function(scen) {
  slug <- SPELNING_SCENER$slug[scen]
  if (is.null(slug) || is.na(slug) || !nzchar(slug)) slug <- slugga(scen)
  if (!nzchar(slug)) return(NULL)
  d <- hamta_html(paste0(SPELNING_BAS, "/goteborg/", slug))
  for (o in las_jsonld_typ(d, "EventVenue")) {
    lat <- as.numeric(o$geo$latitude %||% NA); lng <- as.numeric(o$geo$longitude %||% NA)
    if (!is.na(lat) && !is.na(lng) && lat > 57.4 && lat < 58.1 && lng > 11.5 && lng < 12.6)
      return(c(lat, lng))
  }
  NULL
}

las_jsonld_typ <- function(d, typ) {
  ut <- list()
  for (j in rvest::html_text(rvest::html_elements(d, "script[type='application/ld+json']"))) {
    v <- tryCatch(jsonlite::fromJSON(j, simplifyVector = FALSE), error = function(e) NULL)
    if (is.list(v) && identical(v$`@type`, typ)) ut <- c(ut, list(v))
  }
  ut
}

nominatim <- function(adress) {
  Sys.sleep(1.1)
  svar <- httr2::request("https://nominatim.openstreetmap.org/search") |>
    httr2::req_url_query(q = adress, format = "json", limit = 1, countrycodes = "se") |>
    httr2::req_user_agent(ANVANDARAGENT) |> httr2::req_timeout(30) |> httr2::req_perform() |>
    httr2::resp_body_json()
  if (!length(svar)) return(c(NA_real_, NA_real_))
  as.numeric(c(svar[[1]]$lat, svar[[1]]$lon))
}

# Returnerar en tabell scen/lat/lng för alla scener i `ev` och uppdaterar cachen.
scen_koordinater <- function(ev) {
  cache <- las_scener()
  platser <- unique(ev$plats)
  saknas <- unique(kort_plats(platser))
  saknas <- saknas[!saknas %in% cache$scen]
  if (length(saknas)) {
    gbg <- gbg_positioner()
    uppslag <- 0
    spelning_uppslag <- 0
    nya <- lapply(saknas, function(s) {
      m <- if (!is.null(gbg)) gbg[gbg$scen == s, ] else NULL
      if (!is.null(m) && nrow(m)) return(data.frame(scen = s, lat = m$lat[1], lng = m$lng[1], kalla = "Göteborg & Co"))
      if (spelning_uppslag < SPELNING_MAX) {
        spelning_uppslag <<- spelning_uppslag + 1
        p <- tryCatch(spelning_position(s), error = function(e) NULL)
        if (!is.null(p)) return(data.frame(scen = s, lat = p[1], lng = p[2], kalla = "spelning.se"))
      }
      full <- platser[kort_plats(platser) == s][1]
      adress <- if (grepl(",", full)) rensa(sub("^[^,]*,", "", full)) else ""
      if (nzchar(adress) && uppslag < NOMINATIM_MAX) {
        uppslag <<- uppslag + 1
        p <- tryCatch(nominatim(paste(adress, "Göteborg")), error = function(e) c(NA, NA))
        if (!anyNA(p)) return(data.frame(scen = s, lat = p[1], lng = p[2], kalla = paste("Nominatim:", adress)))
      }
      data.frame(scen = s, lat = NA_real_, lng = NA_real_, kalla = "ingen position")
    })
    cache <- rbind(cache, do.call(rbind, nya))
    cache <- cache[order(cache$scen), ]
    utils::write.csv(cache, SCEN_CACHE, row.names = FALSE, fileEncoding = "UTF-8")
  }
  cache[cache$scen %in% kort_plats(platser) & !is.na(cache$lat), c("scen", "lat", "lng")]
}
