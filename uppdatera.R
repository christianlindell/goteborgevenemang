# Hämtar programmen från alla källor, sparar dem i data/ och bygger
# _site/index.html. Körs varje natt av GitHub Actions (se .github/workflows).
#
# Körs från projektmappen:  Rscript uppdatera.R
#
# Om en källa misslyckas eller plötsligt ger noll rader används den senast
# sparade filen i data/ för den källan, och sidan visar en varning.

source("R/hjalp.R")
source("R/kallor.R")
source("R/bygg_sida.R")
source("R/karta.R")

IDAG <- Sys.Date()
HORISONT <- IDAG + 180   # visa evenemang ett halvår framåt

dir.create("data", showWarnings = FALSE)
varningar <- character()

las_cache <- function(namn) {
  f <- file.path("data", paste0(namn, ".csv"))
  if (!file.exists(f)) return(tom_tabell())
  x <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
  x$start <- as.Date(x$start); x$slut <- as.Date(x$slut)
  tibble::as_tibble(x)
}

resultat <- purrr::imap(KALLOR, function(fn, namn) {
  ny <- tryCatch(fn(), error = function(e) {
    message(namn, ": FEL - ", conditionMessage(e)); NULL
  })
  if (is.null(ny) || nrow(ny) == 0) {
    message(namn, ": använder sparad data")
    varningar <<- c(varningar, namn)
    return(las_cache(namn))
  }
  message(namn, ": ", nrow(ny), " rader")
  utils::write.csv(ny, file.path("data", paste0(namn, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  ny
})

# Göteborg & Co:s kalender kan innehålla samma konsert som en egen källa;
# ta bort sådana rader (samma titel och startdatum).
if (!is.null(resultat$goteborgco)) {
  nyckel <- function(x) paste(tolower(rensa(x$titel)), x$start)
  ovriga <- dplyr::bind_rows(resultat[names(resultat) != "goteborgco"])
  resultat$goteborgco <- resultat$goteborgco[!nyckel(resultat$goteborgco) %in% nyckel(ovriga), ]
}

alla <- dplyr::bind_rows(resultat)
if (nrow(alla) == 0) stop("Inga evenemang alls - avbryter utan att skriva sidan.")

# Behåll det som pågår eller börjar inom horisonten. Rader utan datum
# ("Går nu") behålls. Utan slutdatum räknas startdatumet, utom för teater där
# premiären kan ligga bakåt medan föreställningen fortfarande spelas.
sista <- dplyr::coalesce(alla$slut, alla$start)
pagar <- is.na(sista) | sista >= IDAG | (alla$kategori == TEATER & is.na(alla$slut))
inom <- is.na(alla$start) | alla$start <= HORISONT
ev <- alla[pagar & inom, ]

utils::write.csv(ev, "data/evenemang.csv", row.names = FALSE, fileEncoding = "UTF-8")
scener <- tryCatch(scen_koordinater(ev), error = function(e) {
  message("karta: positioner kunde inte uppdateras - ", conditionMessage(e)); las_scener()
})
bygg_sida(ev, varningar, "_site/index.html", scener = scener)
message("Klart: ", nrow(ev), " evenemang, ", length(varningar), " källor med varning.")
