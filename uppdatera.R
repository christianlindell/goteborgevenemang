# Hämtar programmen från alla källor, sparar dem i data/ och bygger
# _site/index.html. Körs varje natt av GitHub Actions (se .github/workflows).
#
# Körs från projektmappen:  Rscript uppdatera.R
#
# Om en källa misslyckas eller plötsligt ger noll rader används den senast
# sparade filen i data/ för den källan, och sidan visar en varning. Undantag:
# källorna i TOMT_OK (R/kallor.R) får vara tomma.

source("R/hjalp.R")
source("R/kallor.R")
source("R/bygg_sida.R")
source("R/karta.R")

IDAG <- Sys.Date()
HORISONT <- IDAG + 180   # visa evenemang ett halvår framåt

dir.create("data", showWarnings = FALSE)
varningar <- character()
utan_program <- character()

las_cache <- function(namn) {
  f <- file.path("data", paste0(namn, ".csv"))
  if (!file.exists(f)) return(tom_tabell())
  x <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
  if (!nrow(x)) return(tom_tabell())
  x$start <- as.Date(x$start); x$slut <- as.Date(x$slut)
  if (is.null(x$biljett)) x$biljett <- x$lank   # filer sparade före 2026-12-29
  tibble::as_tibble(x)
}

resultat <- purrr::imap(KALLOR, function(fn, namn) {
  ny <- tryCatch(fn(), error = function(e) {
    message(namn, ": FEL - ", conditionMessage(e)); NULL
  })
  if (!is.null(ny) && nrow(ny) == 0 && namn %in% names(TOMT_OK)) {
    message(namn, ": inga kommande visningar")
    utan_program <<- c(utan_program, TOMT_OK[[namn]])
  } else if (is.null(ny) || nrow(ny) == 0) {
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
nyckel <- function(x) paste(tolower(rensa(x$titel)), x$start)
if (!is.null(resultat$goteborgco)) {
  ovriga <- dplyr::bind_rows(resultat[!names(resultat) %in% c("goteborgco", "spelning")])
  resultat$goteborgco <- resultat$goteborgco[!nyckel(resultat$goteborgco) %in% nyckel(ovriga), ]
}

# spelning.se har lägst prioritet. Där heter konserterna ofta något annat än hos
# arrangören ("Ebba Forsberg – Hallelujah" / "Ebba Forsberg på Draken Live"),
# så en rad räknas också som dubblett när scen och startdatum stämmer och
# titlarna har minst ett ord på fyra bokstäver eller mer gemensamt.
if (!is.null(resultat$spelning) && nrow(resultat$spelning)) {
  ovriga <- dplyr::bind_rows(resultat[names(resultat) != "spelning"])
  ord <- function(t) { w <- strsplit(tolower(t), "[^[:alnum:]]+")[[1]]; w[nchar(w) >= 4] }
  plats_lik <- function(a, b) {
    a <- gsub("[^[:alnum:]]", "", tolower(a)); b <- gsub("[^[:alnum:]]", "", tolower(b))
    nzchar(a) & nzchar(b) & (a == b | startsWith(a, b) | startsWith(b, a))
  }
  sp <- resultat$spelning
  dubblett <- nyckel(sp) %in% nyckel(ovriga) | vapply(seq_len(nrow(sp)), function(i) {
    o <- ovriga[!is.na(ovriga$start) & ovriga$start == sp$start[i], ]
    o <- o[plats_lik(o$plats, sp$plats[i]), ]
    any(vapply(o$titel, function(t) length(intersect(ord(t), ord(sp$titel[i]))) > 0, TRUE))
  }, TRUE)
  message("spelning: ", sum(dubblett), " dubbletter borttagna")
  resultat$spelning <- sp[!dubblett, ]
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
bygg_sida(ev, varningar, "_site/index.html", scener = scener, utan_program = utan_program)
message("Klart: ", nrow(ev), " evenemang, ", length(varningar), " källor med varning.")
