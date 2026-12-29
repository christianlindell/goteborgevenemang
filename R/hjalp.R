# Gemensamma hjälpfunktioner: hämtning, datumtolkning och tom tabell.

ANVANDARAGENT <- "goteborg-evenemang (privat evenemangskalender, en gang per dygn)"

# Hämtar en sida och returnerar ett xml2-dokument. Väntar en sekund mellan
# anrop så att ingen webbplats får flera förfrågningar i snabb följd.
hamta_html <- function(url) {
  Sys.sleep(1)
  svar <- httr2::request(url) |>
    httr2::req_user_agent(ANVANDARAGENT) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  xml2::read_html(httr2::resp_body_string(svar))
}

# Den tabell som alla källfunktioner returnerar. `lank` går till sidan som
# beskriver evenemanget, `biljett` till biljettbokningen.
tom_tabell <- function() {
  tibble::tibble(
    kategori = character(), plats = character(), titel = character(),
    datum_text = character(), start = as.Date(character()),
    slut = as.Date(character()), lank = character(),
    biljett = character(), status = character()
  )
}

ny_rad <- function(kategori, plats, titel, datum_text, start, slut = start,
                   lank, biljett = NA_character_, status = NA_character_) {
  # Utan egen biljettlänk bokar man via beskrivningssidan.
  if (is.na(biljett) || !nzchar(biljett)) biljett <- lank
  tibble::tibble(
    kategori = kategori, plats = plats, titel = rensa(titel),
    datum_text = rensa(datum_text), start = as.Date(start),
    slut = as.Date(slut), lank = lank, biljett = biljett,
    status = status
  )
}

rensa <- function(x) stringr::str_squish(x)

# Svenska månadsnamn och förkortningar -> månadsnummer.
MANADER <- c(
  jan = 1, januari = 1, feb = 2, februari = 2, mar = 3, mars = 3,
  apr = 4, april = 4, maj = 5, jun = 6, juni = 6, jul = 7, juli = 7,
  aug = 8, augusti = 8, sep = 9, sept = 9, september = 9, okt = 10,
  oktober = 10, nov = 11, november = 11, dec = 12, december = 12
)

manad_nr <- function(namn) {
  unname(MANADER[tolower(sub("\\.$", "", namn))])
}

# Gissar år när källan bara anger dag och månad: ett datum som skulle ligga mer
# än `bakat_dagar` dagar bakåt i tiden antas höra till nästa år.
gissa_datum <- function(dag, manad, idag = Sys.Date(), bakat_dagar = 60) {
  ar <- as.integer(format(idag, "%Y"))
  d <- as.Date(sprintf("%d-%02d-%02d", ar, manad, dag))
  ifelse(d < idag - bakat_dagar, as.Date(sprintf("%d-%02d-%02d", ar + 1L, manad, dag)), d) |>
    as.Date(origin = "1970-01-01")
}

# Tolkar datum som "3, 4, 5 dec", "16 dec, 15 maj" eller "30 nov 19.00".
# Returnerar alla datum som hittas, i ordning.
tolka_dagar_manad <- function(txt, idag = Sys.Date(), bakat_dagar = 60) {
  monster <- "((?:\\d{1,2}\\s*,\\s*)*\\d{1,2})\\s+([[:alpha:]]+)\\.?"
  traffar <- stringr::str_match_all(tolower(txt), monster)[[1]]
  datum <- as.Date(character())
  for (i in seq_len(nrow(traffar))) {
    m <- manad_nr(traffar[i, 3])
    if (is.na(m)) next
    dagar <- as.integer(strsplit(traffar[i, 2], "\\s*,\\s*")[[1]])
    datum <- c(datum, gissa_datum(dagar, m, idag, bakat_dagar))
  }
  datum
}

# Tolkar "05 dec. 2026 — 07 mars 2027", "12 — 20 dec. 2026" och "05 jan. 2027".
# Returnerar c(start, slut).
tolka_intervall <- function(txt) {
  delar <- stringr::str_split(txt, "\\s*[\u2014\u2013-]\\s*")[[1]]
  ett_datum <- function(s, reserv = NULL) {
    dag <- as.integer(stringr::str_match(s, "^\\s*(\\d{1,2})")[, 2])
    man <- manad_nr(stringr::str_match(s, "\\d{1,2}\\s+([[:alpha:]]+)")[, 2])
    ar <- as.integer(stringr::str_match(s, "(\\d{4})")[, 2])
    if (is.na(man) && !is.null(reserv)) man <- reserv$man
    if (is.na(ar) && !is.null(reserv)) ar <- reserv$ar
    list(dag = dag, man = man, ar = ar)
  }
  slut <- ett_datum(delar[length(delar)])
  start <- if (length(delar) > 1) ett_datum(delar[1], slut) else slut
  som_datum <- function(d) {
    if (any(is.na(unlist(d)))) return(as.Date(NA))
    as.Date(sprintf("%d-%02d-%02d", d$ar, d$man, d$dag))
  }
  c(som_datum(start), som_datum(slut))
}

# Datum som "4 dec" eller "4 dec 2026", oberoende av systemets språkinställning
# (GitHub Actions kör med engelsk locale).
KORT_MANAD <- c("jan", "feb", "mar", "apr", "maj", "jun", "jul", "aug", "sep", "okt", "nov", "dec")
fmt_datum <- function(d, med_ar = FALSE) {
  ut <- paste(as.integer(format(d, "%d")), KORT_MANAD[as.integer(format(d, "%m"))])
  if (med_ar) ut <- paste(ut, format(d, "%Y"))
  ifelse(is.na(d), NA_character_, ut)
}

# Sammanfattar flera speldatum: "2, 4 och 11 dec" eller "2 dec – 9 jan (19 föreställningar)".
sammanfatta_dagar <- function(d) {
  d <- sort(unique(d))
  if (length(d) == 1) return(fmt_datum(d))
  if (length(d) <= 3) {
    if (length(unique(format(d, "%m"))) == 1) {
      dagar <- as.integer(format(d, "%d"))
      return(paste(paste(dagar[-length(dagar)], collapse = ", "), "och", fmt_datum(d[length(d)])))
    }
    return(paste(fmt_datum(d), collapse = ", "))
  }
  sprintf("%s – %s (%d föreställningar)", fmt_datum(min(d)), fmt_datum(max(d)), length(d))
}

# "Premiär 27 november 2026" -> datum
tolka_fullt_datum <- function(txt) {
  m <- stringr::str_match(tolower(txt), "(\\d{1,2})\\s+([[:alpha:]]+)\\.?\\s+(\\d{4})")
  if (is.na(m[1, 1])) return(as.Date(NA))
  as.Date(sprintf("%s-%02d-%02d", m[1, 4], manad_nr(m[1, 3]), as.integer(m[1, 2])))
}
