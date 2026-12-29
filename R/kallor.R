# En funktion per källa. Varje funktion returnerar en tabell med samma
# kolumner som tom_tabell() i hjalp.R.

TEATER <- "Teater, opera och dans"
KONSERT <- "Konserter"
FILM <- "Film"
QUIZ <- "Pubquiz"

# GöteborgsOperan ------------------------------------------------------------
hamta_operan <- function() {
  bas <- "https://www.opera.se"
  d <- hamta_html(paste0(bas, "/forestallningar/"))
  kort <- rvest::html_elements(d, "a[title][href*='/forestallningar/sasong-']")
  rader <- purrr::map(kort, function(k) {
    typ <- rvest::html_text2(rvest::html_element(k, "span"))
    titel <- rvest::html_text2(rvest::html_element(k, "h2"))
    info <- rvest::html_text2(rvest::html_element(k, "p"))
    if (is.na(info) || is.na(titel)) {
      return(NULL)
    }
    if (typ %in% c("Upplev mer")) {
      return(NULL)
    }
    # "05 dec. 2026 — 07 mars 2027, GöteborgsOperans foajé"
    datumdel <- sub(",.*$", "", info)
    scen <- if (grepl(",", info)) {
      sub("^[^,]*,\\s*", "", info)
    } else {
      "GöteborgsOperan"
    }
    if (
      grepl("turné", scen, ignore.case = TRUE) &&
        !grepl("scen|foaj", scen, ignore.case = TRUE)
    ) {
      return(NULL)
    }
    datum <- tolka_intervall(datumdel)
    ny_rad(
      kategori = if (typ == "Konsert") KONSERT else TEATER,
      plats = paste0("GöteborgsOperan (", scen, ")"),
      titel = paste0(titel, " (", tolower(typ), ")"),
      datum_text = datumdel,
      start = datum[1],
      slut = datum[2],
      lank = paste0(bas, rvest::html_attr(k, "href"))
    )
  })
  dplyr::distinct(
    dplyr::bind_rows(tom_tabell(), rader),
    titel,
    start,
    .keep_all = TRUE
  )
}

# Göteborg & Co ------------------------------------------------------------------
# api.goteborg.com/v1/events?lang=sv är det öppna gränssnitt som goteborg.com
# själv använder: hela evenemangskalendern (drygt 500 evenemang, ca 7 MB) i ett
# svar, med kategorier, plats och datum. `information$dates` anger första och
# sista speldag (inte varje föreställning). Svaret hämtas en gång per körning
# och delas av källorna nedan.
GBG_CACHE <- new.env()

gbg_evenemang <- function() {
  if (is.null(GBG_CACHE$ev)) {
    Sys.sleep(1)
    j <- httr2::request("https://api.goteborg.com/v1/events?lang=sv") |>
      httr2::req_user_agent(ANVANDARAGENT) |>
      httr2::req_timeout(90) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_perform() |>
      httr2::resp_body_string() |>
      jsonlite::fromJSON(simplifyVector = FALSE)
    GBG_CACHE$ev <- j$events
  }
  GBG_CACHE$ev
}

gbg_plats <- function(e) {
  p <- e$information$place
  if (is.list(p) && !is.null(p$title)) {
    return(avkoda_html(p$title))
  }
  loc <- e$information$contact$location
  if (is.list(loc) && !is.null(loc$name)) loc$name else ""
}

gbg_datum <- function(e) {
  d <- as.Date(substr(
    vapply(e$information$dates, function(z) z$start %||% NA_character_, ""),
    1,
    10
  ))
  sort(d[!is.na(d)])
}

# Kategorinamnen, t.ex. "Musik &amp; konserter" (HTML-kodade; räcker för grepl).
gbg_termer <- function(e) {
  unlist(lapply(e$`_embedded`$`wp:term`, function(g) {
    vapply(g, function(t) t$name %||% "", "")
  }))
}

# Spelperioden c(start, slut) för en föreställning som finns i kalendern under
# samma slug som titeln och på en plats som matchar `plats_monster`, annars NULL.
hamta_gbg_period <- function(titel, plats_monster) {
  slug <- slugga(titel)
  ev <- Filter(
    function(e) {
      grepl(paste0("^", slug, "(-\\d+)?$"), e$slug) &&
        grepl(plats_monster, gbg_plats(e))
    },
    gbg_evenemang()
  )
  for (e in ev) {
    d <- gbg_datum(e)
    if (length(d) && max(d) >= Sys.Date()) return(c(min(d), max(d)))
  }
  NULL
}

# Konserter från kalendern på scener som inte redan hämtas från egna källor.
GBG_EGNA_SCENER <- paste(
  "Konserthus",
  "Stora Teatern",
  "Pustervik",
  "Scandinavium",
  "Ullevi",
  "Partille",
  "[Oo]peran",
  "Folkteatern",
  "Stadsteater",
  "Backa Teater",
  "Aftonstj",
  "Roy",
  "Hagabion",
  "Frölundabion",
  "Angereds Bio",
  sep = "|"
)

hamta_goteborgco <- function() {
  idag <- Sys.Date()
  rader <- purrr::map(gbg_evenemang(), function(e) {
    termer <- gbg_termer(e)
    if (!any(grepl("konsert", termer, ignore.case = TRUE))) {
      return(NULL)
    }
    plats <- gbg_plats(e)
    if (grepl(GBG_EGNA_SCENER, plats)) {
      return(NULL)
    }
    d <- gbg_datum(e)
    if (!length(d) || max(d) < idag) {
      return(NULL)
    }
    biljett <- e$information$contact$tickets %||% ""
    ny_rad(
      # Shower och musikaler är ofta märkta både musik och teater.
      kategori = if (any(grepl("^Teater", termer))) TEATER else KONSERT,
      plats = if (nzchar(plats)) plats else "Göteborg",
      titel = avkoda_html(e$title$rendered),
      datum_text = if (length(d) == 1) {
        fmt_datum(d)
      } else {
        paste(fmt_datum(min(d)), "–", fmt_datum(max(d)))
      },
      start = min(d),
      slut = max(d),
      lank = e$link,
      biljett = biljett
    )
  })
  dplyr::bind_rows(tom_tabell(), rader)
}

# Göteborgs Stadsteater ------------------------------------------------------
# Översikten anger bara premiärdatum. Speldatumen finns i biljettsystemet, men
# där spärrar robots.txt både /buyingflow/ och /api/. Spelperioden hämtas i
# stället från Göteborg & Co:s kalender (se ovan). Föreställningar som inte
# finns där ännu behåller premiärdatumet.
hamta_stadsteatern <- function() {
  bas <- "https://stadsteatern.goteborg.se"
  d <- hamta_html(paste0(bas, "/pa-scen/"))
  kort <- rvest::html_elements(d, "div.teaser")
  rader <- purrr::map(kort, function(k) {
    a <- rvest::html_element(k, ".teaser__heading a")
    href <- rvest::html_attr(a, "href")
    if (is.na(href) || !grepl("^/pa-scen/\\d{4}-\\d{4}/", href)) {
      return(NULL)
    }
    datum_text <- rvest::html_text2(rvest::html_element(k, ".teaser__date"))
    scen <- rvest::html_text2(rvest::html_element(k, ".teaser__stage"))
    scen <- rensa(sub("^\\s*Scen", "", scen))
    biljett <- rvest::html_attr(rvest::html_element(k, "a.button--cta"), "href")
    titel <- rvest::html_text2(a)
    start <- tolka_fullt_datum(datum_text)
    slut <- NA
    period <- tryCatch(
      hamta_gbg_period(titel, "Stadsteater"),
      error = function(e) NULL
    )
    if (!is.null(period)) {
      start <- period[1]
      slut <- period[2]
      datum_text <- if (start == slut) {
        fmt_datum(start)
      } else {
        paste(fmt_datum(start), "–", fmt_datum(slut))
      }
    }
    ny_rad(
      kategori = TEATER,
      plats = paste0("Göteborgs Stadsteater (", scen, ")"),
      titel = titel,
      datum_text = datum_text,
      start = start,
      slut = slut,
      lank = paste0(bas, href),
      biljett = biljett
    )
  })
  dplyr::distinct(
    dplyr::bind_rows(tom_tabell(), rader),
    titel,
    .keep_all = TRUE
  )
}

# Konserthuset / Göteborgs Symfoniker -----------------------------------------
hamta_konserthuset <- function(max_sidor = 8, horisont = Sys.Date() + 180) {
  url <- "https://www.gso.se/program/konserter/"
  alla <- list()
  for (sida in seq_len(max_sidor)) {
    d <- hamta_html(url)
    kort <- rvest::html_elements(d, "a.gso-block")
    rader <- purrr::map(kort, function(k) {
      titel <- rvest::html_text2(rvest::html_element(k, ".header"))
      datum_text <- rvest::html_text2(rvest::html_element(k, ".gso-tag"))
      if (is.na(titel) || is.na(datum_text)) {
        return(NULL)
      }
      if (grepl("^Guidad tur|^Vernissage|^Litteraturafton|^Kulturkv", titel)) {
        return(NULL)
      }
      datum <- tolka_dagar_manad(datum_text)
      if (length(datum) == 0) {
        return(NULL)
      }
      status <- rvest::html_text2(rvest::html_element(k, ".ribbon"))
      ny_rad(
        kategori = KONSERT,
        plats = "Konserthuset",
        titel = titel,
        datum_text = datum_text,
        start = min(datum),
        slut = max(datum),
        lank = rvest::html_attr(k, "href"),
        status = status
      )
    })
    rader <- dplyr::bind_rows(tom_tabell(), rader)
    alla[[sida]] <- rader
    nasta <- rvest::html_attr(rvest::html_element(d, "a[rel*='next']"), "href")
    if (
      is.na(nasta) ||
        nrow(rader) == 0 ||
        min(rader$start, na.rm = TRUE) > horisont
    ) {
      break
    }
    url <- nasta
  }
  dplyr::distinct(dplyr::bind_rows(alla), lank, .keep_all = TRUE)
}

# Pustervik ---------------------------------------------------------------------
hamta_pustervik <- function() {
  bas <- "https://www.pustervik.nu"
  d <- hamta_html(paste0(bas, "/kalender"))
  # Varje månad är ett block vars text börjar med "December 2026" osv.
  lankar <- rvest::html_elements(d, "a[href^='/evenemang/']")
  rader <- purrr::map(lankar, function(a) {
    rad <- xml2::xml_parent(a)
    block <- xml2::xml_parent(xml2::xml_parent(rad))
    rubrik <- stringr::str_match(
      rvest::html_text2(block),
      "^\\s*([[:alpha:]]+)\\s+(\\d{4})"
    )
    man <- manad_nr(rubrik[1, 2])
    dag <- as.integer(rvest::html_text2(rvest::html_element(a, "span")))
    if (is.na(man) || is.na(dag)) {
      return(NULL)
    }
    titel <- rvest::html_text2(rvest::html_element(a, "h3"))
    if (grepl("pitch-a-friend", titel, ignore.case = TRUE)) {
      return(NULL)
    }
    ar_quiz <- grepl("quiz", titel, ignore.case = TRUE)
    start <- as.Date(sprintf("%s-%02d-%02d", rubrik[1, 3], man, dag))
    info <- rvest::html_text2(rvest::html_elements(a, "h3 + div span"))
    lokal <- if (length(info)) info[1] else "Pustervik"
    tid <- if (length(info) >= 3) info[3] else ""
    knapp <- rvest::html_element(rad, "a[target='_blank']")
    biljett <- rvest::html_attr(knapp, "href")
    status <- if (is.na(biljett)) {
      s <- rvest::html_text2(rvest::html_element(
        rad,
        ":scope > div:last-child"
      ))
      if (!is.na(s) && nzchar(s)) s else NA_character_
    } else {
      NA_character_
    }
    ny_rad(
      kategori = if (ar_quiz) QUIZ else KONSERT,
      plats = paste0("Pustervik (", lokal, ")"),
      titel = titel,
      datum_text = rensa(paste(fmt_datum(start), tid)),
      start = start,
      lank = paste0(bas, rvest::html_attr(a, "href")),
      biljett = biljett,
      status = status
    )
  })
  dplyr::bind_rows(tom_tabell(), rader)
}

# Hagabion ----------------------------------------------------------------------
# hagabion.se ligger bakom Cloudflare, som stoppar anrop från GitHub Actions.
# Biljetterna säljs via bio.se, vars öppna API ger alla bokningsbara visningar
# med datum. Kommande premiärer utan bokningsbara visningar finns bara på
# hagabion.se; de läggs till när den sidan går att nå.
HAGABION_BIO_ID <- 17705 # från https://bio.se/api/cinemas/slug/hagabion

slugga <- function(x) {
  x <- chartr("åäöéü", "aaoeu", tolower(x))
  gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", x))
}

hamta_hagabion_premiarer <- function() {
  d <- hamta_html("https://hagabion.se/")
  kort <- rvest::html_elements(d, ".movie_card > a[href*='/filmer/']")
  rader <- purrr::map(kort, function(a) {
    leadin <- rvest::html_text2(rvest::html_element(a, ".leadin"))
    if (is.na(leadin) || !grepl("^Premiär", leadin)) {
      return(NULL)
    }
    ny_rad(
      kategori = FILM,
      plats = "Hagabion",
      titel = rvest::html_text2(rvest::html_element(a, "h3")),
      datum_text = leadin,
      start = tolka_fullt_datum(leadin),
      slut = NA,
      lank = rvest::html_attr(a, "href")
    )
  })
  dplyr::distinct(dplyr::bind_rows(tom_tabell(), rader), lank, .keep_all = TRUE)
}

# Hämtar alla bokningsbara visningar för en biograf i bio.se (Folkets Bio och
# andra oberoende biografer). `id` och `slug` finns i https://bio.se/api/cinemas.
hamta_bio_se <- function(id, slug, plats) {
  Sys.sleep(1)
  j <- httr2::request("https://bio.se/api/cinemas/films") |>
    httr2::req_user_agent(ANVANDARAGENT) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_body_json(list(cinemaId = id)) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  # En tom lista är ett giltigt svar (se TOMT_OK), men ett svar utan listan
  # betyder att gränssnittet har ändrats.
  if (!"movies" %in% names(j)) {
    stop("bio.se-svaret saknar listan movies")
  }
  rader <- purrr::map(j$movies, function(m) {
    dagar <- as.Date(substr(
      vapply(m$sessions, function(s) s$show_date_time, ""),
      1,
      10
    ))
    dagar <- dagar[!is.na(dagar)]
    if (!length(dagar)) {
      return(NULL)
    }
    ny_rad(
      kategori = FILM,
      plats = plats,
      titel = m$movie$title,
      datum_text = sub(
        "föreställningar",
        "visningar",
        sammanfatta_dagar(dagar)
      ),
      start = min(dagar),
      slut = max(dagar),
      lank = sprintf(
        "https://bio.se/biografer/%s/film/%s/%s",
        slug,
        m$movie$id,
        slugga(m$movie$title)
      )
    )
  })
  rader <- dplyr::bind_rows(tom_tabell(), rader)
  if (length(j$movies) && !nrow(rader)) {
    stop("bio.se-svaret har filmer men inga visningar kunde tolkas")
  }
  rader
}

hamta_aftonstjarnan <- function() {
  hamta_bio_se(17706, "aftonstjarnan", "Bio Aftonstjärnan")
}
hamta_frolundabion <- function() {
  hamta_bio_se(40528, "frolundabion", "Frölundabion")
}
hamta_angeredsbio <- function() {
  hamta_bio_se(12320, "angereds-bio", "Angereds Bio")
}

hamta_hagabion <- function() {
  rader <- hamta_bio_se(HAGABION_BIO_ID, "hagabion", "Hagabion")
  premiarer <- tryCatch(hamta_hagabion_premiarer(), error = function(e) {
    message(
      "hagabion: premiärlistan på hagabion.se kunde inte hämtas - ",
      conditionMessage(e)
    )
    tom_tabell()
  })
  premiarer <- premiarer[!tolower(premiarer$titel) %in% tolower(rader$titel), ]
  dplyr::bind_rows(rader, premiarer)
}

# Bio Roy -----------------------------------------------------------------------
# Sidan är byggd med Next.js och har hela programmet som JSON i __NEXT_DATA__.
hamta_bioroy <- function() {
  d <- hamta_html("https://www.bioroy.se/")
  json <- rvest::html_text(rvest::html_element(d, "#__NEXT_DATA__"))
  pl <- jsonlite::fromJSON(
    json,
    simplifyVector = FALSE
  )$props$pageProps$programList
  visningar <- purrr::map(pl$schedule, function(s) {
    datum <- as.Date(vapply(s$dates, function(x) x$startDateDay, ""))
    list(id = s$featureId, datum = datum)
  })
  names(visningar) <- vapply(visningar, function(v) as.character(v$id), "")
  rader <- purrr::map(pl$features, function(f) {
    v <- visningar[[as.character(f$id)]]
    datum <- if (is.null(v)) as.Date(character()) else sort(v$datum)
    premiar <- if (is.null(f$premiereDate)) {
      as.Date(NA)
    } else {
      as.Date(substr(f$premiereDate, 1, 10))
    }
    if (length(datum)) {
      start <- min(datum)
      slut <- max(datum)
      txt <- if (start == slut) {
        fmt_datum(start)
      } else {
        paste(fmt_datum(start), "–", fmt_datum(slut))
      }
    } else if (!is.na(premiar)) {
      start <- premiar
      slut <- NA
      txt <- paste("Premiär", fmt_datum(premiar, TRUE))
    } else {
      start <- NA
      slut <- NA
      txt <- "Kommer snart"
    }
    ny_rad(
      kategori = FILM,
      plats = "Bio Roy",
      titel = f$info$title,
      datum_text = txt,
      start = start,
      slut = slut,
      lank = f$url
    )
  })
  dplyr::bind_rows(tom_tabell(), rader)
}

# Pubquiz (Göteborg & Co:s guide) ------------------------------------------------
# Guiden listar återkommande quiz med raderna "När: tisdagar, 19.00" och
# "Var: Brygg, Vasaplatsen 2". Nästa datum räknas fram från veckodagen.
#
# Guiden är inte alltid aktuell, så ställen som har en egen quizsida länkas dit
# i stället (verifierade 2026-12-04). Olivedals egen sida motsäger sig själv
# (rubriken säger tisdagar, löptexten onsdagar); vi följer guiden tills vidare.
QUIZ_LANKAR <- c(
  "Brygg" = "https://www.vasabrygg.se/",
  "Grace Sports Bar" = "https://www.gracesportsbar.se/quiz",
  "Kville Biljard Bar & Kök" = "https://kvillebiljard.se/",
  "Nordic Sportsbar" = "https://nordicsportsbar.se/quiz-goteborg/",
  "Notting Hill" = "https://www.nottinghill.se/",
  "Papa Mastani" = "https://papamastani.se/quiz",
  "Restaurang Olivedal" = "https://olivedal.se/quiz-goteborg/"
)
VECKODAGAR <- c(
  sondag = 0,
  mandag = 1,
  tisdag = 2,
  onsdag = 3,
  torsdag = 4,
  fredag = 5,
  lordag = 6
)

nasta_quizdatum <- function(nar, idag = Sys.Date()) {
  txt <- chartr("åäö", "aao", tolower(nar))
  if (grepl("utvalda|med jamna mellanrum", txt)) {
    return(as.Date(NA))
  }
  dagar <- VECKODAGAR[vapply(
    names(VECKODAGAR),
    function(v) grepl(v, txt),
    TRUE
  )]
  if (!length(dagar)) {
    return(as.Date(NA))
  }
  framat <- idag + 0:62
  wd <- as.POSIXlt(framat)$wday
  if (grepl("sista", txt)) {
    # sista <veckodag> i månaden: samma veckodag och sju dagar senare är ny månad
    ok <- wd %in% dagar & format(framat + 7, "%m") != format(framat, "%m")
  } else {
    ok <- wd %in% dagar
  }
  # "startar 4 november": inga datum före startdatumet
  start_fran <- stringr::str_match(txt, "startar\\s+(\\d{1,2}\\s+[a-z]+)")[, 2]
  if (!is.na(start_fran)) {
    s <- tolka_dagar_manad(start_fran, idag)
    if (length(s)) ok <- ok & framat >= s[1]
  }
  if (!any(ok)) as.Date(NA) else framat[which(ok)[1]]
}

hamta_pubquiz <- function() {
  guide <- "https://www.goteborg.com/guider/quizkvallar-i-goteborg"
  d <- hamta_html(guide)
  delar <- xml2::xml_children(rvest::html_element(d, ".post-content"))
  rubrik <- NA_character_
  lank <- NA_character_
  rader <- list()
  for (n in delar) {
    namn <- xml2::xml_name(n)
    txt <- rvest::html_text2(n)
    if (namn %in% c("h2", "h3")) {
      rubrik <- txt
      lank <- NA_character_
      next
    }
    hrefs <- rvest::html_attr(rvest::html_elements(n, "a"), "href")
    hrefs <- hrefs[
      !is.na(hrefs) & !grepl("goteborg\\.com/(platser|guider)", hrefs)
    ]
    if (is.na(lank) && length(hrefs)) {
      lank <- sub("\\?utm_.*$", "", hrefs[1])
    }
    if (!grepl("^\\s*N\u00e4r:", txt)) {
      next
    }
    nar <- rensa(stringr::str_match(txt, "N\u00e4r:\\s*([^\n]+)")[, 2])
    var <- rensa(stringr::str_match(txt, "Var:\\s*([^\n]+)")[, 2])
    if (grepl("Pustervik", var)) {
      next
    } # Pusterviks quiz hämtas från deras kalender
    start <- nasta_quizdatum(nar)
    if (is.na(start)) {
      next
    }
    stalle <- sub(",.*$", "", var)
    # Föredra ställets egen quizsida, sen guidens länk, sist guiden själv.
    rader[[length(rader) + 1]] <- ny_rad(
      kategori = QUIZ,
      plats = var,
      titel = paste("Quiz på", stalle),
      datum_text = paste0(toupper(substr(nar, 1, 1)), substring(nar, 2)),
      start = start,
      slut = NA,
      lank = if (stalle %in% names(QUIZ_LANKAR)) {
        QUIZ_LANKAR[[stalle]]
      } else if (!is.na(lank)) {
        lank
      } else {
        guide
      },
      status = "Återkommande"
    )
  }
  dplyr::bind_rows(tom_tabell(), rader)
}

# Folkteatern -------------------------------------------------------------------
# Sidan är byggd med Next.js (app router). Kalendern finns inbäddad i
# self.__next_f.push(...)-skripten som objekt {"__typename":"EventRecord",...}.
# Kategorin anges bara på första förekomsten av varje titel; senare
# förekomster är referenser ("$29:props:...").

# Plockar ut ett JSON-objekt som börjar vid position `start` genom att räkna klamrar.
las_json_objekt <- function(txt, start, max_langd = 20000) {
  tecken <- strsplit(substr(txt, start, start + max_langd), "")[[1]]
  djup <- 0
  i_strang <- FALSE
  escape <- FALSE
  for (k in seq_along(tecken)) {
    t <- tecken[k]
    if (i_strang) {
      if (escape) {
        escape <- FALSE
      } else if (t == "\\") {
        escape <- TRUE
      } else if (t == "\"") {
        i_strang <- FALSE
      }
      next
    }
    if (t == "\"") {
      i_strang <- TRUE
    } else if (t == "{") {
      djup <- djup + 1
    } else if (t == "}") {
      djup <- djup - 1
      if (djup == 0) return(substr(txt, start, start + k - 1))
    }
  }
  NA_character_
}

hamta_folkteatern <- function() {
  bas <- "https://www.folkteatern.se"
  d <- hamta_html(paste0(bas, "/events"))
  skript <- rvest::html_text(rvest::html_elements(d, "script"))
  skript <- skript[grepl("^\\s*self\\.__next_f\\.push", skript)]
  txt <- paste(
    vapply(
      skript,
      function(z) {
        arg <- sub("^\\s*self\\.__next_f\\.push\\((.*)\\)\\s*;?\\s*$", "\\1", z)
        v <- tryCatch(
          jsonlite::fromJSON(arg, simplifyVector = FALSE),
          error = function(e) NULL
        )
        if (length(v) >= 2 && is.character(v[[2]])) v[[2]] else ""
      },
      ""
    ),
    collapse = ""
  )
  pos <- gregexpr("{\"__typename\":\"EventRecord\"", txt, fixed = TRUE)[[1]]
  if (pos[1] < 0) {
    return(tom_tabell())
  }
  poster <- lapply(pos, function(p) {
    j <- las_json_objekt(txt, p)
    if (is.na(j)) {
      NULL
    } else {
      tryCatch(
        jsonlite::fromJSON(j, simplifyVector = FALSE),
        error = function(e) NULL
      )
    }
  })
  poster <- Filter(function(o) !is.null(o) && !is.null(o$startDateUnix), poster)
  if (!length(poster)) {
    return(tom_tabell())
  }
  kat_per_titel <- list()
  for (o in poster) {
    if (is.list(o$category) && is.null(kat_per_titel[[o$eventTitle]])) {
      kat_per_titel[[o$eventTitle]] <- o$category$title
    }
  }
  df <- tibble::tibble(
    titel = rensa(vapply(poster, function(o) o$eventTitle, "")),
    titel_ra = vapply(poster, function(o) o$eventTitle, ""),
    dag = as.Date(
      as.POSIXct(
        vapply(poster, function(o) o$startDateUnix / 1000, 0),
        origin = "1970-01-01",
        tz = "Europe/Stockholm"
      ),
      tz = "Europe/Stockholm"
    ),
    scen = vapply(
      poster,
      function(o) if (is.character(o$hall)) o$hall else "",
      ""
    ),
    tag = vapply(
      poster,
      function(o) if (is.character(o$tag)) o$tag else "",
      ""
    ),
    slug = vapply(poster, function(o) o$urlSlug, ""),
    kop = vapply(
      poster,
      function(o) {
        if (is.character(o$purchaseUrl)) o$purchaseUrl else NA_character_
      },
      ""
    )
  )
  df$kat <- vapply(df$titel_ra, function(t) kat_per_titel[[t]] %||% "", "")
  df <- df[df$kat != "Övrigt", ]
  grupper <- split(df, df$titel)
  rader <- purrr::map(grupper, function(g) {
    status <- if (all(g$tag == "SoldOut")) {
      "Utsålt"
    } else if (any(g$tag == "FewTickets")) {
      "Få biljetter kvar"
    } else if (all(g$tag == "Free")) {
      "Fri entré"
    } else {
      NA_character_
    }
    scen <- paste(unique(g$scen[nzchar(g$scen)]), collapse = ", ")
    ny_rad(
      kategori = if (g$kat[1] == "Musik") KONSERT else TEATER,
      plats = if (nzchar(scen)) {
        paste0("Folkteatern (", scen, ")")
      } else {
        "Folkteatern"
      },
      titel = g$titel[1],
      datum_text = sammanfatta_dagar(g$dag),
      start = min(g$dag),
      slut = max(g$dag),
      lank = paste0(bas, "/events/", g$slug[1]),
      # Köplänken gäller en viss föreställning; vid flera väljer man på sidan.
      biljett = if (nrow(g) == 1) g$kop[1] else NA_character_,
      status = status
    )
  })
  dplyr::bind_rows(tom_tabell(), unname(rader))
}

# Backa Teater ------------------------------------------------------------------
# Startsidan har ett bildspel med varje produktion och en tabell "Kommande"
# med datum, tid och biljettlänk för de närmaste föreställningarna. Hela
# spelperioden hämtas från Göteborg & Co när produktionen finns där.
hamta_backa <- function() {
  bas <- "https://stadsteatern.goteborg.se"
  d <- hamta_html(paste0(bas, "/backa-teater/"))
  kort <- rvest::html_elements(d, ".slideshow-content-container")
  rader <- purrr::map(kort, function(k) {
    titel <- rvest::html_text2(rvest::html_element(k, "h2"))
    las_mer <- rvest::html_attr(
      rvest::html_element(k, "a[href*='/produktioner/']"),
      "href"
    )
    if (is.na(titel) || is.na(las_mer)) {
      return(NULL)
    }
    kop <- rvest::html_attr(
      rvest::html_element(k, ".splash__links a.button--cta"),
      "href"
    )
    dagar_txt <- rvest::html_text2(rvest::html_elements(
      k,
      ".slideshow-table tr td:first-child"
    ))
    dagar <- do.call(c, lapply(dagar_txt, tolka_dagar_manad))
    rubrik <- rvest::html_text2(rvest::html_element(k, "h3"))
    if (length(dagar)) {
      start <- min(dagar)
      slut <- max(dagar)
      txt <- sammanfatta_dagar(dagar)
    } else {
      start <- tolka_fullt_datum(rubrik)
      slut <- NA
      txt <- rubrik
    }
    # Tabellen visar bara de närmaste speldagarna. Göteborg & Co anger ibland
    # hela spelperioden; den används då den sträcker sig längre.
    period <- tryCatch(hamta_gbg_period(titel, "Backa"), error = function(e) {
      NULL
    })
    if (!is.null(period) && (is.na(slut) || period[2] > slut)) {
      start <- min(c(start, period[1]), na.rm = TRUE)
      slut <- period[2]
      txt <- paste(fmt_datum(start), "–", fmt_datum(slut))
    }
    ny_rad(
      kategori = TEATER,
      plats = "Backa Teater",
      # Titlarna står i versaler på sidan; "DR RÖNNERSTRANDS METOD" -> "Dr Rönnerstrands Metod"
      titel = stringr::str_to_title(titel, locale = "sv"),
      datum_text = txt,
      start = start,
      slut = slut,
      lank = paste0(bas, las_mer),
      biljett = kop
    )
  })
  dplyr::distinct(
    dplyr::bind_rows(tom_tabell(), rader),
    titel,
    .keep_all = TRUE
  )
}

# Got Event (Scandinavium, Ullevi m.fl.) ----------------------------------------------
# Evenemangslistan på gotevent.se hämtas av sidans JavaScript från
# POST /api/v2/event/GetEventsTeasers. Gränssnittets kategorifilter ger inga
# träffar, så sport sorteras bort med regler nedan i stället. Reglerna är
# tumregler – justera GOT_SPORT om något hamnar fel.
GOT_SPORTARENOR <- c(
  "Frölundaborg",
  "Valhallabadet",
  "Valhalla IP",
  "Gamla Ullevi",
  "Slottsskogsvallen"
)
GOT_SPORT <- "HC |IBK|IS Herr|IS Dam|Trophy|Horse Show|Boule|UTS |varv|[Gg]alan|VM|EM |SM |Cup|[[:alpha:]]–[[:alpha:]]"
GOT_FAMILJ <- "Disney|Tomten|[Mm]usikal|[Ss]how|[Cc]irkus|[Bb]alett"

hamta_gotevent <- function() {
  bas <- "https://gotevent.se"
  rader <- list()
  skip <- 0
  repeat {
    Sys.sleep(1)
    svar <- httr2::request(paste0(bas, "/api/v2/event/GetEventsTeasers")) |>
      httr2::req_user_agent(ANVANDARAGENT) |>
      httr2::req_headers(`x-language` = "sv") |>
      httr2::req_body_json(list(
        categories = list(),
        arenas = list(),
        dates = list(),
        searchWord = "",
        skip = skip,
        take = 50
      )) |>
      httr2::req_timeout(30) |>
      httr2::req_perform()
    j <- jsonlite::fromJSON(
      httr2::resp_body_string(svar),
      simplifyVector = FALSE
    )
    kort <- j$teaserCards$`$values`
    for (e in kort) {
      titel <- rensa(e$title %||% "")
      arena <- e$arena %||% "Got Event"
      datum_text <- e$dateSpan %||% ""
      if (
        arena %in%
          GOT_SPORTARENOR ||
          grepl("[Ss]äsong", datum_text) ||
          grepl(GOT_SPORT, titel)
      ) {
        next
      }
      start <- as.Date(substr(e$eventStartDate %||% NA, 1, 10))
      # "18 december – 20 december, 2026" -> slutdatum
      slut <- start
      intervall <- stringr::str_match(
        datum_text,
        "–\\s*(\\d{1,2}\\s+[[:alpha:]]+),\\s*(\\d{4})"
      )
      if (!is.na(intervall[1, 1])) {
        slut <- tolka_fullt_datum(paste(intervall[1, 2], intervall[1, 3]))
      }
      rader[[length(rader) + 1]] <- ny_rad(
        kategori = if (grepl(GOT_FAMILJ, titel)) TEATER else KONSERT,
        plats = arena,
        titel = titel,
        datum_text = sub("^[[:alpha:]]+dag\\s+", "", datum_text),
        start = start,
        slut = slut,
        lank = paste0(bas, e$toPageUrl$url)
      )
    }
    skip <- skip + length(kort)
    if (!length(kort) || skip >= (j$totalHits %||% 0) || skip > 500) break
  }
  dplyr::distinct(dplyr::bind_rows(tom_tabell(), rader), lank, .keep_all = TRUE)
}

# Partille Arena --------------------------------------------------------------------
# Listsidan hämtar JSON från /_api/eventlistpage/getdata (sida för sida).
hamta_partille <- function() {
  bas <- "https://www.partillearena.se"
  rader <- list()
  sida <- 1
  repeat {
    Sys.sleep(1)
    url <- sprintf(
      "%s/_api/eventlistpage/getdata?tick=%d&tag=&year=&month=&day=&currentPage=%d",
      bas,
      as.integer(Sys.time()),
      sida
    )
    j <- httr2::request(url) |>
      httr2::req_user_agent(ANVANDARAGENT) |>
      httr2::req_timeout(30) |>
      httr2::req_perform() |>
      httr2::resp_body_string() |>
      jsonlite::fromJSON(simplifyVector = FALSE)
    for (e in j$ResultList) {
      typ <- e$Tag %||% ""
      if (typ %in% c("Mässa", "Tävling")) {
        next
      }
      # Listan visar bara kommande evenemang, så ett datum före i dag hör till nästa år.
      dagar <- tolka_dagar_manad(e$EventDates %||% "", bakat_dagar = 0)
      if (!length(dagar)) {
        next
      }
      rader[[length(rader) + 1]] <- ny_rad(
        kategori = if (typ == "Musik") KONSERT else TEATER,
        plats = "Partille Arena",
        titel = e$Headline,
        datum_text = e$EventDates,
        start = min(dagar),
        slut = max(dagar),
        lank = paste0(bas, e$Url),
        status = if (isTRUE(e$IsCancelled)) "Inställt" else NA_character_
      )
    }
    if (is.null(j$Pages) || sida >= j$Pages || sida >= 10) {
      break
    }
    sida <- sida + 1
  }
  dplyr::bind_rows(tom_tabell(), rader)
}

# Stora Teatern -----------------------------------------------------------------------
# WordPress. /wp-json/wp/v2/event listar evenemangen (nyast publicerade först)
# men utan speldatum. Datum, biljettlänk och tillgänglighet finns som
# schema.org-Event i JSON-LD på varje evenemangssida. För att slippa hämta
# alla sidor varje natt sparas de i data/storateatern_detaljer.csv och hämtas
# bara på nytt när evenemangets `modified` har ändrats.
# (robots.txt spärrar /program/...?-adresser; de används inte.)
ST_CACHE <- "data/storateatern_detaljer.csv"

las_jsonld_event <- function(d) {
  ut <- list()
  for (j in rvest::html_text(rvest::html_elements(
    d,
    "script[type='application/ld+json']"
  ))) {
    v <- tryCatch(
      jsonlite::fromJSON(j, simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.null(v)) {
      next
    }
    if (!is.null(v$`@type`)) {
      v <- list(v)
    }
    ut <- c(
      ut,
      Filter(function(o) is.list(o) && identical(o$`@type`, "Event"), v)
    )
  }
  ut
}

avkoda_html <- function(x) {
  rvest::html_text(xml2::read_html(paste0("<p>", x, "</p>")))
}

hamta_storateatern <- function(antal = 100) {
  bas <- "https://storateatern.se"
  lista <- httr2::request(sprintf(
    "%s/wp-json/wp/v2/event?per_page=%d&_fields=slug,link,title,modified,class_list",
    bas,
    antal
  )) |>
    httr2::req_user_agent(ANVANDARAGENT) |>
    httr2::req_timeout(30) |>
    httr2::req_perform() |>
    httr2::resp_body_string() |>
    jsonlite::fromJSON(simplifyVector = FALSE)

  cache <- if (file.exists(ST_CACHE)) {
    utils::read.csv(
      ST_CACHE,
      encoding = "UTF-8",
      stringsAsFactors = FALSE,
      colClasses = "character"
    )
  } else {
    data.frame(
      slug = character(),
      modified = character(),
      datum = character(),
      kop = character(),
      status = character()
    )
  }

  detaljer <- purrr::map(lista, function(e) {
    rad <- cache[cache$slug == e$slug & cache$modified == e$modified, ]
    if (nrow(rad)) {
      return(rad[1, ])
    }
    d <- hamta_html(e$link)
    ev <- las_jsonld_event(d)
    datum <- unique(substr(
      unlist(lapply(ev, function(o) unlist(o$startDate))),
      1,
      10
    ))
    tillg <- unique(basename(unlist(lapply(ev, function(o) {
      o$offers$availability
    }))))
    kop <- unique(unlist(lapply(ev, function(o) o$offers$url)))
    data.frame(
      slug = e$slug,
      modified = e$modified,
      datum = paste(sort(datum), collapse = ";"),
      kop = if (length(kop)) kop[1] else "",
      status = if (length(tillg) && all(tillg == "SoldOut")) "Utsålt" else ""
    )
  })
  detaljer <- dplyr::bind_rows(detaljer)
  utils::write.csv(
    detaljer,
    ST_CACHE,
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )

  rader <- purrr::map2(lista, seq_along(lista), function(e, i) {
    dagar <- as.Date(strsplit(detaljer$datum[i], ";")[[1]])
    dagar <- dagar[!is.na(dagar)]
    if (!length(dagar) || max(dagar) < Sys.Date()) {
      return(NULL)
    }
    kat <- sub(
      "^category-",
      "",
      grep("^category-", unlist(e$class_list), value = TRUE)
    )
    kategori <- if ("quiz" %in% kat) {
      QUIZ
    } else if ("musik" %in% kat) {
      KONSERT
    } else {
      TEATER
    }
    ny_rad(
      kategori = kategori,
      plats = "Stora Teatern",
      titel = avkoda_html(e$title$rendered),
      datum_text = sammanfatta_dagar(dagar),
      start = min(dagar),
      slut = max(dagar),
      lank = e$link,
      biljett = if (length(dagar) == 1) detaljer$kop[i] else NA_character_,
      status = if (nzchar(detaljer$status[i])) {
        detaljer$status[i]
      } else {
        NA_character_
      }
    )
  })

  # Komplement: programsidan har de närmaste veckornas föreställningar som
  # JSON-LD. Där finns även evenemang som publicerades före urvalet ovan.
  kanda <- vapply(lista, function(e) e$slug, "")
  prog <- las_jsonld_event(hamta_html(paste0(bas, "/sv/program/")))
  extra <- tibble::tibble(
    lank = vapply(
      prog,
      function(o) sub("\\?date=.*$", "", unlist(o$url)[1]),
      ""
    ),
    titel = vapply(prog, function(o) rensa(o$name %||% ""), ""),
    dag = as.Date(vapply(
      prog,
      function(o) substr(unlist(o$startDate)[1], 1, 10),
      ""
    )),
    kop = vapply(prog, function(o) o$offers$url %||% NA_character_, ""),
    tillg = vapply(
      prog,
      function(o) basename(o$offers$availability %||% ""),
      ""
    )
  )
  extra <- extra[!basename(sub("/$", "", extra$lank)) %in% kanda, ]
  rader_extra <- purrr::map(split(extra, extra$lank), function(g) {
    ny_rad(
      kategori = KONSERT,
      plats = "Stora Teatern",
      titel = g$titel[1],
      datum_text = sammanfatta_dagar(g$dag),
      start = min(g$dag),
      slut = max(g$dag),
      lank = g$lank[1],
      biljett = if (nrow(g) == 1) g$kop[1] else NA_character_,
      status = if (all(g$tillg == "SoldOut")) "Utsålt" else NA_character_
    )
  })
  dplyr::bind_rows(tom_tabell(), rader, unname(rader_extra))
}

# spelning.se ------------------------------------------------------------------
# Konsertsajt som samlar evenemang från biljettbolag (Tickster, Ticketmaster
# m.fl.), även kyrkor och små scener som saknas hos Göteborg & Co. Listan
# /goteborg?sida=N har 50 konserter per sida. Sidan är byggd med SvelteKit och
# har datan inbäddad som JavaScript-objekt (inte strikt JSON) i ett
# <script>-block; varje konsert börjar med {id:"...",slug:"...",title:"...".
# robots.txt spärrar bara /api/, /go/ och sökningarna, inte listan.
SPELNING_BAS <- "https://www.spelning.se"
SPELNING_SCENER <- new.env()
SPELNING_ORTER <- paste0(
  "^(Göteborg|Mölndal|Mölnlycke|Partille|Torslanda|Västra Frölunda|Hisings",
  "|Angered|Askim|Billdal|Kållered|Lindome|Sävedalen|Landvetter|Kungälv|Lerum)"
)

# Läser en JavaScript-sträng (utan citattecken) som JSON-sträng, så att
# escape-sekvenser som \" och å avkodas.
js_strang <- function(x) {
  vapply(
    x,
    function(s) {
      if (is.na(s)) {
        return(NA_character_)
      }
      tryCatch(jsonlite::fromJSON(paste0("\"", s, "\"")), error = function(e) s)
    },
    "",
    USE.NAMES = FALSE
  )
}

spelning_sida <- function(nr) {
  url <- paste0(
    SPELNING_BAS,
    "/goteborg",
    if (nr > 1) paste0("?sida=", nr) else ""
  )
  Sys.sleep(1)
  txt <- httr2::request(url) |>
    httr2::req_user_agent(ANVANDARAGENT) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
  # Varje konsert börjar med {id:"...",slug:"...". Fälten läses var för sig
  # inom konsertens del av texten (fram till nästa konsert), så att fältens
  # ordning och nya fält (listenSpotifyId och runCount tillkom i dec 2026)
  # inte spelar någon roll. Ett fält som saknas eller är null blir NA.
  str <- '"((?:[^"\\\\]|\\\\.)*)"'
  start <- stringr::str_locate_all(txt, '\\{id:"[^"]+",slug:"')[[1]][, 1]
  slut <- c(start[-1] - 1, nchar(txt))[seq_along(start)]
  bitar <- if (length(start)) substring(txt, start, pmin(slut, start + 4000)) else character()
  falt <- function(x, monster) stringr::str_match(x, monster)[, 2]
  # Scenen ligger i ett eget objekt, venue:{name:...,slug:...,city:...}.
  scen <- falt(bitar, "venue:(\\{[^{}]*\\})")
  df <- tibble::tibble(
    slug = falt(bitar, paste0('^\\{id:"[^"]+",slug:', str)),
    titel = js_strang(falt(bitar, paste0(",title:", str))),
    tid = falt(bitar, paste0(",eventDate:", str)),
    biljett = js_strang(falt(bitar, paste0(",ticketUrl:", str))),
    status = falt(bitar, ',status:"([a-z_]+)"'),
    bara_dag = falt(bitar, ",dateOnly:(true|false)") %in% "true",
    lager = falt(bitar, ',stockLevel:"([a-z_]+)"'),
    plats = js_strang(falt(scen, paste0("[{,]name:", str))),
    scen_slug = falt(scen, '[{,]slug:"([^"]*)"'),
    ort = js_strang(falt(scen, paste0("[{,]city:", str))),
    huvudscen = js_strang(falt(scen, paste0("[{,]parentName:", str)))
  )
  df <- df[!is.na(df$slug) & !is.na(df$tid) & !is.na(df$plats), ]
  # En scen inne i en annan ("Stora Scen" i Musikens Hus) skrivs
  # "Musikens Hus (Stora Scen)", som Pustervik; kartan använder namnet före parentesen.
  under <- !is.na(df$huvudscen) & nzchar(df$huvudscen)
  df$plats[under] <- paste0(df$huvudscen[under], " (", df$plats[under], ")")
  # Samma konsert kan stå två gånger på sidan (utvald + listan).
  df <- df[!duplicated(df$slug), ]
  attr(df, "fler") <- grepl(sprintf('href="/goteborg\\?sida=%d"', nr + 1), txt)
  df
}

hamta_spelning <- function(max_sidor = 40) {
  sidor <- list()
  for (nr in seq_len(max_sidor)) {
    s <- spelning_sida(nr)
    sidor[[nr]] <- s
    if (!nrow(s) || !isTRUE(attr(s, "fler"))) break
  }
  df <- dplyr::bind_rows(sidor)
  # Konserter utan status (oftast utan biljettlänk) tas inte med, som förut.
  df <- df[!duplicated(df$slug) & df$status %in% "scheduled", ]
  # Scenernas slugs sparas för kartan (scen_koordinater() i karta.R), som
  # hämtar positionen från scenens sida på spelning.se.
  k <- df[!duplicated(kort_plats(df$plats)), ]
  SPELNING_SCENER$slug <- stats::setNames(k$scen_slug, kort_plats(k$plats))
  # Behåll bara scener i Göteborg med närmaste grannkommuner. Obs: GSO:s
  # gästspel (t.ex. National Concert Hall Dublin) har ändå orten "Göteborg" på
  # spelning.se; de försvinner i stället som dubbletter mot Konserthuset i
  # uppdatera.R (samma titel och datum).
  df <- df[is.na(df$ort) | grepl(SPELNING_ORTER, df$ort), ]
  # Konserter på scener med egen källa hoppas över (samma lista som för
  # Göteborg & Co); spelning.se kallar Konserthuset "Göteborgs Konserthus".
  df <- df[!grepl(GBG_EGNA_SCENER, df$plats), ]
  # Tiden anges i UTC; speldagen räknas i svensk tid.
  df$dag <- as.Date(ifelse(
    df$bara_dag,
    substr(df$tid, 1, 10),
    format(
      as.POSIXct(df$tid, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"),
      "%Y-%m-%d",
      tz = "Europe/Stockholm"
    )
  ))
  df <- df[!is.na(df$dag) & df$dag >= Sys.Date(), ]
  # Flera föreställningar av samma konsert (t.ex. kl 15 och 19) blir en rad.
  grupper <- split(df, paste(df$titel, df$plats, sep = "\r"))
  rader <- purrr::map(grupper, function(g) {
    g <- g[order(g$dag), ]
    ny_rad(
      kategori = KONSERT,
      plats = g$plats[1],
      titel = g$titel[1],
      datum_text = sammanfatta_dagar(g$dag),
      start = min(g$dag),
      slut = max(g$dag),
      lank = paste0(SPELNING_BAS, "/konsert/", g$slug[1]),
      biljett = if (nrow(g) == 1) g$biljett[1] else NA_character_,
      status = if (all(g$lager %in% "soldout")) "Utsålt" else NA_character_
    )
  })
  dplyr::bind_rows(tom_tabell(), unname(rader))
}

KALLOR <- list(
  storateatern = hamta_storateatern,
  folkteatern = hamta_folkteatern,
  backa = hamta_backa,
  gotevent = hamta_gotevent,
  partille = hamta_partille,
  pubquiz = hamta_pubquiz,
  operan = hamta_operan,
  stadsteatern = hamta_stadsteatern,
  konserthuset = hamta_konserthuset,
  pustervik = hamta_pustervik,
  hagabion = hamta_hagabion,
  aftonstjarnan = hamta_aftonstjarnan,
  frolundabion = hamta_frolundabion,
  angeredsbio = hamta_angeredsbio,
  goteborgco = hamta_goteborgco, # dubbletter mot de egna källorna tas bort i uppdatera.R
  spelning = hamta_spelning, # lägst prioritet: dubbletter mot alla andra tas bort i uppdatera.R
  bioroy = hamta_bioroy
)

# Små biografer som har uppehåll mellan säsongerna. När de svarar utan fel men
# inte har några visningar är det inget fel: den gamla filen töms och sidan
# skriver att de saknar kommande visningar (namnen nedan) i stället för att varna.
TOMT_OK <- c(
  aftonstjarnan = "Bio Aftonstjärnan",
  frolundabion = "Frölundabion",
  angeredsbio = "Angereds Bio"
)
