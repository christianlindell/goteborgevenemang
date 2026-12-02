# Bygger den statiska sidan _site/index.html från evenemangstabellen.

# Attributen skrivs inom enkelfnuttar, så ' måste också kodas.
esc <- function(x) gsub("'", "&#39;", htmltools::htmlEscape(ifelse(is.na(x), "", x)), fixed = TRUE)

datumkolumn <- function(start, slut, datum_text) {
  # Kort, jämförbar datumruta till vänster; fulltexten visas under titeln.
  if (is.na(start) || start < Sys.Date()) return("<span class='dag nu'>Nu</span>")
  dag <- as.integer(format(start, "%d"))
  man <- KORT_MANAD[as.integer(format(start, "%m"))]
  sprintf("<span class='dag'>%d</span><span class='man'>%s</span>", dag, man)
}

rad_html <- function(r) {
  status <- if (!is.na(r$status) && nzchar(r$status))
    sprintf("<span class='status'>%s</span>", esc(r$status)) else ""
  sprintf(
    paste0(
      "<li class='ev' data-kat='%s' data-plats='%s' data-sok='%s'>",
      "<div class='datum'>%s</div>",
      "<div class='info'><a class='titel' href='%s' target='_blank' rel='noopener'>%s</a>",
      "<div class='meta'>%s · %s %s</div></div>",
      "<a class='boka' href='%s' target='_blank' rel='noopener'>%s</a></li>"
    ),
    esc(r$kategori), esc(r$plats_kort), esc(tolower(paste(r$titel, r$plats))),
    datumkolumn(r$start, r$slut, r$datum_text),
    esc(r$lank), esc(r$titel), esc(r$datum_text), esc(r$plats), status, esc(r$lank),
    if (r$kategori == QUIZ) "Mer info" else "Biljetter"
  )
}

bygg_sida <- function(ev, varningar, fil, uppdaterad = Sys.time()) {
  ev$plats_kort <- sub("\\s*\\(.*$|,.*$", "", ev$plats)
  ev <- ev[order(ev$kategori, !is.na(ev$start), ev$start, ev$titel), ]
  kategorier <- c(TEATER, KONSERT, FILM, QUIZ)
  platser <- sort(unique(ev$plats_kort))

  sektioner <- vapply(kategorier, function(k) {
    del <- ev[ev$kategori == k, ]
    if (!nrow(del)) return("")
    rader <- vapply(seq_len(nrow(del)), function(i) rad_html(del[i, ]), "")
    # Filmstaden spärrar automatiska anrop (Cloudflare), så den får bara en länk.
    tips <- if (k == FILM) paste0(
      "<p class='tips'>Filmstadens biografer finns inte med i listan. Se deras program på ",
      "<a href='https://www.filmstaden.se/goteborg/' target='_blank' rel='noopener'>filmstaden.se</a>.</p>"
    ) else ""
    sprintf("<section data-kat='%s'><h2>%s <span class='antal'>%d</span></h2>%s<ul>%s</ul></section>",
            esc(k), esc(k), nrow(del), tips, paste(rader, collapse = "\n"))
  }, "")

  varn <- if (length(varningar)) sprintf(
    "<div class='varning'><strong>Kunde inte uppdateras i dag:</strong> %s. Visar senast hämtade uppgifter.</div>",
    esc(paste(varningar, collapse = ", "))) else ""

  knappar <- paste0(
    "<button class='chip aktiv' data-filter='alla'>Alla</button>",
    paste(sprintf("<button class='chip' data-filter='%s'>%s</button>", esc(kategorier), esc(kategorier)), collapse = "")
  )
  val <- paste0("<option value=''>Alla scener</option>",
                paste(sprintf("<option>%s</option>", esc(platser)), collapse = ""))

  tid <- format(uppdaterad, "%Y-%m-%d %H:%M", tz = "Europe/Stockholm")
  html <- paste0(
    "<!doctype html><html lang='sv'><head><meta charset='utf-8'>",
    "<meta name='viewport' content='width=device-width, initial-scale=1'>",
    # Sidan är privat: be sökmotorer och AI-sökrobotar att varken indexera,
    # följa länkar, spara kopior eller visa utdrag. robots.txt fungerar inte
    # här, eftersom GitHub Pages-projekt ligger i en undermapp.
    "<meta name='robots' content='noindex, nofollow, noarchive, nosnippet, noimageindex, noai, noimageai'>",
    "<title>På scen i Göteborg</title><style>", CSS, "</style></head><body>",
    "<header><h1>På scen i Göteborg</h1>",
    "<p class='ingress'>Teater, konserter, film och pubquiz – med länkar till biljettbokningen. ",
    "Uppdateras automatiskt varje natt. Senast: ", tid, ".</p></header>",
    varn,
    "<div class='filter'>", knappar,
    "<select id='plats'>", val, "</select>",
    "<input id='sok' type='search' placeholder='Sök titel eller scen'></div>",
    "<main>", paste(sektioner, collapse = "\n"), "<p id='tomt' hidden>Inga träffar.</p></main>",
    "<footer>Källor: ", paste(sprintf("<a href='%s'>%s</a>", KALLLANKAR, names(KALLLANKAR)), collapse = " · "),
    ". Datum och biljettläge kan ändras – kontrollera alltid på arrangörens sida.</footer>",
    "<script>", JS, "</script></body></html>"
  )
  dir.create(dirname(fil), showWarnings = FALSE, recursive = TRUE)
  writeLines(html, fil, useBytes = TRUE)
  invisible(fil)
}

KALLLANKAR <- c(
  GöteborgsOperan = "https://www.opera.se/forestallningar/",
  Stadsteatern = "https://stadsteatern.goteborg.se/pa-scen/",
  `Backa Teater` = "https://stadsteatern.goteborg.se/backa-teater/",
  `Stora Teatern` = "https://storateatern.se/sv/program/",
  Folkteatern = "https://www.folkteatern.se/events",
  `Got Event (Scandinavium, Ullevi)` = "https://gotevent.se/evenemang/",
  `Partille Arena` = "https://www.partillearena.se/event/",
  Konserthuset = "https://www.gso.se/program/konserter/",
  Pustervik = "https://www.pustervik.nu/kalender",
  Hagabion = "https://hagabion.se/",
  `Bio Aftonstjärnan` = "https://bioaftonstjarnan.se/",
  Frölundabion = "https://www.frolundabion.nu/",
  `Angereds Bio` = "https://angeredsbio.se/",
  `Bio Roy` = "https://www.bioroy.se/",
  `Quizguiden (Göteborg & Co)` = "https://www.goteborg.com/guider/quizkvallar-i-goteborg"
)

CSS <- "
:root{--bg:#f7f5f0;--fg:#1d1b18;--mut:#6b655c;--line:#e3ded4;--acc:#9b2c2c;--card:#fff}
@media (prefers-color-scheme:dark){:root{--bg:#161513;--fg:#ece8e1;--mut:#a39d93;--line:#2e2b27;--acc:#e07a6e;--card:#1e1c1a}}
*{box-sizing:border-box}[hidden]{display:none!important}body{margin:0;background:var(--bg);color:var(--fg);font:16px/1.45 system-ui,-apple-system,'Segoe UI',sans-serif}
header,main,.filter,footer,.varning{max-width:860px;margin:0 auto;padding:0 20px}
header{padding-top:40px}h1{font-size:2rem;margin:0 0 6px;letter-spacing:-.01em}
.ingress{color:var(--mut);margin:0 0 20px}
.filter{display:flex;flex-wrap:wrap;gap:8px;align-items:center;position:sticky;top:0;background:var(--bg);padding-top:10px;padding-bottom:10px;z-index:2;border-bottom:1px solid var(--line)}
.chip{border:1px solid var(--line);background:var(--card);color:var(--fg);border-radius:999px;padding:6px 14px;font:inherit;font-size:.9rem;cursor:pointer}
.chip.aktiv{background:var(--fg);color:var(--bg);border-color:var(--fg)}
select,input{font:inherit;font-size:.9rem;padding:6px 10px;border:1px solid var(--line);border-radius:8px;background:var(--card);color:var(--fg)}
input{flex:1;min-width:160px}
h2{font-size:1.15rem;margin:28px 0 8px}.antal{color:var(--mut);font-weight:400;font-size:.9rem}
ul{list-style:none;margin:0;padding:0}
.ev{display:grid;grid-template-columns:52px 1fr auto;gap:14px;align-items:center;padding:12px 0;border-bottom:1px solid var(--line)}
.datum{text-align:center;line-height:1.1}.dag{display:block;font-size:1.35rem;font-weight:650;font-variant-numeric:tabular-nums}.dag.nu{font-size:1rem;color:var(--acc)}.man{font-size:.75rem;text-transform:uppercase;color:var(--mut);letter-spacing:.05em}
.titel{color:var(--fg);text-decoration:none;font-weight:600}.titel:hover{text-decoration:underline}
.meta{color:var(--mut);font-size:.88rem;margin-top:2px}
.tips{color:var(--mut);font-size:.88rem;margin:0 0 6px}.tips a{color:var(--acc)}
.status{display:inline-block;margin-left:6px;font-size:.75rem;padding:1px 7px;border-radius:4px;background:var(--line);color:var(--fg)}
.boka{color:var(--acc);font-weight:600;font-size:.9rem;text-decoration:none;white-space:nowrap}.boka:hover{text-decoration:underline}
.varning{margin-top:4px;margin-bottom:12px;padding:10px 14px;border-left:3px solid var(--acc);background:var(--card);font-size:.9rem}
footer{color:var(--mut);font-size:.85rem;padding-top:30px;padding-bottom:40px}footer a{color:inherit}
@media (max-width:520px){.ev{grid-template-columns:44px 1fr}.boka{grid-column:2}}
"

JS <- "
const st={kat:'alla',plats:'',sok:''};
function uppdatera(){let n=0;document.querySelectorAll('section').forEach(s=>{let m=0;
s.querySelectorAll('.ev').forEach(e=>{const ok=(st.kat==='alla'||e.dataset.kat===st.kat)&&(!st.plats||e.dataset.plats===st.plats)&&(!st.sok||e.dataset.sok.includes(st.sok));
e.hidden=!ok;if(ok)m++});s.hidden=m===0;s.querySelector('.antal').textContent=m;n+=m});document.getElementById('tomt').hidden=n>0}
document.querySelectorAll('.chip').forEach(b=>b.onclick=()=>{document.querySelectorAll('.chip').forEach(x=>x.classList.remove('aktiv'));b.classList.add('aktiv');st.kat=b.dataset.filter;uppdatera()});
document.getElementById('plats').onchange=e=>{st.plats=e.target.value;uppdatera()};
document.getElementById('sok').oninput=e=>{st.sok=e.target.value.trim().toLowerCase();uppdatera()};
"
