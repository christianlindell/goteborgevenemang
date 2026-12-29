# Bygger den statiska sidan _site/index.html från evenemangstabellen.

# Attributen skrivs inom enkelfnuttar, så ' måste också kodas.
esc <- function(x) {
  gsub(
    "'",
    "&#39;",
    htmltools::htmlEscape(ifelse(is.na(x), "", x)),
    fixed = TRUE
  )
}

datumkolumn <- function(start, slut, datum_text) {
  # Kort, jämförbar datumruta till vänster; fulltexten visas under titeln.
  if (is.na(start) || start < Sys.Date()) {
    return("<span class='dag nu'>Nu</span>")
  }
  dag <- as.integer(format(start, "%d"))
  man <- KORT_MANAD[as.integer(format(start, "%m"))]
  sprintf("<span class='dag'>%d</span><span class='man'>%s</span>", dag, man)
}

rad_html <- function(r) {
  status <- if (!is.na(r$status) && nzchar(r$status)) {
    sprintf("<span class='status'>%s</span>", esc(r$status))
  } else {
    ""
  }
  sprintf(
    paste0(
      "<li class='ev' data-kat='%s' data-plats='%s' data-sok='%s'>",
      "<div class='datum'>%s</div>",
      "<div class='info'><a class='titel' href='%s' target='_blank' rel='noopener'>%s</a>",
      "<div class='meta'>%s · %s %s</div></div>",
      "<a class='boka' href='%s' target='_blank' rel='noopener'>%s</a></li>"
    ),
    esc(r$kategori),
    esc(r$plats_kort),
    esc(tolower(paste(r$titel, r$plats))),
    datumkolumn(r$start, r$slut, r$datum_text),
    esc(r$lank),
    esc(r$titel),
    esc(r$datum_text),
    esc(r$plats),
    status,
    esc(r$biljett),
    if (r$kategori == QUIZ) "Mer info" else "Biljetter"
  )
}

# `scener`: tabell scen/lat/lng för kartfliken (se R/karta.R).
# `utan_program`: namn på biografer som just nu saknar kommande visningar.
bygg_sida <- function(
  ev,
  varningar,
  fil,
  uppdaterad = Sys.time(),
  scener = las_scener(),
  utan_program = character()
) {
  ev$plats_kort <- sub("\\s*\\(.*$|,.*$", "", ev$plats)
  ev <- ev[order(ev$kategori, !is.na(ev$start), ev$start, ev$titel), ]
  kategorier <- c(TEATER, KONSERT, FILM, QUIZ)
  platser <- sort(unique(ev$plats_kort))

  sektioner <- vapply(
    kategorier,
    function(k) {
      del <- ev[ev$kategori == k, ]
      if (!nrow(del)) {
        return("")
      }
      rader <- vapply(seq_len(nrow(del)), function(i) rad_html(del[i, ]), "")
      # Filmstaden spärrar automatiska anrop (Cloudflare), så den får bara en länk.
      tips <- if (k == FILM) {
        paste0(
          "<p class='tips'>Filmstadens biografer finns inte med i listan. Se deras program på ",
          "<a href='https://www.filmstaden.se/goteborg/' target='_blank' rel='noopener'>filmstaden.se</a>.</p>",
          if (length(utan_program)) {
            lankar <- sprintf(
              "<a href='%s' target='_blank' rel='noopener'>%s</a>",
              KALLLANKAR[utan_program],
              esc(utan_program)
            )
            paste0(
              "<p class='tips'>Inga kommande visningar just nu: ",
              paste(lankar, collapse = ", "),
              ".</p>"
            )
          }
        )
      } else {
        ""
      }
      sprintf(
        "<section data-kat='%s'><h2>%s <span class='antal'>%d</span></h2>%s<ul>%s</ul></section>",
        esc(k),
        esc(k),
        nrow(del),
        tips,
        paste(rader, collapse = "\n")
      )
    },
    ""
  )

  varn <- if (length(varningar)) {
    sprintf(
      "<div class='varning'><strong>Kunde inte uppdateras i dag:</strong> %s. Visar senast hämtade uppgifter.</div>",
      esc(paste(varningar, collapse = ", "))
    )
  } else {
    ""
  }

  knappar <- paste0(
    "<button class='chip aktiv' data-filter='alla'>Alla</button>",
    paste(
      sprintf(
        "<button class='chip' data-filter='%s'>%s</button>",
        esc(kategorier),
        esc(kategorier)
      ),
      collapse = ""
    )
  )
  val <- paste0(
    "<option value=''>Alla scener</option>",
    paste(sprintf("<option>%s</option>", esc(platser)), collapse = "")
  )

  # Kartdata: en post per scen med position, dess huvudkategori och evenemang.
  sc <- scener[!is.na(scener$lat) & scener$scen %in% platser, ]
  kartposter <- lapply(seq_len(nrow(sc)), function(i) {
    d <- ev[ev$plats_kort == sc$scen[i], ]
    d <- d[order(is.na(d$start), d$start), ]
    huvud <- names(sort(table(d$kategori), decreasing = TRUE))[1]
    list(
      n = sc$scen[i],
      lat = sc$lat[i],
      lng = sc$lng[i],
      k = match(huvud, kategorier) - 1,
      ev = lapply(seq_len(nrow(d)), function(j) {
        list(
          t = d$titel[j],
          d = ifelse(is.na(d$datum_text[j]), "", d$datum_text[j]),
          l = d$lank[j]
        )
      })
    )
  })
  utan_position <- setdiff(platser, sc$scen)
  kartjson <- gsub(
    "</",
    "<\\/",
    jsonlite::toJSON(
      list(kat = kategorier, scener = kartposter, utan = length(utan_position)),
      auto_unbox = TRUE,
      digits = 6
    ),
    fixed = TRUE
  )

  tid <- format(uppdaterad, "%Y-%m-%d %H:%M", tz = "Europe/Stockholm")
  html <- paste0(
    "<!doctype html><html lang='sv'><head><meta charset='utf-8'>",
    "<meta name='viewport' content='width=device-width, initial-scale=1'>",
    # Sidan är privat: be sökmotorer och AI-sökrobotar att varken indexera,
    # följa länkar, spara kopior eller visa utdrag. robots.txt fungerar inte
    # här, eftersom GitHub Pages-projekt ligger i en undermapp.
    "<meta name='robots' content='noindex, nofollow, noarchive, nosnippet, noimageindex, noai, noimageai'>",
    "<title>På scen i Göteborg</title>",
    "<link rel='stylesheet' href='https://unpkg.com/leaflet@1.9.4/dist/leaflet.css' ",
    "integrity='sha256-p4NxAoJBhIIN+hmNHrzRCf9tD/miZyoHS5obTRR9BMY=' crossorigin=''>",
    "<style>",
    CSS,
    "</style></head><body>",
    "<header><h1>På scen i Göteborg</h1>",
    "<p class='ingress'>Teater, konserter, film och pubquiz – med länkar till biljettbokningen. ",
    "Uppdateras automatiskt varje natt. Senast: ",
    tid,
    ".</p></header>",
    varn,
    "<nav class='flikar'><button class='flik aktiv' data-flik='lista'>Lista</button>",
    "<button class='flik' data-flik='karta'>Karta</button></nav>",
    "<div id='listvy'>",
    "<div class='filter'>",
    knappar,
    "<select id='plats'>",
    val,
    "</select>",
    "<input id='sok' type='search' placeholder='Sök titel eller scen'></div>",
    "<main>",
    paste(sektioner, collapse = "\n"),
    "<p id='tomt' hidden>Inga träffar.</p></main>",
    "</div>",
    "<div id='kartvy' hidden><aside class='scenval'>",
    "<div class='valknappar'><button class='chip' id='valj-alla'>Alla</button>",
    "<button class='chip' id='valj-inga'>Inga</button></div>",
    "<div id='scenlista'></div><p class='tips' id='utan'></p></aside>",
    "<div id='karta'></div></div>",
    "<footer>Källor: ",
    paste(
      sprintf("<a href='%s'>%s</a>", KALLLANKAR, names(KALLLANKAR)),
      collapse = " · "
    ),
    ". Datum och biljettläge kan ändras – kontrollera alltid på arrangörens sida. ",
    "Karta: © <a href='https://www.openstreetmap.org/copyright'>OpenStreetMap</a>, ",
    "kartbilder från <a href='https://www.openstreetmap.fr/'>OpenStreetMap France</a>.</footer>",
    "<script src='https://unpkg.com/leaflet@1.9.4/dist/leaflet.js' ",
    "integrity='sha256-20nQCchB9co0qIjJZRGuk2/Z9VM+kNiyxNV1lvTlZBo=' crossorigin=''></script>",
    "<script>const KARTA=",
    kartjson,
    ";",
    JS,
    KARTJS,
    "</script></body></html>"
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
  `Övriga konserter (Göteborg & Co)` = "https://www.goteborg.com/evenemang",
  `Övriga konserter (spelning.se)` = "https://www.spelning.se/goteborg",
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
.flikar{max-width:860px;margin:0 auto 10px;padding:0 20px;display:flex;gap:4px;border-bottom:1px solid var(--line)}
.flik{border:0;background:none;color:var(--mut);font:inherit;font-weight:600;padding:8px 14px;cursor:pointer;border-bottom:2px solid transparent;margin-bottom:-1px}
.flik.aktiv{color:var(--fg);border-bottom-color:var(--acc)}
#kartvy{max-width:1200px;margin:0 auto;padding:0 20px;display:grid;grid-template-columns:270px 1fr;gap:16px}
#karta{height:calc(100vh - 200px);min-height:420px;border-radius:10px;border:1px solid var(--line)}
.scenval{max-height:calc(100vh - 200px);overflow:auto;font-size:.9rem;padding-right:4px}
.valknappar{display:flex;gap:6px;margin-bottom:10px}
.scenval fieldset{border:0;padding:0;margin:0 0 12px}.scenval legend{font-weight:650;padding:0;margin-bottom:4px}
.scenval label{display:flex;gap:7px;align-items:center;padding:2px 0;cursor:pointer}
.scenval input{flex:none;min-width:0;margin:0;padding:0;width:auto}
.scenval .n{color:var(--mut);margin-left:auto;font-variant-numeric:tabular-nums}
.prick{width:10px;height:10px;border-radius:50%;flex:none}
.leaflet-popup-content-wrapper,.leaflet-popup-tip{background:var(--card);color:var(--fg)}
.leaflet-popup-content{font:14px/1.4 system-ui,-apple-system,'Segoe UI',sans-serif;max-height:300px;overflow:auto}
.leaflet-popup-content ul{margin:6px 0 0;padding-left:16px}.leaflet-popup-content li{margin:2px 0}
.leaflet-popup-content a{color:var(--acc)}.leaflet-popup-content .d{color:var(--mut)}
.till-listan{margin-top:8px;border:0;background:none;color:var(--acc);font:inherit;font-weight:600;padding:0;cursor:pointer}
@media (max-width:720px){#kartvy{grid-template-columns:1fr}#karta{height:65vh;order:-1}.scenval{max-height:none}}
"

JS <- "
const st={kat:'alla',plats:'',sok:''};
function uppdatera(){let n=0;document.querySelectorAll('section').forEach(s=>{let m=0;
s.querySelectorAll('.ev').forEach(e=>{const ok=(st.kat==='alla'||e.dataset.kat===st.kat)&&(!st.plats||e.dataset.plats===st.plats)&&(!st.sok||e.dataset.sok.includes(st.sok));
e.hidden=!ok;if(ok)m++});s.hidden=m===0;s.querySelector('.antal').textContent=m;n+=m});document.getElementById('tomt').hidden=n>0}
document.querySelectorAll('.filter .chip').forEach(b=>b.onclick=()=>{document.querySelectorAll('.filter .chip').forEach(x=>x.classList.remove('aktiv'));b.classList.add('aktiv');st.kat=b.dataset.filter;uppdatera()});
document.getElementById('plats').onchange=e=>{st.plats=e.target.value;uppdatera()};
document.getElementById('sok').oninput=e=>{st.sok=e.target.value.trim().toLowerCase();uppdatera()};
"

# Kartfliken. KARTA (inbäddad JSON) har kat, scener [{n, lat, lng, k, ev:[{t, d, l}]}]
# och utan (antal scener utan position). Bortvalda scener sparas i localStorage.
KARTJS <- r"---(
const FARG=['#9b2c2c','#2b6cb0','#2f855a','#b7791f'];
const h=s=>String(s).replace(/[&<>"']/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
let karta=null;const mark=[];
// Det som sparas är de bortvalda scenerna, så att nya scener syns automatiskt.
let dolda=[];try{const v=JSON.parse(localStorage.getItem('doldaScener'));if(Array.isArray(v))dolda=v}catch(e){}
const valda=new Set(KARTA.scener.map(s=>s.n).filter(n=>!dolda.includes(n)));
function spara(){try{localStorage.setItem('doldaScener',JSON.stringify(KARTA.scener.map(s=>s.n).filter(n=>!valda.has(n))))}catch(e){}}
function popup(s,i){const fl=s.ev.slice(0,8).map(e=>`<li><a href='${h(e.l)}' target='_blank' rel='noopener'>${h(e.t)}</a> <span class='d'>${h(e.d)}</span></li>`).join('');
const mer=s.ev.length>8?`<li class='d'>… och ${s.ev.length-8} till</li>`:'';
return `<strong>${h(s.n)}</strong> <span class='d'>(${s.ev.length})</span><ul>${fl}${mer}</ul><button class='till-listan' data-i='${i}'>Visa i listan</button>`}
function visaFlik(f){document.querySelectorAll('.flik').forEach(b=>b.classList.toggle('aktiv',b.dataset.flik===f));
document.getElementById('listvy').hidden=f!=='lista';document.getElementById('kartvy').hidden=f!=='karta';
history.replaceState(null,'',f==='karta'?'#karta':location.pathname+location.search);
if(f==='karta'){startaKarta();if(karta)karta.invalidateSize()}}
function bygglista(){const el=document.getElementById('scenlista');
el.innerHTML=KARTA.kat.map((k,ki)=>{const sc=KARTA.scener.map((s,i)=>[s,i]).filter(([s])=>s.k===ki).sort((a,b)=>a[0].n.localeCompare(b[0].n,'sv'));
if(!sc.length)return'';
return `<fieldset><legend><label><input type='checkbox' data-grupp='${ki}'><span class='prick' style='background:${FARG[ki]}'></span>${h(k)}</label></legend>`+
sc.map(([s,i])=>`<label><input type='checkbox' data-i='${i}'>${h(s.n)}<span class='n'>${s.ev.length}</span></label>`).join('')+'</fieldset>'}).join('');
el.onchange=e=>{const t=e.target;if(t.dataset.grupp!==undefined){KARTA.scener.forEach(s=>{if(s.k==t.dataset.grupp){t.checked?valda.add(s.n):valda.delete(s.n)}})}
else{const s=KARTA.scener[t.dataset.i];t.checked?valda.add(s.n):valda.delete(s.n)}rita()};
const u=KARTA.utan;document.getElementById('utan').textContent=u?`${u} ${u===1?'scen saknar':'scener saknar'} position och visas inte på kartan.`:''}
function rita(){KARTA.scener.forEach((s,i)=>{const p=valda.has(s.n);if(karta&&mark[i]){p?mark[i].addTo(karta):mark[i].remove()}
const c=document.querySelector(`#scenlista input[data-i='${i}']`);if(c)c.checked=p});
document.querySelectorAll('#scenlista input[data-grupp]').forEach(g=>{const sc=KARTA.scener.filter(s=>s.k==g.dataset.grupp);const n=sc.filter(s=>valda.has(s.n)).length;
g.checked=n===sc.length;g.indeterminate=n>0&&n<sc.length});spara()}
function startaKarta(){if(karta)return;
if(!window.L){document.getElementById('karta').innerHTML=`<p class='tips' style='padding:20px'>Kartan kunde inte laddas.</p>`;return}
karta=L.map('karta').setView([57.70,11.97],12);
L.tileLayer('https://{s}.tile.openstreetmap.fr/osmfr/{z}/{x}/{y}.png',{maxZoom:18,subdomains:'abc',attribution:'&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a>, kartbilder från <a href="https://www.openstreetmap.fr/">OSM France</a>'}).addTo(karta);
KARTA.scener.forEach((s,i)=>{mark[i]=L.circleMarker([s.lat,s.lng],{radius:8,color:'#fff',weight:2,fillColor:FARG[s.k],fillOpacity:.9}).bindPopup(popup(s,i),{maxWidth:320}).bindTooltip(s.n)});
rita();const syns=mark.filter((m,i)=>valda.has(KARTA.scener[i].n));
if(syns.length)karta.fitBounds(L.featureGroup(syns).getBounds(),{padding:[30,30],maxZoom:14})}
document.querySelectorAll('.flik').forEach(b=>b.onclick=()=>visaFlik(b.dataset.flik));
document.getElementById('valj-alla').onclick=()=>{KARTA.scener.forEach(s=>valda.add(s.n));rita()};
document.getElementById('valj-inga').onclick=()=>{valda.clear();rita()};
document.getElementById('karta').addEventListener('click',e=>{const b=e.target.closest('.till-listan');if(!b)return;
const s=KARTA.scener[b.dataset.i];const sel=document.getElementById('plats');sel.value=s.n;st.plats=s.n;uppdatera();visaFlik('lista');window.scrollTo(0,0)});
bygglista();rita();if(location.hash==='#karta')visaFlik('karta');
)---"
