# På scen i Göteborg

En automatiskt uppdaterad lista över teater, konserter, film och pubquiz i Göteborg, med länkar till biljettbokningen. GitHub Actions kör R-skriptet varje natt och publicerar resultatet på GitHub Pages.

## Källor

| Källa | Fil/funktion | Hur den läses |
|---|---|---|
| GöteborgsOperan | `hamta_operan()` | Föreställningskorten på /forestallningar/ |
| Göteborgs Stadsteater | `hamta_stadsteatern()` | /pa-scen/ ger föreställningarna och premiärdatum. Spelperioden (första och sista speldag) hämtas från Göteborg & Co:s kalender-API med `hamta_gbg_period()`. Biljettsystemets /buyingflow/ och /api/ är spärrade i robots.txt och används inte |
| Stora Teatern | `hamta_storateatern()` | WordPress `/wp-json/wp/v2/event` (100 senaste) + JSON-LD på varje evenemangssida; sidorna sparas i `data/storateatern_detaljer.csv` och hämtas bara om när de ändrats. Programsidans JSON-LD kompletterar de närmaste veckorna |
| Backa Teater | `hamta_backa()` | Bildspelet på /backa-teater/ med tabellen "Kommande" (bara de närmaste speldagarna); hela spelperioden från Göteborg & Co med `hamta_gbg_period()` när produktionen finns där |
| Folkteatern | `hamta_folkteatern()` | Next.js-data (`self.__next_f.push`) med `EventRecord`-objekt; kategori Övrigt hoppas över |
| Got Event (Scandinavium, Ullevi m.fl.) | `hamta_gotevent()` | POST `/api/v2/event/GetEventsTeasers`; sport sorteras bort med reglerna `GOT_SPORT`/`GOT_SPORTARENOR` |
| Partille Arena | `hamta_partille()` | JSON från `/_api/eventlistpage/getdata`; mässor och tävlingar hoppas över |
| Konserthuset (GSO) | `hamta_konserthuset()` | /program/konserter/, bläddrar med "Nästa sida" |
| Pustervik | `hamta_pustervik()` | /kalender, månadsblock; quiz hamnar under Pubquiz |
| Hagabion | `hamta_hagabion()` | bio.se:s API (POST `/api/cinemas/films`) med alla bokningsbara visningar; premiärer utan visningar från filmkorten på hagabion.se när den svarar (Cloudflare stoppar ofta GitHub Actions) |
| Bio Aftonstjärnan, Frölundabion, Angereds Bio | `hamta_aftonstjarnan()`, `hamta_frolundabion()`, `hamta_angeredsbio()` | Samma bio.se-API via `hamta_bio_se(id, slug, plats)`; id och slug finns i `https://bio.se/api/cinemas` |
| Bio Roy | `hamta_bioroy()` | JSON i `__NEXT_DATA__` med alla visningar |
| Övriga konserter (Göteborg & Co) | `hamta_goteborgco()` | Öppna `api.goteborg.com/v1/events?lang=sv` (hela kalendern i ett svar, hämtas en gång per körning med `gbg_evenemang()`). Bara kategorin konserter och bara scener som inte har en egen källa (`GBG_EGNA_SCENER`); kvarvarande dubbletter (samma titel och startdatum) tas bort i `uppdatera.R`. Kalendern anger första och sista dag, inte varje tillfälle |
| Övriga konserter (spelning.se) | `hamta_spelning()` | Listan `/goteborg?sida=N` (50 per sida) med datan inbäddad som SvelteKit-objekt i sidan. Täcker kyrkor, klubbar och små scener som saknas hos Göteborg & Co. Scener med egen källa (`GBG_EGNA_SCENER`) hoppas över. Lägst prioritet: i `uppdatera.R` tas rader bort som har samma titel och startdatum som en annan källa, eller samma scen och startdatum och minst ett gemensamt titelord |
| Pubquiz | `hamta_pubquiz()` | Göteborg & Co:s guide "Quizkvällar i Göteborg"; nästa datum räknas fram från veckodagen |

Saknas: Filmstaden. Webbplatsen skyddas av Cloudflares bot-kontroll och svarar 403 på automatiska anrop, så den hämtas inte.

Got Event, Partille Arena och Folkteatern läses via de interna gränssnitt som deras egna webbsidor använder. De är inte dokumenterade och kan ändras utan förvarning.

## Köra lokalt

```powershell
Rscript uppdatera.R
```

Resultatet hamnar i `_site/index.html` och rådata i `data/`.

## Kartan

Fliken **Karta** visar scenerna på en OpenStreetMap-karta (Leaflet från unpkg). I panelen till vänster väljer man vilka scener som visas; bortvalda scener sparas i webbläsaren (localStorage). Klick på en scen visar de närmaste evenemangen och en knapp som öppnar listan filtrerad på scenen.

Positionerna finns i `data/scener.csv` (scen, lat, lng, källa) och hanteras av `R/karta.R`. En ny scen slås upp en gång: först i Göteborg & Co:s kalender, sedan på scenens sida på spelning.se (koordinater i JSON-LD; positioner utanför Göteborgsområdet avvisas), annars adressen i `plats` via OpenStreetMaps Nominatim. Scener som inte går att placera sparas med tom position och visas inte på kartan; rätta dem för hand i CSV-filen.

## Om en källa slutar fungera

Om en källa ger fel eller noll rader använder skriptet den senast sparade filen `data/<källa>.csv` och sidan visar en varning högst upp. Rätta då motsvarande funktion i `R/kallor.R` – oftast har webbplatsen bytt CSS-klasser.

Biograferna i `TOMT_OK` (Bio Aftonstjärnan, Frölundabion och Angereds Bio) har uppehåll mellan säsongerna. Svarar bio.se utan fel men med noll visningar töms deras fil, och under Film står det att de saknar kommande visningar. Nya filmer kommer med automatiskt när de går att boka på bio.se.

## Lägga till en källa

1. Skriv en funktion i `R/kallor.R` som returnerar samma kolumner som `tom_tabell()` i `R/hjalp.R`. `lank` ska gå till beskrivningen av evenemanget (titeln på sidan) och `biljett` till bokningen (länken "Biljetter"). Utan `biljett` används `lank` för båda.
2. Lägg till den i listan `KALLOR` längst ned i samma fil.
3. Lägg till en länk i `KALLLANKAR` i `R/bygg_sida.R`.

## Publicering

GitHub Pages ska vara inställt på **Source: GitHub Actions** (Settings → Pages). Workflowet `.github/workflows/uppdatera.yml` körs varje natt, vid push till `main` och för hand via fliken Actions.
