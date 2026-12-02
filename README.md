# På scen i Göteborg

En automatiskt uppdaterad lista över teater, konserter, film och pubquiz i Göteborg, med länkar till biljettbokningen. GitHub Actions kör R-skriptet varje natt och publicerar resultatet på GitHub Pages.

## Källor

| Källa | Fil/funktion | Hur den läses |
|---|---|---|
| GöteborgsOperan | `hamta_operan()` | Föreställningskorten på /forestallningar/ |
| Göteborgs Stadsteater | `hamta_stadsteatern()` | /pa-scen/ – bara premiärdatum (speldatum laddas med JavaScript) |
| Stora Teatern | `hamta_storateatern()` | WordPress `/wp-json/wp/v2/event` (100 senaste) + JSON-LD på varje evenemangssida; sidorna sparas i `data/storateatern_detaljer.csv` och hämtas bara om när de ändrats. Programsidans JSON-LD kompletterar de närmaste veckorna |
| Backa Teater | `hamta_backa()` | Bildspelet på /backa-teater/ med tabellen "Kommande" |
| Folkteatern | `hamta_folkteatern()` | Next.js-data (`self.__next_f.push`) med `EventRecord`-objekt; kategori Övrigt hoppas över |
| Got Event (Scandinavium, Ullevi m.fl.) | `hamta_gotevent()` | POST `/api/v2/event/GetEventsTeasers`; sport sorteras bort med reglerna `GOT_SPORT`/`GOT_SPORTARENOR` |
| Partille Arena | `hamta_partille()` | JSON från `/_api/eventlistpage/getdata`; mässor och tävlingar hoppas över |
| Konserthuset (GSO) | `hamta_konserthuset()` | /program/konserter/, bläddrar med "Nästa sida" |
| Pustervik | `hamta_pustervik()` | /kalender, månadsblock; quiz hamnar under Pubquiz |
| Hagabion | `hamta_hagabion()` | bio.se:s API (POST `/api/cinemas/films`) med alla bokningsbara visningar; premiärer utan visningar från filmkorten på hagabion.se när den svarar (Cloudflare stoppar ofta GitHub Actions) |
| Bio Aftonstjärnan, Frölundabion, Angereds Bio | `hamta_aftonstjarnan()`, `hamta_frolundabion()`, `hamta_angeredsbio()` | Samma bio.se-API via `hamta_bio_se(id, slug, plats)`; id och slug finns i `https://bio.se/api/cinemas` |
| Bio Roy | `hamta_bioroy()` | JSON i `__NEXT_DATA__` med alla visningar |
| Pubquiz | `hamta_pubquiz()` | Göteborg & Co:s guide "Quizkvällar i Göteborg"; nästa datum räknas fram från veckodagen |

Saknas: Filmstaden. Webbplatsen skyddas av Cloudflares bot-kontroll och svarar 403 på automatiska anrop, så den hämtas inte.

Got Event, Partille Arena och Folkteatern läses via de interna gränssnitt som deras egna webbsidor använder. De är inte dokumenterade och kan ändras utan förvarning.

## Köra lokalt

```powershell
Rscript uppdatera.R
```

Resultatet hamnar i `_site/index.html` och rådata i `data/`.

## Om en källa slutar fungera

Om en källa ger fel eller noll rader använder skriptet den senast sparade filen `data/<källa>.csv` och sidan visar en varning högst upp. Rätta då motsvarande funktion i `R/kallor.R` – oftast har webbplatsen bytt CSS-klasser.

## Lägga till en källa

1. Skriv en funktion i `R/kallor.R` som returnerar samma kolumner som `tom_tabell()` i `R/hjalp.R`.
2. Lägg till den i listan `KALLOR` längst ned i samma fil.
3. Lägg till en länk i `KALLLANKAR` i `R/bygg_sida.R`.

## Publicering

GitHub Pages ska vara inställt på **Source: GitHub Actions** (Settings → Pages). Workflowet `.github/workflows/uppdatera.yml` körs varje natt, vid push till `main` och för hand via fliken Actions.
