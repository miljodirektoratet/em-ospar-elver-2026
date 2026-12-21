# OSPAR-elveforsopling-2026

- **Norsk tittel**: OSPAR – overvåking av forsøpling langs norske elver 2026
- **Prosjekteier**: Miljødirektoratet
- **Oppdragstaker**: SALT Lofoten AS
- **Leveringsdato**: 30.11.2026

## Kort beskrivelse

**English:** This repository documents the monitoring sites, the data collection and the complete dataset from the project "Startup of OSPAR litter monitoring of Norwegian rivers". The data allow each monitoring segment to be evaluated against the predefined selection criteria, documenting how each segment meets them. Metadata on environmental conditions and litter observations from May and October 2026 are included for each segment, so that the figures and tables in the report can be reproduced.

**Norsk:** Repoet dokumenterer lokalitetene, datainnsamlingen og det komplette datasettet fra prosjektet «Oppstart av OSPAR – overvåking av forsøpling langs norske elver» (2026). Dataene gjør det mulig å evaluere overvåkingssegmentene opp mot de forhåndsdefinerte utvalgskriteriene, med dokumentasjon av hvordan hvert segment oppfyller dem. Metadata om miljøforhold og forsøplingsdata fra registreringene i mai og oktober 2026 er inkludert for hvert segment, slik at figurer og tabeller i rapporten kan gjenskapes.

## 1. Bidragsytere / Kontakt

- **Navn**: Marte Haave, Vilde Sørnes Solbakken, Marthe Larsen Haarr
- **Organisasjon**: SALT Lofoten AS
- **E-post**: vilde@salt.nu, marthe@salt.nu, marte.haave@salt.nu
- **Eksterne samarbeidspartnere**: Gaute Velle, NORCE Research AS (gvel@norceresearch.no)

## 2. Formål / Bakgrunn

- **Overvåkingsprogrammet**: Prosjektet etablerer overvåking av forsøpling langs norske elver, basert på OSPARs foreløpige metodikk for overvåking av elveforsøpling. Målet er et systematisk og langsiktig datagrunnlag for å følge utviklingen i elveforsøpling over tid og sammenligne resultater mellom elver, overvåkingssegmenter og OSPAR-land.
- **Metoder**: Metodikken bygger videre på pilotprosjektet fra 2025 og rapporten *Adapting a Riverine Litter Indicator for OSPAR Monitoring: A Framework for Norwegian Conditions* (M-3080|2025).
- **Referanser**: Miljødirektoratet. *Adapting a Riverine Litter Indicator for OSPAR Monitoring: A Framework for Norwegian Conditions* (M-3080|2025). [Lenke](https://www.miljodirektoratet.no/publikasjoner/2026/februar-2026/adapting-a-riverine-litter-indicator-for-ospar-monitoring-a-framework-for-norwegian-conditions/)

## 3. Forutsetninger / Dependencies

### Programvare

- RStudio (valgfritt, skriptet kan også kjøres med Rscript)
- Internettilgang ved kjøring, for å installere pakker og hente bakgrunnskart fra Kartverket

### KI-verktøy

- Claude (Anthropic), Claude Opus 5.5
- Claude er brukt til å rydde i og skrive om R-skriptet (filstier, pakkehåndtering med renv og fjerning av unødvendige avhengigheter), til feilsøking og til å skrive README-filen. Analysene og figurene er ikke endret, og alle resultater er kontrollert ved å kjøre skriptet lokalt. Det er ikke brukt instruksjonsfiler (f.eks. CLAUDE.md).

### Programmeringsspråk

- R 4.4.3 (versjonen analysene er kjørt med, se også `renv.lock`)

### Definisjon av analysemiljø

Alle pakker og versjoner er låst i `renv.lock` i rotmappen. Skriptet installerer de låste versjonene automatisk med `renv::restore()` når det kjøres.

R-pakker som brukes: ggplot2, dplyr, tidyr, readr, stringr, forcats, tibble, sf, ggspatial, ggrepel, ggforce, patchwork og ggh4x. I tillegg trenger ggspatial rosm, prettymapr og raster for å hente bakgrunnskart fra Kartverket.

Pakken sf krever systembibliotekene GDAL, PROJ og GEOS. På Windows og macOS følger disse med når sf installeres fra CRAN. På Linux må de installeres separat.

## 4. Struktur

Repoet følger en standard mappestruktur:

- `/src` – R-skriptet `OSPAR_i_elver_figurer.R`
- `/data` – rådata fra søppelregistreringene
- `/docs` – rapport
- `/outputs/figurer` – figurer
- `/outputs/tabeller` – tabeller
- `renv.lock` – låste pakkeversjoner

Mappen `kartcache/` opprettes i rotmappen ved kjøring og lagrer kartflisene fra Kartverket lokalt. Den spores ikke av Git.

## 5. Input / Output

- **Input**:
  - `data/data_ospar_elver_2026.csv` – semikolonseparert fil med søppelregistreringer per elvesegment fra innsamlingsrundene i mai og oktober 2026.
  - **Bakgrunnskart fra Kartverket**: Oppsummeringsfiguren bruker Kartverkets topografiske gråtonekart (`topograatone`), hentet fra Kartverkets åpne WMTS-tjeneste (`https://cache.kartverket.no/v1/wmts/1.0.0/topograatone/`) med `ggspatial::annotation_map_tile()`. Kartflisene lastes ned automatisk når skriptet kjøres, og viser derfor kartet slik det er på kjøretidspunktet. Kartgrunnlag: © Kartverket.
  - Start- og stoppkoordinater for overvåkingssegmentene er lagt inn direkte i skriptet, i EUREF89 UTM sone 32 (EPSG:25832).
- **Output**:
  - Figurer i `outputs/figurer/`:
    - `antall_gjenstander_elvesegment.png` – totalt antall gjenstander per elvesegment og innsamlingsrunde
    - `soppelsammensetning_segment.png` – materialsammensetning og mengde per elvesegment
    - `soppelsammensetning_elv.png` – materialsammensetning og mengde per elv
    - `soppelsammensetning_elv_segment_kombinert.png` – kombinert figur med materialsammensetning per elv (a) og per elvesegment og innsamlingsrunde (b)
    - `materialsammensetning_per_elv_smultring.png` – materialsammensetning per elv som smultringdiagram
    - `topp_gjenstander_elv_runde.png` – de vanligste gjenstandene per elv og innsamlingsrunde
    - `kart_segmenter.png` – oppsummeringsfigur med kart over overvåkingssegmentene, antall og vekt per segment og de vanligste gjenstandene i oktober
  - Tabeller i `outputs/tabeller/` (semikolonseparert, desimalkomma):
    - `materialsammensetning_total.csv` – antall og prosentandel per materiale, per innsamlingsrunde og totalt
    - `oppsummering_elvesegment.csv` – oppsummering per elvesegment, mai og oktober samlet
    - `oppsummering_elvesegment_var.csv` – oppsummering per elvesegment, vår (mai)
    - `oppsummering_elvesegment_host.csv` – oppsummering per elvesegment, høst (oktober)

## 6. Installasjon / Kjøring

1. Klon eller last ned repoet.
2. Stå i mappen `src/` og kjør skriptet:

   ```r
   source("OSPAR_i_elver_figurer.R")
   ```

   Skriptet installerer pakkene i versjonene fra `renv.lock`, leser data fra `/data` og lagrer alle figurer og tabeller i `/outputs`.

## 7. Lisens / Rettigheter

Repoet er lisensiert under MIT-lisensen. Se `LICENSE`-filen for mer informasjon.
