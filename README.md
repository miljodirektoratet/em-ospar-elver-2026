# OSPAR-elveforsopling-2026

- **Norsk tittel**: OSPAR – overvåking av forsøpling langs norske elver 2026
- **Prosjekteier**: Miljødirektoratet
- **Oppdragstaker**: SALT Lofoten AS
- **Leveringsdato**: 30.11.2026

## Kort beskrivelse

**English:** This repository documents the monitoring sites, the data collection and the complete dataset from the project "Startup of OSPAR litter monitoring of Norwegian rivers" (2026). The data allow each monitoring segment to be evaluated against the predefined selection criteria, documenting how each segment meets them. Metadata on environmental conditions and litter observations from May and October 2026 are included for each segment, so that the figures and tables in the report can be reproduced.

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

- RStudio

### Programmeringsspråk

- R ≥ 4.5.2

### Definisjon av analysemiljø

Nødvendige R-pakker: tidyverse, readxl, here, ggplot2 og writexl.

## 4. Struktur

Repoet følger en standard mappestruktur:

- `/src` –  R-script med kode.
- `/data` – rådata fra søppelregistreringene
- `/docs` – rapport
- `/outputs` – figurer og tabeller

## 5. Input / Output

- **Input**: `data/Rådata-masterark OSPAR_2026.csv`
- **Output**: Skriptene genererer figurer og tabeller som vist i rapporten.

R-scriptet OSPAR_i_elver_figurer.Rmd leser inputfila data/data_ospar_elver_2026.csv, og lager enkle oppsummeringer for å fremstille tabeller og figurer. Output av scriptet er tabeller og figurer som ligger under output/.

## 6. Installasjon / Kjøring

Skriptene kjøres i RStudio.

## 7. Lisens / Rettigheter

Repoet er lisensiert under MIT-lisensen. Se `LICENSE`-filen for mer informasjon.
