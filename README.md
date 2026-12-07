# Probabilistisch budgetteren

Een Shiny-app om een projectbegroting te maken waarin elke regel een kansverdeling
heeft in plaats van één getal. Een Monte Carlo-simulatie over alle regels geeft de
kans op elk totaalbedrag (P50, P80, P90) en laat zien hoe groot de kans is dat de
klassieke begroting (de som van de puntschattingen) volstaat.

## Soorten regels

- **Inspanning (dagen) × dagtarief**: de inspanning is onzeker, het dagtarief komt
  van een persoon uit de tarieventabel of wordt handmatig ingevuld.
- **Aantal × onzeker bedrag per stuk**: bijvoorbeeld 4 vliegtickets met een onzekere
  prijs. Alle stuks in een regel krijgen per trekking dezelfde prijs.

## Invoertypes voor de onzekerheid

| Invoertype | Velden | Verdeling |
|---|---|---|
| Driepunts (standaard) | min, meest waarschijnlijk, max | PERT |
| Kwantielen | P10, P50, P90, optioneel een bovengrens | (begrensde) log-metalog |
| Gemiddelde en sd | gemiddelde, standaardafwijking | lognormaal |
| Vast | waarde | constante |

Regels worden onafhankelijk van elkaar getrokken.

## Starten

Vereist R met de pakketten `shiny`, `bslib`, `DT`, `ggplot2`, `DBI` en `RSQLite`.

```bash
Rscript -e "shiny::runApp('.', launch.browser = TRUE)"
```

De dagtarieven staan in `data/tarieven.sqlite`. Dat bestand wordt bij de eerste start
aangemaakt en staat niet in git. Begrotingen bewaar je via *Opslaan als CSV*.

## Tests

```bash
Rscript tests/test_verdelingen.R
Rscript tests/test_begroting.R
```

## Bestanden

- `app.R`: de Shiny-app (tabs Begroting en Tarieven)
- `R/verdelingen.R`: de vier invoertypes als kwantielfuncties
- `R/begroting.R`: begrotingsregels, simulatie en CSV-opslag
- `R/database.R`: de SQLite-tabel met dagtarieven
