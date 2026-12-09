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

Begrotingen en dagtarieven bewaar je als CSV (*Opslaan als CSV* en *Tarieven opslaan als
CSV*). Standaard staan de tarieven alleen in het geheugen van de sessie, zodat bezoekers
van een gehoste versie elkaars gegevens niet zien. Wil je ze lokaal bewaren, zet dan in
`.Renviron` in de projectmap (staat niet in git):

```
TARIEVEN_DB=data/tarieven.sqlite
```

## Publiceren op Posit Connect Cloud

1. Werk `manifest.json` bij na het toevoegen van pakketten:
   `Rscript -e "rsconnect::writeManifest(appFiles = c('app.R', list.files('R', full.names = TRUE)))"`
2. Commit en push naar GitHub.
3. Kies in Connect Cloud *Publish → Shiny*, de repository, branch `main` en `app.R`.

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
