# RadIUS voor VMM

Deze toepassing gebruikt de RadIUS-methodiek om het voorkomen van invasieve uitheemse soorten in de waterloopzones van de Vlaamse Milieumaatschappij (VMM) in kaart te brengen. De analyse omvat de door VMM aangeleverde waterlopen van categorie 1 (met een buffer van 5 m) en een aangevulde versie van de soortenlijst van VMM. Resultaten zijn beschikbaar voor de volledige waterloopzone (VMM totaal) en voor de waterloopzones binnen elk van de 11 bekkens.

## Resultaten bekijken

Open `05_rapport_vmm.html` in een browser. Dit interactieve rapport is zelfstandig bruikbaar: er is geen installatie van R of Shiny nodig. Het bevat resultaten per gebied en per soort, interactieve kaarten, grafieken en downloadbare tabellen. De GBIF-waarnemingslocaties kunnen per soort worden weergegeven, met en zonder bufferoverlap met de geselecteerde waterloopzones.

## Workflow

De vijf RMarkdown-scripts worden in onderstaande volgorde uitgevoerd.

| Script | Inhoud | Belangrijkste output |
| --- | --- | --- |
| `01_voorbereiding_kaartlagen_vmm.Rmd` | Inlezen en controleren van de VMM-waterloopzones en de bekkenindeling (`WsBekken`); opsplitsen van de waterloopzones per bekken. | `ws_bekken.gpkg`, `waterlopen_per_bekken.gpkg` |
| `02_voorbereiding_soortenlijst_vmm.Rmd` | Selecteren en aanvullen van de soortenlijst; harmoniseren van soortnamen en koppelen van GBIF- en COL-codes en Unielijststatus. | `radius_species_list_vmm.csv` |
| `03_gbif_download_vmm.Rmd` | Importeren van de GBIF-download, kwaliteitsfiltering, ontdubbeling en ruimtelijke selectie van Vlaamse waarnemingen. | `gbif_occ_flanders.csv`, `species_in_flanders.csv`, `species_not_in_flanders.csv` |
| `04_occupancy_metrics_vmm.Rmd` | Berekenen van de ruimtelijke overlap en beide RadIUS-indicatoren per soort en gebied. | `vmm_occupancy_metrics.csv`, `vmm_occupancy_metrics_long.csv` |
| `05_rapport_vmm.Rmd` | Genereren van het interactieve HTML-rapport, inclusief kaarten, waarnemingsaantallen en downloadbare resultaten. | `05_rapport_vmm.html` |

## Databronnen en bestanden

| Locatie | Inhoud |
| --- | --- |
| `data/input/` | `Ambitietabel2025.xlsx` (VMM-soortenlijst), verwerkte soortenlijst en GBIF-gegevens. |
| `data/spatial/` | Aangeleverde VMM-shapefiles (`Wtzmetbuffer/`), [bekkenindeling](https://www.vlaanderen.be/datavindplaats/catalogus/geografische-indeling-van-watersystemen-28-04-2023) en afgeleide kaartlagen. |
| `data/output/` | Berekende RadIUS-indicatoren in breed en lang formaat. |

De Vlaamse grenslaag (`prius/data/spatial/flanders_wgs84.geojson`) en de PrIUS-soortenlijst (`prius2/temp/prius2_list_v26-02-06.csv`) komen uit de bestaande [PrIUS/RadIUS-repository](https://github.com/inbo/prius-radius).

**GBIF-download:** 14/12/2026, [DOI: 10.15468/dl.g5q9bb](https://doi.org/10.15468/dl.g5q9bb). De aanvraag omvat Belgische waarnemingen vanaf 2015 voor de geselecteerde taxa (COL XR). Na filtering op onder meer positieve detecties, identificatiekwaliteit en locatieonzekerheid (maximaal 100 m of onbekend) worden de waarnemingen binnen Vlaanderen geselecteerd.

## RadIUS-indicatoren

Per soort worden buffers van 100 m rond alle weerhouden Vlaamse waarnemingen samengevoegd. De oppervlakte van de doorsnede met de geselecteerde waterloopzones vormt de basis voor beide indicatoren:

| Indicator | Berekening |
| --- | --- |
| Bezetting (`of`) | Overlapoppervlakte / oppervlakte geselecteerde waterloopzones |
| Gebondenheid (`in`) | Overlapoppervlakte / totale soortbufferoppervlakte |

De berekeningen gebeuren in Belgian Lambert 72 (EPSG:31370). De indicatoren worden in de CSV-bestanden van script 04 als fracties opgeslagen en in het rapport als percentages weergegeven. De elf bekkens omvatten samen 98,91% van de aangeleverde waterloopoppervlakte; VMM totaal omvat ook het resterende deel. De indicatoren beschrijven ruimtelijke overlap met bekende waarnemingen, niet de daadwerkelijk bezette oppervlakte of bewezen afwezigheid van soorten.

## Analyse reproduceren of actualiseren

1. Clone de volledige repository en open het R-project vanuit de hoofdmap. De scripts gebruiken `here()` voor de bestandspaden. Installeer de R-pakketten die in de scripts worden geladen (voor script 03 is `rgbif` met COL XR-ondersteuning nodig).
2. Zorg dat de bronbestanden in bovenstaande mappen aanwezig zijn. Voer scripts 01 en 02 uit indien de kaartlagen of soortenlijst opnieuw moeten worden opgebouwd.
3. Download het oorspronkelijke GBIF-archief indien het nog niet lokaal beschikbaar is:

   ```r
   rgbif::occ_download_get(
     key = "0000170-261214114630708",
     path = here::here("radius", "toepassingen", "vmm", "data", "input")
   )
   ```

4. Voer scripts 03 en 04 uit en knit vervolgens script 05 in RStudio om de HTML opnieuw te genereren.

Het GBIF-archief (`.zip`) en `data/input/gbif_occ_flanders.csv` worden wegens hun omvang niet bijgehouden in Git. Gebruik voor reproductie dezelfde GBIF-download; bij een nieuwe download moeten ook de downloadreferentie in scripts 03 en 05 en de resultaten geactualiseerd worden. Controleer bij verdere verspreiding van individuele GBIF-locaties de licenties van de brongegevens.
