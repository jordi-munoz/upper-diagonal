# La part alta de Barcelona a les urnes (2006–2026)

Estudi de l'evolució electoral de la **part alta de Barcelona**: Pedralbes
(barri 21, les Corts) i els barris urbans de Sarrià-Sant Gervasi (23 Sarrià,
24 les Tres Torres, 25 Sant Gervasi - la Bonanova, 26 Sant Gervasi - Galvany
i 27 el Putxet i el Farró). S'exclou Vallvidrera, el Tibidabo i les Planes
(barri 22).

**Informe:** <https://jordi-munoz.github.io/upper-diagonal/>

S'analitzen 20 eleccions (7 al Parlament, 8 al Congrés i 5 municipals) a
escala de zona, barri i secció censal, i es comparen amb la resta de Barcelona
i la resta de Catalunya.

**Informe:** [`reports/informe.html`](reports/informe.html) (autocontingut;
el mapa interactiu necessita connexió per carregar el mapa de fons).

## Estructura

```
upper-diagonal/
├── data/
│   ├── raw/
│   │   ├── electoral/     # resultats per secció (Generalitat) + G20261 (Ministeri)
│   │   │   └── zips/      # fitxers originals descarregats
│   │   └── geo/           # cartografia Open Data BCN
│   └── processed/         # .rds generats pel pipeline (no editar)
├── R/
│   ├── 00_setup.R         # paquets, rutes i càrrega de funcions
│   ├── 01_download_geo.R  # descarrega la cartografia si falta
│   ├── 02_import_electoral.R
│   ├── 03_geography.R     # seccions -> barris per a cada traçat
│   ├── 04_build_tables.R  # taules d'anàlisi (zona, barri, secció)
│   └── functions/         # funcions reutilitzables (provades amb testthat)
├── reports/
│   ├── informe.qmd        # informe Quarto
│   └── style.scss
├── output/
│   ├── figures/           # còpia PNG de cada figura de l'informe
│   └── tables/            # taules agregades en CSV
├── tests/testthat/        # tests unitaris
└── run_all.R              # executa tot el pipeline i renderitza l'informe
```

## Reproducció

Requisits: R ≥ 4.3, Quarto ≥ 1.4 i els paquets `tidyverse`, `sf`, `here`,
`ggrepel`, `patchwork`, `leaflet`, `reactable`, `ragg`, `testthat`.

```bash
Rscript run_all.R                   # pipeline complet + tests + informe
SKIP_IMPORT=1 Rscript run_all.R     # reutilitza la importació (~2 min més ràpid)
quarto render reports/informe.qmd   # només l'informe
Rscript -e 'testthat::test_dir("tests/testthat")'
```

## Fonts

| Dades | Font |
|---|---|
| Resultats per secció censal 2006–2024 | Generalitat de Catalunya |
| Congrés 2026 (per mesa, província de Barcelona, provisional) | Ministeri de l'Interior |
| Seccions censals, barris i districtes | Ajuntament de Barcelona, Open Data BCN (CC BY 4.0) |

## Decisions metodològiques clau

- **Percentatges** sobre vots vàlids (candidatures + blanc).
- **Famílies de partits**: regles explícites a `R/functions/parties.R`
  (p. ex. Junts = CiU, DL, CDC, JxCat, Junts+, Trias per Barcelona). Junts pel
  Sí (2015) es tracta a part.
- **Canvis de seccions**: el traçat 2006–2008 (1.482 seccions) s'assigna a
  barris per màxima superposició. Els de 2010–2012 (1.061) i 2015–2026 (1.068)
  segueixen els barris actuals.
- **2026**: només hi ha la província de Barcelona, de manera que la
  comparació «resta de Catalunya» és, aquell any, la resta de la província.
