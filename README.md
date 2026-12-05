# La part alta de Barcelona a les urnes (2006–2026)

Estudi de l'evolució electoral de la **part alta de Barcelona**: Pedralbes
(barri 21, les Corts) i els barris urbans de Sarrià-Sant Gervasi (23 Sarrià,
24 les Tres Torres, 25 Sant Gervasi - la Bonanova, 26 Sant Gervasi - Galvany
i 27 el Putxet i el Farró). S'exclou Vallvidrera, el Tibidabo i les Planes
(barri 22).

**Informe:** <https://jordi-munoz.github.io/upper-diagonal/>

S'analitzen 20 eleccions (7 al Parlament, 8 al Congrés i 5 municipals) a
escala de zona, barri i secció censal, i es comparen amb la resta de Barcelona
i la resta de Catalunya. Inclou també un breu perfil sociològic (renda, origen,
edat i llars) a partir de l'Atles de Distribució de Renda de les Llars de l'INE.

La versió local es genera a `reports/informe.html` (autocontinguda; el mapa
interactiu necessita connexió per carregar el mapa de fons).

## Estructura

```
upper-diagonal/
├── data/
│   ├── raw/
│   │   ├── electoral/     # resultats per secció (Generalitat) + G20261 (Ministeri)
│   │   │   └── zips/      # fitxers originals descarregats
│   │   ├── geo/           # cartografia Open Data BCN
│   │   └── sociodem/      # INE, Atles de renda (taules 30824 i 30832, Catalunya)
│   └── processed/         # .rds generats pel pipeline (no editar)
├── R/
│   ├── 00_setup.R         # paquets, rutes i càrrega de funcions
│   ├── 01_download_geo.R  # descarrega la cartografia si falta
│   ├── 02_import_electoral.R
│   ├── 03_geography.R     # seccions -> barris per a cada traçat
│   ├── 04_build_tables.R  # taules d'anàlisi (zona, barri, secció)
│   ├── 05_sociodem.R      # perfil sociològic (renda, origen, edat, llars)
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
| Congrés 2026 (per mesa, quatre províncies catalanes, provisional) | Ministeri de l'Interior |
| Renda i indicadors demogràfics per secció censal (2015–2024) | INE, Atles de Distribució de Renda de les Llars (taules 30824 i 30832) |
| Població per municipi i per secció censal de Barcelona (1-1-2026) | INE, Estadística Continua de Població (taules 68542 i 69129) |
| Població per barri, continent de naixement, edat i sexe (padró 2026) | Ajuntament de Barcelona, Open Data BCN (`pad_mdb_lloc-naix-continent_edat-q_sexe`) |
| Seccions censals, barris i districtes | Ajuntament de Barcelona, Open Data BCN (CC BY 4.0) |

## Decisions metodològiques clau

- **Percentatges** sobre vots vàlids (candidatures + blanc).
- **Famílies de partits**: regles explícites a `R/functions/parties.R`
  (p. ex. Junts = CiU, DL, CDC, JxCat, Junts+, Trias per Barcelona). Junts pel
  Sí (2015) es tracta a part.
- **Canvis de seccions**: el traçat 2006–2008 (1.482 seccions) s'assigna a
  barris per màxima superposició. Els de 2010–2012 (1.061) i 2015–2026 (1.068)
  segueixen els barris actuals.
- **Blocs**: dreta (Junts, PP, Cs, Vox i menors) i esquerra (PSC, ERC, Comuns,
  CUP i menors); sobiranistes (Junts, ERC, CUP, JxSí i menors), constitucionalistes (PSC,
  PP, Cs, Vox i menors) i Comuns a part. Regles a `party_blocs()`.
- **Participació**: es compara amb els cinc barris de menys participació de
  cada elecció, agregats.
- **Renda**: l'INE talla la renda de les seccions més riques (40.089 € per
  persona el 2024); 25 de les 102 seccions de la zona hi arriben, de manera
  que la renda de la zona és una cota inferior.
- **Origen**: per nacionalitat (INE, secció) i per continent de naixement
  (padró, barri). Al padró, «Europa» inclou Espanya; els codis de continent
  s'interpreten en ordre alfabètic català (1 Àfrica … 5 Oceania).
