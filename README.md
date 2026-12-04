## How Russian is Russia’s Military? (accepted in Post-Soviet Affairs)

### Replication materials

## Data download

Run `download_data.R` first. Note that we've added a polite handshake so that pulling does not bother host server. Budget a day or two for a full download.

## Data cleaning

`process_data.R` documents data cleaning procedures. This needs downloaded cases (currently gitignored). Current dataset from October 24, 2026 is already processed and ready for analysis.

## Data analysis

Run `analysis.R` to replicate tables and figures referenced in the manuscript. It saves these outputs in a "figured_and_tables" folder, plus model objects that you'll need to assemble data annex and figures and tables document.

## Figures and tables, data annex

Run corresponding Quarto markdown documents to render respective documents.

## If you are viewing these files on Harvard Dataverse

* Harvard Dataverse blocks uploads of Jupyter notebooks, so the folder ruEthnicNamesPublic (the name classifier by Bessudnov et al.) is not included here. To run the name classification, please use the GitHub repository: https://github.com/davidsichinava/dbs_mediazona_repl.