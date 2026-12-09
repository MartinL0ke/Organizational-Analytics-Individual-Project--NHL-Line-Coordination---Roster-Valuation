Raw, unmodified downloads, plus one hand-made file (below).

* `fastrhockey_*_2025.rds` - fastRhockey (SportsDataverse) tables for 2024-25, cached by 01_data_ingestion.R.
* `nhlcontracts_contracts.csv`, `nhlcontracts_contract_seasons.csv`, `nhlcontracts_timestamp.json`,
  `nhlcontracts_player_seasons.jsonl` (birth dates) -
  nhl-contracts release files (https://github.com/ehlersio/nhl-contracts, CC0 1.0), downloaded once by
  01_data_ingestion.R. The release date is in the timestamp file; set REFRESH_CONTRACTS <- TRUE to update.

Hand-made file (the only one):
* `cap_overrides.csv` - 2024-25 cap hits looked up by hand for skaters the contract data left
  blank (the list from data/processed/cap_to_fill.csv). Fill cap_hit_usd (plain number, e.g. 975000),
  contract_type (ELC / standard / extension) and source_url for every row you fill; leave a row's
  cap_hit_usd blank to skip it. 01_data_ingestion.R merges filled rows with cap_source = "manual".
