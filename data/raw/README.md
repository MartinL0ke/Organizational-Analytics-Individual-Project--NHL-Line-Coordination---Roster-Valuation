Raw, unmodified downloads. Nothing here is edited by hand.

* `fastrhockey_*_2025.rds` - fastRhockey (SportsDataverse) tables for 2024-25, cached by 01_data_ingestion.R.
* `nhlcontracts_contracts.csv`, `nhlcontracts_contract_seasons.csv`, `nhlcontracts_timestamp.json`,
  `nhlcontracts_player_seasons.jsonl` (birth dates) -
  nhl-contracts release files (https://github.com/ehlersio/nhl-contracts, CC0 1.0), downloaded once by
  01_data_ingestion.R. The release date is in the timestamp file; set REFRESH_CONTRACTS <- TRUE to update.
