# Detecting Wash Trading in Cryptocurrency Trading Networks

COSC 421 term project by Jonah Marvin and Sebastian Csizmazia.

We build trade networks from the IDEX and EtherDelta trade histories released by Victor and Weintraud (2021), label wash trading with their method, and test whether standard network metrics can pick out the accounts behind it.

## Setup

R 4.5 or newer. Open `cosc421-wash-trading.Rproj` in RStudio, or work from the project root in a terminal, then install the packages once:

```
Rscript install.R
```

## Data

The raw data is Victor and Weintraud's public release on [Zenodo record 4540223](https://zenodo.org/records/4540223), licensed CC BY 4.0. It is available in three places:

- **This repository** holds the two small raw files (`data/raw/EtherDollarPrice.csv` and `data/raw/token_decimals.json`) and, for each exchange, the account-level processed data in `data/processed/<exchange>`: `account_profiles.fst` (every account's network measures and labels), `account_communities.fst` (Louvain communities and isolation) and `candidate_sccs.fst` (the candidate wash-trading groups). Every result table is in `outputs/tables`.
- **The [data release](https://github.com/JUICEM0N/cosc421-wash-trading/releases/tag/data-v1)** holds the two trade files, zipped. Unzip them into `data/raw`.
- **Zenodo**, through the download step:

```
Rscript scripts/01_download.R
```

This downloads the four raw files into `data/raw` (about 3.2 GB) and checks each one against its published checksum. Files already in `data/raw` that pass the check, such as the unzipped release files, are not downloaded again. The cleaned trades, edge lists and labels (about 4.7 GB) are too large for GitHub; steps 02 to 04 rebuild them from the raw files.

| File | Contents |
| --- | --- |
| IDEXTrades.csv | All IDEX trades, Sep 2017 to May 2020 |
| EtherDeltaTrades.csv | All EtherDelta trades, Feb 2017 to May 2020 |
| EtherDollarPrice.csv | Daily ETH to USD price |
| token_decimals.json | Decimal places for each token |

## Pipeline

Run the scripts in order from the project root. Each step reads what the step before it wrote to `data/processed`.

| Script | What it does |
| --- | --- |
| 01_download.R | Download the raw data |
| 02_clean.R | Rescale token amounts, keep ETH to token trades, add USD volume |
| 03_build_graphs.R | Build the token, account and monthly edge lists |
| 04_label.R | Label wash trades with SCC counting and volume matching |
| 05_profile.R | RQ1 and RQ3: reciprocity, trades per partner, centrality, null models, plus activity-matched and self-trade comparisons |
| 06_communities.R | RQ2: Louvain, Infomap, agreement with the labels, and community isolation for matched and self-trade groups |
| 07_detection.R | RQ4: cross-validated logistic detection model, evaluation and Etherscan checklists |
| 08_temporal.R | RQ5: monthly metrics, the July 2019 KYC comparison with EtherDelta as control, the late 2017 boom, and label sensitivity |
| 09_figures.R | Figures for the reports |

Steps 02 to 09 take `--exchange IDEX`, `--exchange EtherDelta`, or both by default, for example:

```
Rscript scripts/04_label.R --exchange EtherDelta
```

Method parameters (SCC threshold, position margin, time windows, null model settings) are in `R/config.R`.

`07_detection.R` also writes two Etherscan checklists per exchange to `outputs/tables`: `new_candidates` (the 20 highest-scoring unlabelled accounts and their main trading partner) and `etherscan_trade_sample` (20 random cleaned trades). Fill in their `verdict` and `notes` columns; re-running the step keeps what is already there.

`05_profile.R` and `06_communities.R` repeat the wash against organic comparisons on accounts matched to their nearest organic accounts by trade count, and with self-traders counted as wash traders. `08_temporal.R` also writes `kyc_controlled_its` (a segmented regression on IDEX with EtherDelta as control), `boom_before_after` around December 2017, and `label_sensitivity`, which relabels each exchange for SCC thresholds of 50, 100 and 200 and position margins of 0.5%, 1% and 2% and counts how many of the top 20 new candidates each setting labels. The first and last month of each exchange are only partly covered by the data, so the monthly analysis leaves them out.

`Rscript tests/test_labels.R` checks the labelling on small hand-built trade sets, `Rscript tests/test_detection.R` checks the cross-validated logistic model and the checklists on synthetic data, `Rscript tests/test_temporal.R` checks the controlled time series and the complete-month filter, and `Rscript tests/test_profile.R` checks the activity matching.

## Layout

| Folder | Contents |
| --- | --- |
| R | Project code, one file per stage |
| scripts | Pipeline steps |
| tests | Checks for the labelling, profiling, detection and temporal steps |
| data/raw | Raw data; the two trade files come from the data release or Zenodo |
| data/processed | Cleaned trades, edge lists and labels for each exchange; only the account-level files are tracked |
| outputs/figures | Figures for the reports |
| outputs/tables | Tables for the reports |
| notebooks | Exploration |
| reports | Proposal, progress report, final report and presentation |

## Notes

The original authors recommend at least 32 GB of RAM for the full IDEX label pass. Steps read only the columns they need from `data/processed`, and the labelling works through one token at a time.

## Reference

Victor, F. and Weintraud, A. M. (2021). Detecting and Quantifying Wash Trading on Decentralized Cryptocurrency Exchanges. Proceedings of the Web Conference 2021. [Paper](https://arxiv.org/abs/2102.07001), [data](https://zenodo.org/records/4540223), [code](https://github.com/friedhelmvictor/lob-dex-wash-trading-paper).
