# Replication for: Ethnic Stacking In The Russian Military Reconsidered In Light Of The Mediazona Dataset, submitted to Post-Soviet Affairs

In this repository, we provide a de-identified version of the Mediazona Russian military killed-in-action database (~199,000 records, February 2022 through April 2026), with ancillary data such as predicted ethnic identity, gender, and socio-demographic characteristics of individuals place of residence. Source data contains names, while our probabilistic classification pipeline de-identifies the data, solving an important ethical problem, and makes it available for a wider research community. Furthermore, data comes with shared codebase for full replication. It includes scripts that scrape, clean, classify ethnicity, de-identify records and outputs data in machine-analyzable format. From the analytical standpoint, descriptive patterns of interest contribute to to the growing “deathonomics” literature, while regression analysis shows that regional socio-economic factors, rather than ethnicity per se, drive rank disparities among killed-in-action personnel, in line with the authors' previous findings.

The pipeline consists of three stages:

**Data download** (`download_data.R`): Retrieves individual casualty records from the Mediazona API, saving raw JSON files to disk.
**Data cleaning** (`process_data.R`): Reads the raw JSON files, parses name components (last name, first name, patronymic), infers gender from patronymic suffixes, runs ethnic classification models (`predict_nationality_bsd.py` for Bessudnov et. al. and also attaches Memorial classifier data), and outputs a processed .csv file.
**Analysis** (`analysis.R`, optional): Loads the processed data and produces descriptive statistics and regression models examining rank disparities across ethnic and socio-demographic groups.

Outputs are as follows:

**processed_data/mediazona_cases_processed_2026-08-04.csv** is the extracted and cleaned dataset.
**figures_and_tables** stores figures and tables referenced in the manuscript.
**models** stores nine models that we present in our analysis.
**results** is a carryover folder from the Bessudnov et. al. classifier.

*For Model 9 referenced in the manuscript, we only provide the corresponding code, not the actual dataset due to privacy concerns.*

*Large output files -- mz_lf_combined.csv, mz_lf_probs.csv, mediazona_cases_processed_2026-08-04.csv are zipped manually to comply with Github's large file policies. To run the analysis.R file, first unarchive the mediazona_cases_processed_2026-08-04.zip file.*