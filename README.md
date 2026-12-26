# Zoonotic Disease Unit — Data Pipeline

This repository standardizes the deidentified cholera line list (2008–2023), applies the cleaning and validation rules documented in the analysis notebook, and loads the resulting dataset into Databend.

## Pipeline Overview

The Airflow DAG executes the following tasks in sequence:

1. **`merge_source_workbook`** – Combines the source workbook sheets into `Cleaned_Dataset/MERGED_LINELIST_2008-2023_standardized.xlsx`.
2. **`clean_and_validate`** – Applies the documented validation and null-handling rules, then generates `Cleaned_Dataset/cleaned_cholera_data.csv`.
3. **`load_databend_snapshot`** – Stages the cleaned CSV in Databend and replaces the `cholera_cases` table only after the staging load succeeds.

The DAG is manual-trigger only (`schedule=None`); it does not run automatically on a schedule.

### Source Data Considerations

The merge step maps the yearly workbook sheets to a common schema.

The 2022–2023 sheet has unreliable headers. Its column mapping is therefore positional and marked unverified in the output.

**Important:** Validate this sheet's column mapping against an authoritative codebook before relying on its records for analysis.

## Run Locally with Docker Compose

Docker Desktop is required.

From the repository root:

1. Copy `.env.example` to `.env`.

2. Configure the following environment variables in `.env`:

   - `AIRFLOW_ADMIN_USERNAME`
   - `AIRFLOW_ADMIN_PASSWORD`
   - `DATABEND_DSN`

   Use a unique Airflow administrator password.

   For Databend Cloud, include the warehouse parameter in the DSN. For example:

   `databend://user:password@host:443/database?warehouse=compute_wh`

   URL-encode special characters in credentials.

3. Start the Airflow services:

   ```powershell
   docker compose up --build
   ```

4. Open [http://localhost:8080](http://localhost:8080), sign in using the Airflow credentials configured in `.env`, and trigger the `cholera_data_pipeline` DAG manually.

### Docker Compose Notes

- The Postgres service is used exclusively as Airflow's metadata database.
- Cholera records are loaded into Databend.
- Source and generated project files are mounted into the Airflow containers.
- The standardized workbook and cleaned CSV are also written to the local `Cleaned_Dataset` directory.

To stop the services:

```powershell
docker compose down
```

The Airflow metadata volume is retained unless explicitly removed.

## Run the Pipeline Stages Manually

Ensure Python dependencies are installed and `DATABEND_DSN` is configured.

Install dependencies:

```powershell
python -m pip install -r airflow\requirements.txt
```

Run the pipeline stages in sequence:

```powershell
python Cleaning_Scripts\merging_script.py
python Cleaning_Scripts\clean_cholera_data.py
python Cleaning_Scripts\push_to_databend.py
```

### Dependencies

The pipeline uses:

- pandas
- numpy
- openpyxl
- databend-driver

The Databend loader reads `DATABEND_DSN` from the environment and loads data into `cholera_cases` by default.

You can override the destination table using the `--table` argument.

## Run the R Shiny Dashboard

The R Shiny dashboard reads `Cleaned_Dataset/cleaned_cholera_data.csv` when run
from the repository. For deployment, the CSV must also be included at
`dashboard/cleaned data/cleaned_cholera_data.csv`. The dashboard displays
aggregated charts and has no record table or CSV download; however, the bundled
CSV contains record-level data and is sent to the hosting provider. Only deploy
it if the underlying data is approved for public hosting.

Install R, then install the dashboard packages once:

```r
install.packages(c("shiny", "bslib", "shinyWidgets", "forecast",
                   "sf", "ggplot2", "geodata"))
```

Start the app from the repository root in an R console:

```r
shiny::runApp("dashboard")
```

Or run it from PowerShell:

```powershell
Rscript -e "shiny::runApp('dashboard')"
```

The dashboard provides filters for year, county, and sex, plus record/death
counts, median age, female share, yearly and county counts, age distribution,
recorded outcomes, a county map, an epidemic curve, and an illustrative forecast.

The original Streamlit dashboard remains available. Install its dependencies
and start it with:

```powershell
python -m pip install -r dashboard\requirements.txt
python -m streamlit run dashboard\app.py
```

**Interpretation note:** Dashboard visualizations represent counts from the line
list, not population-adjusted incidence or mortality rates.

## Tests

Run the automated tests from the repository root:

```powershell
python -m unittest discover -s tests
```

