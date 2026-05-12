# ICD-10-CM → SNOMED CT Mapping Classifier

An LLM-assisted R pipeline that classifies the semantic relationship between
existing ICD-10-CM → SNOMED CT mappings stored in an OHDSI vocabulary database.

## What it does

For each source ICD-10-CM concept and its candidate SNOMED CT target(s) the
pipeline assigns one of five relationship labels:

| Label | Meaning |
|---|---|
| `equal` | Same clinical condition |
| `uphill` | Target is more general than source |
| `downhill` | Target is more specific than source |
| `up&downhill` | Target is simultaneously more general and more specific |
| `incorrect` | Different clinical conditions |

Outputs are split into a **consistent** set (`mappingCons`) — concepts where all
non-incorrect targets agree — and an **inconsistent** set (`mappingInc`).

## Pipeline overview

```
get_mapping_df()          # 1. Query OHDSI vocabulary DB → candidate mappings
    ↓
normalize_source_names()  # 2. LLM strips ICD-specific noise (NOS, unspecified…)
    ↓
classify_mappings()       # 3. Token-match pre-check + LLM classification
    ↓
validate_uncertain()      # 4. Adversarial re-check + tiebreaker for low/moderate
                          #    confidence rows
```

## Prerequisites

### R packages

```r
install.packages(c("dplyr", "keyring"))
install.packages("DatabaseConnector")   # OHDSI
install.packages("SqlRender")           # OHDSI
install.packages("readr")
remotes::install_github("tidyverse/ellmer")  # LLM client
```

### Databricks JDBC driver

`DatabaseConnector` requires the Simba Spark JDBC driver.  
See https://ohdsi.github.io/DatabaseConnector/articles/Connecting.html for
installation instructions.

### OHDSI vocabulary database

Any database supported by `DatabaseConnector` (PostgreSQL, SQL Server, Redshift,
Databricks/Spark, etc.) containing the standard OHDSI vocabulary tables:
`concept`, `concept_relationship`, `concept_synonym`.

Update `vocabularyDatabaseSchema` and `scratchDatabaseSchema` in `code_to_run.R`
and adjust `connect_details.R` for your backend.

### LLM API access

Any provider supported by the [`ellmer`](https://github.com/tidyverse/ellmer)
package works: Azure OpenAI, OpenAI, Anthropic (Claude), Google Gemini, Ollama
(local), and others.

The `client` object is an explicit parameter to every function — to switch
providers, only `LLM_client.R` needs to change. For example:

```r
# Azure OpenAI (default)
client <- ellmer::chat_azure_openai(...)

# Anthropic Claude
client <- ellmer::chat_anthropic(model = "claude-opus-4-5", ...)

# OpenAI
client <- ellmer::chat_openai(model = "gpt-4o", ...)
```

The classification step uses `chat_structured()` with a JSON schema, which
requires a provider that supports structured/tool-call output.
The normalization step uses plain `chat()` and works with any provider.

## Setup

### 1. Store credentials in keyring

Run once in R to store all secrets in the OS credential store:

```r
library(keyring)

# Azure OpenAI
keyring::key_set("genai_o3_endpoint")       # full deployment URL
keyring::key_set("genai_api_gpt4_key")      # API key
# For Anthropic: keyring::key_set("anthropic_api_key")
# For OpenAI:    keyring::key_set("openai_api_key")

# Databricks PAT token
keyring::key_set(service = "databricks", username = "token")
```

Credentials are never written to files — all sensitive values are read from the
keyring at runtime.

### 2. Set vocabulary parameters in `config.R`

Open `config.R` and edit the parameters for your run:

```r
proj_name            <- "my_project"   # used as output subfolder name
source_vocabulary_id <- "ICD10CM"      # source vocabulary
model                <- "o3"           # LLM deployment name
concept_code_prefix  <- "^F"           # regex to select ICD chapter(s)
concept_codes_file   <- NULL           # NULL = use prefix; or path to CSV

vocabulary_database_schema  <- "vocabulary.v20260227"
scratch_database_schema     <- "scratch.scratch_ddymshyt"
```

Create a separate `config.R` per project run (e.g. `config_G.R`, `config_F.R`)
and update the `source("config.R")` line in `code_to_run.R` accordingly.
`code_to_run.R` itself never needs to be edited.

## Running the pipeline

Open `code_to_run.R` and run it (Select All → Ctrl+Enter, or `source("code_to_run.R")`).

The script sources the following modules automatically:


| File | Purpose |
|---|---|
| `connect_details.R` | Creates Databricks `connectionDetails` from keyring |
| `LLM_client.R` | Creates the `ellmer` Azure OpenAI client |
| `get_mapping_df.R` | `get_mapping_df()` — queries vocabulary DB |
| `normalize_source_names.R` | `normalize_source_names()` — LLM pre-processing |
| `LLM_functions.R` | `classify_mappings()`, `validate_uncertain()` |

## Output

Results are written to `results/<proj_name>/`:

| File | Contents |
|---|---|
| `mappingCons.csv` | Consistent mappings — full audit columns |
| `mappingInc.csv` | Inconsistent mappings — full audit columns |
| `mappingCons_slim.csv` | Consistent — `concept_code`, source name, target, outcome |
| `mappingInc_slim.csv` | Inconsistent — slim columns |

Full audit columns include per-step outcomes and confidence values for the
three-call validation process (`outcome_step1/2/3`, `confidence_step1/2/3`).

## Project structure

```
config.R                   # run-specific parameters — edit this for each run
code_to_run.R              # orchestrator — sources config.R, never edited directly
connect_details.R          # gitignored — created locally from keyring instructions
LLM_client.R               # ellmer Azure OpenAI client setup
LLM_functions.R            # classify_mappings(), validate_uncertain(), helpers
get_mapping_df.R           # get_mapping_df() — DB query
normalize_source_names.R   # normalize_source_names() — LLM source name cleaning
sql/
  get_mapping.sql          # SqlRender parameterized query
results/                   # gitignored — output CSVs written here
```

## License

Apache 2.0
