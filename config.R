## ============================================================
## config.R
## Run-specific parameters. Copy or edit this file for each
## chapter / project run. Keep code_to_run.R unchanged.
## ============================================================

## ── Project ──────────────────────────────────────────────────
proj_name            <- "F3_ICD"   # used as output subfolder under results/
source_vocabulary_id <- "ICD10CM"

## ── LLM ──────────────────────────────────────────────────────
model               <- "o3"           # Azure OpenAI deployment name
include_source_code <- FALSE          # TRUE: prepend concept code to source term

## ── Vocabulary database ───────────────────────────────────────
vocabulary_database_schema  <- "vocabulary.v20260227"
scratch_database_schema     <- "scratch.scratch_ddymshyt"
synonym_language_concept_id <- 4180186   # 4180186 = English

## ── Databricks connection ────────────────────────────────────
connectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms             = "spark",
  connectionString = keyring::key_get("databricks", "connection_string"),
  user             = "token",
  password         = keyring::key_get("databricks", "token")
)
## ── Code selection ────────────────────────────────────────────
concept_code_prefix <- "^F3"           # regex to filter source concept codes
concept_codes_file  <- NULL           # path to CSV with concept_code column;
                                      # NULL = use concept_code_prefix only
