## ============================================================
## code_to_run.R
## Orchestrator: load modules, set parameters, run the pipeline.
## ============================================================

source("connect_details.R")        # creates: connectionDetails
source("LLM_client.R")             # creates: client
source("get_mapping_df.R")         # loads:   get_mapping_df()
source("normalize_source_names.R") # loads:   normalize_source_names()
source("LLM_functions.R")          # loads:   classify_mappings(), validate_uncertain()

## ── Parameters ───────────────────────────────────────────────
proj_name            <- "3G"
source_vocabulary_id <- "ICD10CM"
include_source_code  <- FALSE   # TRUE: prepend concept code to source term in LLM prompt
model                <- "o3"
concept_codes_file   <- "results/dif3GH.csv"  # CSV with concept_code column; NULL = use prefix only

## ── 1) Get mapping data ──────────────────────────────────────
mapping02 <- get_mapping_df(
  connectionDetails        = connectionDetails,
  vocabularyDatabaseSchema = "vocabulary.v20260227",
  scratchDatabaseSchema    = "scratch.scratch_ddymshyt",
  sourceVocabularyId       = source_vocabulary_id,
  synonymLanguageConceptId = 4180186,   # English
  conceptCodePrefix        = "^(G|H)",
  projName                 = proj_name
)

## optional: filter to a subset of codes from concept_codes_file
if (!is.null(concept_codes_file) && file.exists(concept_codes_file)) {
  codes_df  <- read.csv(concept_codes_file)
  mapping02 <- mapping02 %>% filter(concept_code %in% codes_df$concept_code)
}

## ── 2) Normalize source names ─────────────────────────────────
mapping02 <- normalize_source_names(
  mapping02,
  model_normalization = "GPT-4o",
  verbose             = TRUE
)

## ── 3) Classify ───────────────────────────────────────────────
results <- classify_mappings(
  mapping02            = mapping02,
  client               = client,
  source_vocabulary_id = source_vocabulary_id,
  model_primary        = model,
  include_code         = include_source_code,
  verbose              = TRUE
)

## ── 4) Validate uncertain rows ────────────────────────────────
results <- validate_uncertain(
  results      = results,
  client       = client,
  model        = model,
  include_code = include_source_code,
  verbose      = TRUE
)

## ── Review & save ──────────────────────────────────────────────
mapping02_run <- results$mapping02
mappingCons   <- results$mappingCons
mappingInc    <- results$mappingInc
message(sprintf("Total LLM cost: $%.4f", results$total_cost))

out_dir <- file.path("results", proj_name)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

## Full audit columns
view_cols <- c(
  "concept_code", "orig_source_name", "source_name", "source_norm_final",
  "target_concept_code", "target_concept_name",
  "outcome_step1", "confidence_step1",
  "outcome_step2", "confidence_step2",
  "outcome_step3", "confidence_step3",
  "outcome", "confidence", "decision_method"
)

## Slim columns (one source name, final result only)
slim_cols <- c(
  "concept_code", "orig_source_name",
  "target_concept_code", "target_concept_name",
  "outcome", "confidence", "decision_method"
)

View(mappingCons[, view_cols])
View(mappingInc[,  view_cols])

write.csv(mappingCons[, view_cols], file.path(out_dir, "mappingCons.csv"),      row.names = FALSE)
write.csv(mappingInc[,  view_cols], file.path(out_dir, "mappingInc.csv"),       row.names = FALSE)
write.csv(mappingCons[, slim_cols], file.path(out_dir, "mappingCons_slim.csv"), row.names = FALSE)
write.csv(mappingInc[,  slim_cols], file.path(out_dir, "mappingInc_slim.csv"),  row.names = FALSE)
