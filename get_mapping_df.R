library(dplyr)
library(DatabaseConnector)
library(readr)
library(SqlRender)

conn <- connect(connectionDetails)

# ── Parameters ────────────────────────────────────────────────────────────────
vocabularyDatabaseSchema <- "vocabulary.v20260227"
scratchDatabaseSchema    <- "scratch.scratch_ddymshyt"
sourceVocabularyId       <- "ICD10CM"
synonymLanguageConceptId <- 4180186   # 4180186 = English
conceptCodePrefix        <- "^(G|H)"  # regex: which source concept codes to process
conceptCodesFile         <- "results/dif3GH.csv"  # CSV with concept_code column (NULL = use conceptCodePrefix)
projName                 <- "dif3GH"               # project name used in output file names

# ── Build scratch table ───────────────────────────────────────────────────────
sql <- SqlRender::render(
  sql                      = readr::read_file("sql/get_mapping.sql"),
  vocabularyDatabaseSchema = vocabularyDatabaseSchema,
  scratchDatabaseSchema    = scratchDatabaseSchema,
  sourceVocabularyId       = sourceVocabularyId,
  synonymLanguageConceptId = synonymLanguageConceptId
)

DatabaseConnector::executeSql(connection = conn, sql = sql)

# ── Fetch results: flag rows where target_concept_name is the canonical name ──
mapping <-
  DatabaseConnector::renderTranslateQuerySql(
    connection = conn,
    sql = "
      select s.*,
             case when c.concept_id is not null then 1 else null end as if_concept_name
      from @scratchDatabaseSchema.i_chap_mapped s
      left join @vocabularyDatabaseSchema.concept c
        on s.target_concept_id = c.concept_id
       and s.target_concept_name = c.concept_name
      order by s.concept_code, if_concept_name desc, s.target_concept_name
    ",
    vocabularyDatabaseSchema = vocabularyDatabaseSchema,
    scratchDatabaseSchema    = scratchDatabaseSchema,
    snakeCaseToCamelCase     = FALSE
  ) # canonical concept name rows sort before synonym rows

# filter by concept codes from file or by prefix regex
if (!is.null(conceptCodesFile) && file.exists(conceptCodesFile)) {
  codes_df <- readr::read_csv(conceptCodesFile, show_col_types = FALSE)
  mapping01 <- mapping %>%
    filter(concept_code %in% codes_df$concept_code)
} else {
  mapping01 <- mapping %>%
    filter(grepl(conceptCodePrefix, concept_code))
}

mapping02 <- mapping01
