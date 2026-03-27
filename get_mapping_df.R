suppressPackageStartupMessages({
  library(dplyr)
  library(DatabaseConnector)
  library(readr)
  library(SqlRender)
})

get_mapping_df <- function(
    connectionDetails,
    vocabularyDatabaseSchema = "vocabulary.v20260227",
    scratchDatabaseSchema    = "scratch.scratch_ddymshyt",
    sourceVocabularyId       = "ICD10CM",
    synonymLanguageConceptId = 4180186,   # English
    conceptCodePrefix        = "^(G|H)",  # regex to filter source concept codes
    projName                 = "run"      # informational; used in downstream file names
) {
  conn <- DatabaseConnector::connect(connectionDetails)
  on.exit(DatabaseConnector::disconnect(conn), add = TRUE)

  # ── Build scratch table ─────────────────────────────────────────────────────
  sql <- SqlRender::render(
    sql                      = readr::read_file("sql/get_mapping.sql"),
    vocabularyDatabaseSchema = vocabularyDatabaseSchema,
    scratchDatabaseSchema    = scratchDatabaseSchema,
    sourceVocabularyId       = sourceVocabularyId,
    synonymLanguageConceptId = synonymLanguageConceptId
  )
  DatabaseConnector::executeSql(connection = conn, sql = sql)

  # ── Fetch results ───────────────────────────────────────────────────────────
  mapping <- DatabaseConnector::renderTranslateQuerySql(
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
  )

  # ── Filter by prefix regex ─────────────────────────────────────────────────
  mapping %>% filter(grepl(conceptCodePrefix, concept_code))
}
