## ============================================================
## ICD10CM -> SNOMED Mapping Classifier (LLM-assisted)
## Copy-paste runnable script
## ============================================================

library(ellmer)

#set ellmer client
client <- chat_azure_openai(
  endpoint = gsub("/openai/deployments.*", "", keyring::key_get("genai_o3_endpoint")),
  api_version = "2024-12-01-preview",
  model = "o3",
  credentials = function() keyring::key_get("genai_api_gpt4_key")
)

suppressPackageStartupMessages({
  library(dplyr)
})

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x)) y else x

## ----------------------------
## 0) Pre-LLM equality heuristic (bag-of-words, remove prepositions)
## ----------------------------

# Keep this list conservative: mostly prepositions + common connectors.
# Add/remove words if you see false positives/negatives in your data.
default_drop_words <- function() {
  c(
    # articles / determiners
    "a","an","the",
    # prepositions
    "of","in","on","at","to","from","for","by","as",
    # common structural tokens that often don’t change meaning when removed
    "due"
  )
}

tokenize_terms <- function(x, drop_words) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(character(0))

  x <- tolower(x)

  # Replace punctuation with spaces (keep digits)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- trimws(x)
  if (!nzchar(x)) return(character(0))

  toks <- unlist(strsplit(x, "\\s+"), use.names = FALSE)

  # drop empty + drop stop/preposition words
  toks <- toks[nzchar(toks)]
  toks <- toks[!toks %in% drop_words]

  toks
}

# Compare as MULTISET (counts matter): sort tokens and compare vectors
# Create multiple normalized variants to handle "-" ambiguity
normalize_variants <- function(x) { #experimental to handle non-removable "-"
  if (is.null(x) || length(x) == 0 || is.na(x)) return(character(0))
  x <- tolower(x)

  # 0) Normalize common Unicode dashes to ASCII hyphen
  #    (covers - – — − etc.)
  x <- gsub("[\u2010\u2011\u2012\u2013\u2014\u2212]", "-", x, perl = TRUE)

  # 1) Existing variants
  v_space <- gsub("-", " ", x)   # iodine-deficiency -> iodine deficiency
  v_none  <- gsub("-", "",  x)   # non-toxic -> nontoxic

  # 2) NEW variant: collapse "non <word>" -> "non<word>"
  #    (helps when one side has "non toxic" and the other "nontoxic")
  collapse_non <- function(s) gsub("\\bnon\\s+([a-z0-9]+)\\b", "non\\1", s, perl = TRUE)

  v_space2 <- collapse_non(v_space)
  v_none2  <- collapse_non(v_none)
  v_orig2  <- collapse_non(x)

  unique(c(x, v_space, v_none, v_orig2, v_space2, v_none2))
}

tokenize_one <- function(x, drop_words) {
  x <- tolower(x)

  # Replace punctuation with spaces (keep digits). Hyphens already handled upstream.
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- trimws(x)
  if (!nzchar(x)) return(character(0))

  toks <- unlist(strsplit(x, "\\s+"), use.names = FALSE)
  toks <- toks[nzchar(toks)]
  toks <- toks[!toks %in% drop_words]
  toks
}

token_multisets <- function(x, drop_words) {
  vars <- normalize_variants(x)
  # return a list of sorted token vectors (multiset representation)
  lapply(vars, function(v) sort(tokenize_one(v, drop_words)))
}

equal_by_token_multiset <- function(a, b, drop_words) {
  A <- token_multisets(a, drop_words)
  B <- token_multisets(b, drop_words)

  # Be conservative: if *all* variants tokenize to empty on either side, don't auto-equal
  if (all(vapply(A, length, integer(1)) == 0)) return(FALSE)
  if (all(vapply(B, length, integer(1)) == 0)) return(FALSE)

  # TRUE if any variant pair matches exactly
  for (ta in A) {
    if (length(ta) == 0) next
    for (tb in B) {
      if (length(tb) == 0) next
      if (identical(ta, tb)) return(TRUE)
    }
  }
  FALSE
}

## ----------------------------
## 2) Prompt template
## ----------------------------
systemPrompt <- "
You are a clinical terminology expert working with OHDSI standardized vocabularies.

Your task is NOT to create mappings.
Your task is to CLASSIFY an existing ICD10CM → SNOMED mapping.

Return exactly one label:
equal | uphill | downhill | incorrect | up&downhill

Definitions:
- equal: same clinical condition (same symptoms/features) or if one concept is the only available subtype of another,
for example 'Clonic hemifacial spasm' equal to 'hemifacial spasm', because all hemifacial spasms are clonic
Chalcosis equal to Chalcosis of eye as Chalcosis is the eye condition by definition
- uphill: target is more general than source (source has clinically meaningful features absent in target).
- downhill: target is more specific than source (target adds clinically meaningful features absent in source).
- up&downhill: source has clinically meaningful features absent in target AND target adds other clinically meaningful features absent in source
- incorrect: different clinical conditions (different disorder family, different pathophysiology, or no clear semantic overlap).


Important interpretation rules:

1) Causal phrasing normalization:
   If ICD uses adjective forms such as 'hypertensive', 'diabetic', 'alcoholic', 'drug-induced', and SNOMED expresses this as 'due to' or 'caused by',
   treat this as equal unless SNOMED adds additional detail not implied by ICD.

2) Ontology structural expansion:
   If SNOMED restates a disorder using formal structure (e.g., 'inflammation of' instead of '~itis',
   e.g. appendicitis = inflammation of appendix, 'disorder of' instead of '~osis', reordered anatomy),
   and no new clinical meaning is added, classify as equal.

3) Synonyms and lexical normalization:
   kidney = renal
   heart attack = myocardial infarction
   Reordering words does not change meaning.

4) meaningful clinical information:
- nosological form
- body site
- laterality, severity, stage/grade, acuity (acute/chronic), etiology/cause
- named subtypes (classical, atypical, hemorrhagic, severe, etc.)

5) Use incorrect ONLY when the conditions represent clinically different diseases (different nosological forms).

Decision process:
- Same condition? → equal
- Same core condition but target drops detail? → uphill
- Same core condition but target adds detail? → downhill
- Same core condition but target adds detail but drops another? → up&downhill
- Different condition(source is not a subtype of target, and target is not a subtype of source) ? → incorrect

Output Format:
Provide your response in a single JSON object. Do not include any text outside of the JSON.
JSON
{
  \"label\": \"equal\" or \"uphill\" or \"downhill\" or \"up&downhill\" or \"incorrect\"
}
"
client$set_system_prompt(systemPrompt)

prompt <-
  "Source: %s
  Target: %s"


## ----------------------------
## 3) LLM call wrapper
## ----------------------------
call_llm <- function(prompt, model = "o3") {
  client$set_turns(list())

  out <- tryCatch(
    client$chat_structured(
      prompt,
      echo = "none",
      type = type_object(label = type_string())
    ),
    error = function(e) {
      if (interactive()) {
        message("LLM error: ", e$message)
      }
      list(label = 'LLM error')   # <- return same structure
    }
  )

  list(
    outcome = out$label,
    cost = client$get_cost() %||% 0
  )
}

#try catch example
# resp <- tryCatch(
#   Helios::getLlmResponse(prompt = prompt, model = model),
#   error = function(e) {
#     structure("LLM error", cost = 0)
#   }
# )

## ----------------------------
## 5) Main function
## ----------------------------
classify_mappings <- function(
    mapping02,
    promptTemplate = prompt,
    model_primary = "o3",
    verbose = TRUE,
    drop_words = default_drop_words(),   # <--- NEW: configure the “prepositions/stopwords” here
    use_llm = TRUE              # NEW: turn LLM on/off
) {
  required <- c("concept_code", "source_norm_final", "target_concept_name", "if_concept_name")
  missing_cols <- setdiff(required, names(mapping02))
  if (length(missing_cols) > 0) {
    stop("mapping02 is missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  mapping02$outcome <- NA_character_
  mapping02$decision_method <- NA_character_  # NEW
  total_cost <- 0
  skip_concept <- NA_character_

  for (i in seq_len(nrow(mapping02))) {
    current_code <- mapping02$concept_code[i]

    # Skip logic: after 'equal' within the same concept_code
    if (!is.na(skip_concept) && identical(current_code, skip_concept)) {
      mapping02$outcome[i] <- "skipped"
      if (verbose) message(sprintf("Skipping row %d (concept_code %s already equal)", i, current_code))
      next
    }

    src <- mapping02$source_norm_final[i]
    tgt <- mapping02$target_concept_name[i]

    ## ----------------------------
    ## NEW: Pre-LLM equality check (ONLY sets equal)
    ## ----------------------------
    if (equal_by_token_multiset(src, tgt, drop_words = drop_words)) {
      mapping02$outcome[i] <- "equal"
      mapping02$decision_method[i] <- "text_match"  # NEW
      skip_concept <- current_code
      if (verbose) {
        message(sprintf(
          "Row %d auto-marked equal by token-match — concept_code %s (LLM skipped)",
          i, current_code
        ))
      }
      next
    }


    # If LLM is disabled, stop here (no classification for non-matches)
    if (!isTRUE(use_llm)) {
      mapping02$outcome[i] <- NA_character_
      mapping02$decision_method[i] <- "no_match"
      next
    }


    ## Otherwise: call LLM
    prompt <- sprintf(promptTemplate, src, tgt)
    res <- call_llm(prompt, model_primary)

    mapping02$outcome[i] <- res$outcome
    mapping02$decision_method[i] <- "LLM"  # NEW
    total_cost <- total_cost + (res$cost %||% 0)

    if (res$outcome == "equal") {
      skip_concept <- current_code
      if (verbose) message(sprintf("concept_code %s marked equal — future rows skipped", current_code))
    }
  }

  concept_flags <- mapping02 %>%
    group_by(concept_code) %>%
    summarise(
      n_distinct_valid = n_distinct(outcome[!is.na(outcome) &
                                              outcome != "skipped" &
                                              outcome != "incorrect"]),
      any_equal = any(outcome == "equal", na.rm = TRUE),
      any_incorrect = any(outcome == "incorrect", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      is_cons = (n_distinct_valid == 1) | any_equal
    )

  mappingCons <- mapping02 %>%
    # optional safety: ensure skipped never gets into outputs
    filter(outcome != "skipped") %>%
    inner_join(concept_flags %>% filter(is_cons), by = "concept_code") %>%
    group_by(concept_code) %>%
    # pick the preferred row (if_concept_name == 1); tie-breaker keeps first row deterministically
    arrange(desc(if_concept_name), .by_group = TRUE) %>%
    slice(1) %>%
    # override outcome if ANY equal existed in that concept_code
    mutate(
      outcome = ifelse(any_equal, "equal", outcome)
      #, decision_method = ifelse(any_equal & outcome == "equal" & decision_method != "text_match" & decision_method != "LLM",
      #                        decision_method, decision_method)
    ) %>%
    ungroup() %>%
    # concept_flags columns are not needed in final export (optional)
    select(-n_distinct_valid, -any_equal, -any_incorrect, -is_cons)

  mappingInc <- mapping02 %>%
    anti_join(concept_flags %>% filter(is_cons) %>% select(concept_code),
              by = "concept_code") %>%
    inner_join(concept_flags %>% select(concept_code, n_distinct_valid, any_incorrect),
               by = "concept_code") %>%
    group_by(concept_code) %>%
    filter(
      n_distinct_valid > 1 |
        (n_distinct_valid == 0 & any_incorrect)
    ) %>%
    ungroup() %>%
    select(-n_distinct_valid, -any_incorrect)
  #
  # mappingNA <- mapping02 %>%
  #   group_by(concept_code) %>%
  #   summarise(
  #     all_na = all(is.na(outcome)),
  #     .groups = "drop"
  #   ) %>%
  #   filter(all_na) %>%
  #   select(concept_code) %>%
  #   inner_join(mapping02, by = "concept_code") %>%
  #   filter(if_concept_name == 1) %>%
  #   ungroup()

  list(
    mapping02 = mapping02,
    mappingCons = mappingCons,
    mappingInc = mappingInc,
    # mappingNA = mappingNA,
    total_cost = total_cost
  )
}

## ============================================================
## RUN
## ============================================================

results <- classify_mappings(mapping02, model_primary = "o3", verbose = TRUE)
#results <- classify_mappings(mapping02, use_llm = FALSE, verbose = TRUE) # run without LLM
mapping02   <- results$mapping02
mappingCons <- results$mappingCons
mappingInc  <- results$mappingInc
mappingNA <-results$mappingNA
results$total_cost

  View(mappingCons[, c("concept_code", "orig_source_name", "source_norm_final", "target_concept_name", "outcome", "decision_method")])
View(mappingInc[, c("concept_code", "orig_source_name","source_norm_final", "target_concept_name", "outcome", "decision_method")])

write.csv(mappingCons[, c("concept_code", "orig_source_name", "source_norm_final", "target_concept_name", "outcome", "decision_method")],
          "mappingGH_Consv2.csv", row.names = FALSE)
write.csv(mappingInc[, c("concept_code", "orig_source_name", "source_norm_final", "target_concept_name", "outcome", "decision_method")],
          "mappingCDGH_Incv2.csv", row.names = FALSE)
#write.csv(mappingNA[, c("concept_code", "orig_source_name", "source_norm_final", "target_concept_name", "outcome", "decision_method")],
#         "mappingCDnoLLM_NA.csv", row.names = FALSE)
