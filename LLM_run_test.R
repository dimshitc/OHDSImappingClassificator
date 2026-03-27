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
  \"label\": \"equal\" or \"uphill\" or \"downhill\" or \"up&downhill\" or \"incorrect\",
  \"confidence\": \"high\" or \"moderate\" or \"low\"
}

Confidence definitions:
- high: classification is clear-cut; no meaningful alternative label is plausible.
- moderate: classification is likely correct but there are aspects that could be argued differently.
- low: borderline case; the classification required a judgment call and a different label is plausible.
"
client$set_system_prompt(systemPrompt)

prompt <-
  "Source: %s
  Target: %s"

# Adversarial re-check prompt: includes prior label to force explicit reconsideration
promptAdversarial <-
  "Source: %s
  Target: %s
  A previous classification assigned the label '%s' with %s confidence.
  Carefully reconsider. Apply all rules strictly and return your final label and confidence."


## ----------------------------
## 3) LLM call wrapper
## ----------------------------
call_llm <- function(prompt, model = "o3") {
  client$set_turns(list())

  out <- tryCatch(
    client$chat_structured(
      prompt,
      echo = "none",
      type = type_object(label = type_string(), confidence = type_string())
    ),
    error = function(e) {
      if (interactive()) {
        message("LLM error: ", e$message)
      }
      list(label = 'LLM error', confidence = NA_character_)   # <- return same structure
    }
  )

  allowed <- c("equal", "uphill", "downhill", "incorrect", "up&downhill")
  label <- out$label
  if (!label %in% allowed) {
    if (interactive()) message("Unexpected LLM label '", label, "' — defaulting to 'incorrect'")
    label <- "incorrect"
  }
  allowed_confidence <- c("high", "moderate", "low")
  confidence <- out$confidence %||% NA_character_
  if (!is.na(confidence) && !confidence %in% allowed_confidence) {
    if (interactive()) message("Unexpected confidence '", confidence, "' — setting to NA")
    confidence <- NA_character_
  }
  list(
    outcome = label,
    confidence = confidence,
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
## 4) Shared helper: derive mappingCons / mappingInc from mapping02
## ----------------------------
derive_cons_inc <- function(mapping02) {
  concept_flags <- mapping02 %>%
    group_by(concept_code) %>%
    summarise(
      n_distinct_valid = n_distinct(outcome[!is.na(outcome) &
                                              outcome != "skipped" &
                                              outcome != "incorrect"]),
      any_equal    = any(outcome == "equal",     na.rm = TRUE),
      any_incorrect = any(outcome == "incorrect", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(is_cons = (n_distinct_valid == 1) | any_equal)

  mappingCons <- mapping02 %>%
    filter(outcome != "skipped") %>%
    inner_join(concept_flags %>% filter(is_cons), by = "concept_code") %>%
    group_by(concept_code) %>%
    arrange(desc(if_concept_name), .by_group = TRUE) %>%
    slice(1) %>%
    mutate(outcome = ifelse(any_equal, "equal", outcome)) %>%
    ungroup() %>%
    select(-n_distinct_valid, -any_equal, -any_incorrect, -is_cons)

  mappingInc <- mapping02 %>%
    anti_join(concept_flags %>% filter(is_cons) %>% select(concept_code),
              by = "concept_code") %>%
    inner_join(concept_flags %>% select(concept_code, n_distinct_valid, any_incorrect),
               by = "concept_code") %>%
    group_by(concept_code) %>%
    filter(n_distinct_valid > 1 | (n_distinct_valid == 0 & any_incorrect)) %>%
    ungroup() %>%
    select(-n_distinct_valid, -any_incorrect)

  list(mappingCons = mappingCons, mappingInc = mappingInc)
}

## ----------------------------
## 5) Main function
## ----------------------------
classify_mappings <- function(
    mapping02,
    promptTemplate = prompt,
    model_primary = "o3",
    verbose = TRUE,
    drop_words = default_drop_words(),
    use_llm = TRUE,
    include_code = FALSE  # if TRUE, prepend concept_code to source in prompt
) {
  required <- c("concept_code", "source_norm_final", "target_concept_name", "if_concept_name")
  missing_cols <- setdiff(required, names(mapping02))
  if (length(missing_cols) > 0) {
    stop("mapping02 is missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  mapping02$outcome <- NA_character_
  mapping02$confidence <- NA_character_
  mapping02$decision_method <- NA_character_
  total_cost <- 0
  skip_concept <- NA_character_
  llm_cache <- list()  # cache: avoid duplicate LLM calls for identical (src, tgt) pairs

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
      mapping02$confidence[i] <- "high"
      mapping02$decision_method[i] <- "text_match"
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
      mapping02$confidence[i] <- NA_character_
      mapping02$decision_method[i] <- "no_match"
      next
    }


    ## Otherwise: call LLM (with cache)
    src_label <- if (isTRUE(include_code)) sprintf("%s: %s", mapping02$concept_code[i], src) else src
    cache_key <- paste(src, tgt, sep = "|||")
    if (!is.null(llm_cache[[cache_key]])) {
      res <- llm_cache[[cache_key]]
      mapping02$decision_method[i] <- "LLM (cached)"
    } else {
      prompt_str <- sprintf(promptTemplate, src_label, tgt)
      res <- call_llm(prompt_str, model_primary)
      llm_cache[[cache_key]] <- res
      mapping02$decision_method[i] <- "LLM"
    }
    mapping02$outcome[i] <- res$outcome
    mapping02$confidence[i] <- res$confidence
    total_cost <- total_cost + (res$cost %||% 0)

    if (res$outcome == "equal") {
      skip_concept <- current_code
      if (verbose) message(sprintf("concept_code %s marked equal — future rows skipped", current_code))
    }
  }

  derived <- derive_cons_inc(mapping02)

  list(
    mapping02   = mapping02,
    mappingCons = derived$mappingCons,
    mappingInc  = derived$mappingInc,
    total_cost  = total_cost
  )
}

## ----------------------------
## 6) Validation pass: re-check low/moderate confidence LLM rows
## ----------------------------
validate_uncertain <- function(
    results,
    promptTemplate             = prompt,
    promptAdversarialTemplate  = promptAdversarial,
    model                      = "o3",
    uncertain_confidence       = c("low", "moderate"),
    verbose                    = TRUE,
    include_code               = FALSE
) {
  mapping02  <- results$mapping02
  total_cost <- results$total_cost

  # Per-row audit columns (NA for rows not sent to validation)
  mapping02$outcome_step1    <- NA_character_
  mapping02$confidence_step1 <- NA_character_
  mapping02$outcome_step2    <- NA_character_
  mapping02$confidence_step2 <- NA_character_
  mapping02$outcome_step3    <- NA_character_
  mapping02$confidence_step3 <- NA_character_

  eligible_idx <- which(
    mapping02$confidence   %in% uncertain_confidence &
    mapping02$decision_method %in% c("LLM", "LLM (cached)")
  )

  if (length(eligible_idx) == 0) {
    if (verbose) message("validate_uncertain: no low/moderate confidence LLM rows — nothing to do.")
    return(results)
  }
  if (verbose) message(sprintf("validate_uncertain: re-checking %d row(s)...", length(eligible_idx)))

  conf_rank  <- c("low" = 1L, "moderate" = 2L, "high" = 3L)
  val_cache  <- list()
  mapping02$outcome_step1[eligible_idx]    <- mapping02$outcome[eligible_idx]
  mapping02$confidence_step1[eligible_idx] <- mapping02$confidence[eligible_idx]

  for (i in eligible_idx) {
    src    <- mapping02$source_norm_final[i]
    tgt    <- mapping02$target_concept_name[i]
    label1 <- mapping02$outcome[i]
    conf1  <- mapping02$confidence[i]
    src_label <- if (isTRUE(include_code)) sprintf("%s: %s", mapping02$concept_code[i], src) else src

    ## Call 2 — adversarial re-check
    key2 <- paste("adv", src, tgt, label1, conf1, sep = "|||")
    if (!is.null(val_cache[[key2]])) {
      res2 <- val_cache[[key2]]
    } else {
      prompt2 <- sprintf(promptAdversarialTemplate, src_label, tgt, label1, conf1)
      res2    <- call_llm(prompt2, model)
      val_cache[[key2]] <- res2
      total_cost <- total_cost + (res2$cost %||% 0)
    }
    label2 <- res2$outcome
    conf2  <- res2$confidence
    mapping02$outcome_step2[i]    <- label2
    mapping02$confidence_step2[i] <- conf2

    if (label1 == label2) {
      ## Agreement — keep label, upgrade to the highest confidence of the two
      best_conf <- names(which.max(conf_rank[c(conf1, conf2)]))
      mapping02$confidence[i]     <- best_conf
      mapping02$decision_method[i] <- "LLM (validated)"
      if (verbose) message(sprintf(
        "Row %d validated — '%s' confirmed (conf %s -> %s)", i, label1, conf1, best_conf
      ))
    } else {
      ## Disagreement — tiebreaker: neutral prompt (call 3)
      key3 <- paste("tb", src, tgt, sep = "|||")
      if (!is.null(val_cache[[key3]])) {
        res3 <- val_cache[[key3]]
      } else {
        prompt3    <- sprintf(promptTemplate, src_label, tgt)
        res3       <- call_llm(prompt3, model)
        val_cache[[key3]] <- res3
        total_cost <- total_cost + (res3$cost %||% 0)
      }
      label3 <- res3$outcome
      mapping02$outcome_step3[i]    <- label3
      mapping02$confidence_step3[i] <- res3$confidence

      votes       <- c(label1, label2, label3)
      vote_counts <- table(votes)
      top_count   <- max(vote_counts)

      if (top_count >= 2) {
        winner <- names(which.max(vote_counts))
        winner_confs <- c(
          if (label1 == winner) conf1         else NULL,
          if (label2 == winner) conf2         else NULL,
          if (label3 == winner) res3$confidence else NULL
        )
        best_conf <- names(which.max(conf_rank[winner_confs]))
        mapping02$outcome[i]        <- winner
        mapping02$confidence[i]     <- best_conf
        mapping02$decision_method[i] <- "LLM (tiebreak)"
        if (verbose) message(sprintf(
          "Row %d tiebreak [%s] -> '%s' (conf: %s)",
          i, paste(votes, collapse = ", "), winner, best_conf
        ))
      } else {
        ## All 3 differ — flag for manual review, keep original label
        mapping02$decision_method[i] <- "needs_review"
        if (verbose) message(sprintf(
          "Row %d — all 3 calls differ [%s], flagged needs_review",
          i, paste(votes, collapse = ", ")
        ))
      }
    }
  }

  derived <- derive_cons_inc(mapping02)
  list(
    mapping02   = mapping02,
    mappingCons = derived$mappingCons,
    mappingInc  = derived$mappingInc,
    total_cost  = total_cost
  )
}

## ============================================================
## RUN
## ============================================================
projName         <- "3G"
includeSourceCode <- FALSE  # TRUE: prepend ICD10CM code to source term in LLM prompt

g_codes      <- read.csv("results/dif3GH.csv") %>%
  filter(grepl("^G", concept_code)) %>%
  pull(concept_code) %>%
  unique()
mapping02_run <- mapping02 %>% filter(concept_code %in% g_codes)

results <- classify_mappings(mapping02_run, model_primary = "o3", include_code = includeSourceCode, verbose = TRUE)
#results <- classify_mappings(mapping02_run, use_llm = FALSE, verbose = TRUE) # run without LLM
results <- validate_uncertain(results, include_code = includeSourceCode, verbose = TRUE)
mapping02_run <- results$mapping02
mappingCons   <- results$mappingCons
mappingInc    <- results$mappingInc
results$total_cost

view_cols <- c("concept_code", "orig_source_name", "source_name", "source_norm_final",
               "target_concept_name",
               "outcome_step1", "confidence_step1",
               "outcome_step2", "confidence_step2",
               "outcome_step3", "confidence_step3",
               "outcome", "confidence", "decision_method")

View(mappingCons[, view_cols])
View(mappingInc[,  view_cols])

write.csv(mappingCons[, view_cols], sprintf("results/mapping_%s_Cons.csv", projName), row.names = FALSE)
write.csv(mappingInc[,  view_cols], sprintf("results/mapping_%s_Inc.csv",  projName), row.names = FALSE)
#write.csv(mappingNA[, c("concept_code", "orig_source_name", "source_name", "source_norm_final", "target_concept_name", "outcome", "decision_method")],
#         "mappingCDnoLLM_NA.csv", row.names = FALSE)
