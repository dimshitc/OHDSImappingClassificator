suppressPackageStartupMessages({
  library(dplyr)
})

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x)) y else x

## ----------------------------
## 0) Gate pattern (ONLY decides whether to normalize)
## ----------------------------
needs_norm_pattern <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  # simple + reliable (edit terms if needed)
  grepl(
    "\\bunspecified\\b|\\bother\\b|\\bnonspecific\\b|\\buncomplicated\\b|\\bwithout\\b|not otherwise specified|not elsewhere classified|not mentioned|unspecified site|other specified|other and unspecified|other forms of|other type|disorders|diseases",
    x,
    ignore.case = TRUE,
    perl = TRUE
  )
}

## ----------------------------
## 1) Prompt template
## ----------------------------
normalization_prompt_template <- function() {
  "
You are a clinical terminology expert.

Task: produce a NORMALIZED clinical concept name.

You MUST REMOVE (delete them, do not restate):
- unspecified, NOS, NEC, not mentioned
- other, other specified, other and unspecified, other forms of, other type of
- uncomplicated
- unspecified site, of other sites, of other and unspecified parts
- 'other parts of' (remove it)
- 'other specific'
- 'in diseases classified elsewhere'
- 'without X' (remove the whole 'without ...' part; keep only the main condition) but, if negation can be replaced by medical term, replace it,
for example 'insomnia not due to a substance or known physiological condition' -> 'Non-organic insomnia',
'Sexual dysfunction not due to a substance or known physiological condition -> 'Non-organic (psychogenic) sexual dysfunction'
- disorders/diseases is equal to disease/disorder as target concept disorder also describes a category
DO not turn 'or' into 'and', keep conditions after OR, if they are meaningful, for example
'Myasthenia gravis or other myoneural disorder' is broader than just 'Myasthenia gravis', you need to turn it into 'Myasthenia gravis or myoneural disorder'
'Other transient cerebral ischemic attacks or related syndromes' should be turned into 'Transient cerebral ischemic attacks or related syndromes'

You MUST KEEP meaningful clinical information:
- body site (except 'other parts of')
- laterality, severity, stage/grade, acuity (acute/chronic), etiology/cause
- named subtypes (classical, atypical, hemorrhagic, severe, etc.)


Output requirements:
- Return ONLY the normalized name (one line)
- No explanation

Original concept name:
%s
"
}

## ----------------------------
## 2) LLM normalization call (ellmer)
## ----------------------------
call_llm_normalize <- function(orig_source_name, client, model = "o3") {
  prompt <- sprintf(normalization_prompt_template(), orig_source_name)

  client$set_turns(list())
  client$set_system_prompt("You are a clinical terminology expert. Follow the task instructions precisely.")

  resp <- tryCatch(
    client$chat(prompt, echo = "none"),
    error = function(e) {
      message("LLM normalization ERROR for: ", orig_source_name)
      message("  -> ", conditionMessage(e))
      return(NULL)
    }
  )

  if (is.null(resp)) {
    return(list(normalized = NA_character_, cost = 0))
  }

  norm <- trimws(as.character(resp))
  if (!nzchar(norm)) norm <- NA_character_

  list(
    normalized = norm,
    cost       = client$get_cost() %||% 0
  )
}

## ============================================================
## STEP 1: Create norm_df (distinct concept_id + name; LLM only if pattern)
## ============================================================
make_norm_df <- function(mapping02, client, model_normalization = "o3", verbose = TRUE) {

  required <- c("concept_id", "source_name")
  missing_cols <- setdiff(required, names(mapping02))
  if (length(missing_cols) > 0) {
    stop("mapping02 is missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  norm_df <- mapping02 %>%
    distinct(concept_id, source_name) %>%
    mutate(
      needs_norm = needs_norm_pattern(source_name),
      source_norm = NA_character_,
      norm_cost = 0
    )

  idx <- which(norm_df$needs_norm)

  if (verbose) {
    message(sprintf("Distinct names: %d", nrow(norm_df)))
    message(sprintf("Names matching pattern (will call LLM): %d", length(idx)))
  }

  total_cost <- 0

  for (k in idx) {
    if (verbose) message(sprintf("Normalizing [%d/%d] concept_id=%s", k, nrow(norm_df), norm_df$concept_id[k]))
    res <- call_llm_normalize(norm_df$source_name[k], client = client, model = model_normalization)
    norm_df$source_norm[k] <- res$normalized
    norm_df$norm_cost[k] <- res$cost %||% 0
    total_cost <- total_cost + (res$cost %||% 0)
  }

  attr(norm_df, "total_cost") <- total_cost
  norm_df
}

## ============================================================
## STEP 1+2 combined: normalize and join back
## ============================================================
normalize_source_names <- function(mapping02, client, model_normalization = "o3", verbose = TRUE) {
  norm_df <- make_norm_df(mapping02, client = client, model_normalization = model_normalization, verbose = verbose)

  result <- mapping02 %>%
    left_join(norm_df %>% select(concept_id, source_norm), by = "concept_id") %>%
    mutate(source_norm_final = coalesce(source_norm, source_name))

  if (verbose) {
    message(sprintf("Normalization cost: $%.4f", attr(norm_df, "total_cost") %||% 0))
  }
  result
}

