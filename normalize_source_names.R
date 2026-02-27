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
## 2) LLM normalization call (GPT-4o)
## ----------------------------
call_llm_normalize <- function(orig_source_name, model = "GPT-4o") {
  prompt <- sprintf(normalization_prompt_template(), orig_source_name)

  resp <- tryCatch(
    Helios::getLlmResponse(prompt = prompt, model = model),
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
    cost = attr(resp, "cost") %||% 0
  )
}

## ============================================================
## STEP 1: Create norm_df (distinct concept_id + name; LLM only if pattern)
## ============================================================
make_norm_df <- function(mapping02, model_normalization = "GPT-4o", verbose = TRUE) {

  # require concept_id + orig_source_name per your ask
  required <- c("concept_id", "orig_source_name")
  missing_cols <- setdiff(required, names(mapping02))
  if (length(missing_cols) > 0) {
    stop("mapping02 is missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  norm_df <- mapping02 %>%
    distinct(concept_id, orig_source_name) %>%
    mutate(
      needs_norm = needs_norm_pattern(orig_source_name),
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
    res <- call_llm_normalize(norm_df$orig_source_name[k], model = model_normalization)
    norm_df$source_norm[k] <- res$normalized
    norm_df$norm_cost[k] <- res$cost %||% 0
    total_cost <- total_cost + (res$cost %||% 0)
  }

  attr(norm_df, "total_cost") <- total_cost
  norm_df
}

norm_df <- make_norm_df(mapping02, model_normalization = "GPT-4o", verbose = TRUE)

## Inspect:
# View(norm_df)
# sum(norm_df$needs_norm, na.rm = TRUE)
# head(norm_df %>% filter(needs_norm), 20)

## ============================================================
## STEP 2: Join back + coalesce(source_norm, orig_source_name)
## ============================================================
mapping02_joined <- mapping02 %>%
  left_join(norm_df %>% select(concept_id, source_norm), by = "concept_id") %>%
  mutate(
    source_norm_final = coalesce(source_norm, orig_source_name)
  )

mapping02 <- mapping02 %>%
  left_join(norm_df %>% select(concept_id, source_norm), by = "concept_id") %>%
  mutate(
    source_norm_final = coalesce(source_norm, orig_source_name)
  )

## Inspect:
# View(mapping02_joined)
# head(mapping02_joined %>% select(concept_id, orig_source_name, source_norm, source_norm_final), 50)

## Optional: total normalization cost
attr(norm_df, "total_cost")

#View(mapping02[, c("concept_code","orig_source_name","source_norm_final" )])

#test result
#library(dplyr)

#res <-mapping02 %>%
#  distinct(orig_source_name, source_norm_final)

#test set of
#mapping02<-head (mapping02_joined, 200)

#normNamesGH <-mapping02

# library(dplyr)
# library(stringr)
#
# testOR<-mapping02 %>%
#   filter(
#     str_detect(orig_source_name, regex("\\s*or\\s", ignore_case = TRUE)),
#     str_detect(source_norm_final, regex("\\s*or\\s", ignore_case = TRUE))
#   ) %>%
#   select(orig_source_name, source_norm_final)

