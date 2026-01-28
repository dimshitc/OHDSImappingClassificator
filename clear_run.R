#get source table
library(dplyr)

# codes <- c(
#   "I08.1","I08.2","I08.3","I09.81",
#   "I12","I12.0","I12.9",
#   "I13.0","I13.1","I13.10","I13.11","I13.2",
#   "I21.09","I21.19","I21.21","I21.29","I21.A","I21.B",
#   "I22","I22.0","I22.1","I22.9",
#   "I24.1","I24.81",
#   "I25.1","I25.11","I25.4",
#   "I25.810","I25.811","I25.812"
# )
#
# names <-c ('hypertensive heart and chronic kidney disease without heart failure',
#            'st elevation stemi myocardial infarction of other sites',
#            'st elevation stemi myocardial infarction involving other sites',
#            'other type of myocardial infarction',
#            'myocardial infarction type 2',
#            'atherosclerotic heart disease of native coronary artery with unspecified angina pectoris',
#            'atherosclerosis of coronary artery bypass graft s without angina pectoris',
#            'chronic coronary microvascular dysfunction',
#            'pulmonary embolism without acute cor pulmonale'
# )

#mapping02 <- mapping %>%  filter(concept_code =="I83.813")

#mapping02 <- tail (mapping,200)

#mapping02 <- mapping %>%  filter(tolower(concept_name) %in% names)

#mapping02 <-mapping




## ============================================================
## ICD10CM -> SNOMED Mapping Classifier (LLM-assisted)
## Copy-paste runnable script
##
## Requirements:
##   - mapping02 data.frame in memory with columns:
##       concept_code, concept_name, target_concept_name, if_concept_name
##     (optional: concept_id, target_concept_id)
##   - Helios::getLlmResponse() available (your environment)
##
## Outputs:
##   - mapping02$outcome (equal|uphill|downhill|incorrect|skipped)
##   - mappingCons (1 row per concept_code per your rules)
##   - mappingInc (all rows for inconsistent concept_code)
##   - total_cost
## ============================================================


########


suppressPackageStartupMessages({
  library(dplyr)
})

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x)) y else x



## ----------------------------
## 2) Prompt template
## ----------------------------
default_prompt_template <- function() {
  "
You are a clinical terminology expert working with OHDSI standardized vocabularies.

Your task is NOT to create mappings.
Your task is to CLASSIFY an existing ICD10CM → SNOMED mapping.

Return exactly one label:
equal | uphill | downhill | incorrect

Definitions:
- equal: same clinical condition (same symptoms/features) allowing removal of non-essential qualifiers
- uphill: target is more general than source (source has meaningful features absent in target)
- downhill: target is more specific than source (target adds meaningful features absent in source)
- incorrect: different clinical conditions

Mapping rules:
- disorders/diseases of is equal to disease/disorder of, as target disorder of still describes a category
- Ignore: unspecified, NOS/NEC, uncomplicated, unknown, initial/subsequent encounter, place of occurrence,
  classified elsewhere, other forms of/ other types of / other — unless a suitable target exists
  - for example, if disorder of other sites of X is equal to disorder of X, X with unspecified severity is equal to X, etc
  - if the source term is <X of specific type or X unspecified> it's equal to <X>, for example
  <Hypertensive chronic kidney disease with stage 1 through stage 4 chronic kidney disease, or unspecified chronic kidney disease>	is equal to	<Chronic kidney disease due to hypertension>
- Meaningful: body site (except the other part of), laterality (bilateral not equal not stated), severity, stage, acuity (acute/chronic), etiology/cause, named subtypes (classical, atypical, hemorrhagic, severe, etc.)
- Absence of a clinical fact in the source is equivalent to if not mentioned (do not assume negation), for example
<hypertensive heart and chronic kidney disease without heart failure> is equal to	<hypertensive heart and chronic kidney disease>
again X without Y is not uphil to X but equal to X, for example
Pulmonary embolism without acute cor pulmonale is equal to Pulmonary embolism
unsecified or other rule as well:
unspecified or other X is equal to X

Source (ICD10CM):
Name: %s

Target (SNOMED):
Name: %s
"
}

## ----------------------------
## 3) LLM call wrapper
## ----------------------------
call_llm <- function(prompt, model = "o3") {
  resp <- tryCatch(
    Helios::getLlmResponse(prompt = prompt, model = model),
    error = function(e) {
      structure("LLM error", cost = 0)
    }
  )
  outcome <- trimws(as.character(resp))
  # enforce allowed outputs
  allowed <- c("equal", "uphill", "downhill", "incorrect")
  if (!outcome %in% allowed) {
    # try to salvage if model returned extra text
    m <- regmatches(outcome, regexpr("(equal|uphill|downhill|incorrect)", outcome, ignore.case = TRUE))
    m <- tolower(m)
    if (length(m) == 1 && m %in% allowed) outcome <- m else outcome <- "incorrect"
  }

  list(
    outcome = outcome,
    cost = attr(resp, "cost") %||% 0
  )
}

## ----------------------------
## 5) Main function
## ----------------------------
classify_mappings <- function(
    mapping02,
    promptTemplate = default_prompt_template(),
    model_primary = "o3",
    verbose = TRUE
) {
  required <- c("concept_code", "source_norm_final", "target_concept_name", "if_concept_name")
  missing_cols <- setdiff(required, names(mapping02))
  if (length(missing_cols) > 0) {
    stop("mapping02 is missing required columns: ", paste(missing_cols, collapse = ", "))
  }


  # Initialize outcome fresh
  mapping02$outcome <- NA_character_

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

    prompt <- sprintf(
      promptTemplate,
      mapping02$source_norm_final[i],
      mapping02$target_concept_name[i]
    )

    res <- call_llm(prompt, model_primary)
    mapping02$outcome[i] <- res$outcome
    total_cost <- total_cost + (res$cost %||% 0)

    if (res$outcome == "equal") {
      skip_concept <- current_code
      if (verbose) message(sprintf("concept_code %s marked equal — future rows skipped", current_code))
    }
  }

  library(dplyr)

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
    inner_join(concept_flags %>% filter(is_cons), by = "concept_code") %>%
    filter(if_concept_name == 1) %>%
    ungroup()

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

  list(
    mapping02 = mapping02,
    mappingCons = mappingCons,
    mappingInc = mappingInc,
    total_cost = total_cost
  )
}

## ============================================================
## RUN
## ============================================================

# Example:
results <- classify_mappings(mapping02, model_primary = "o3", verbose = TRUE)
mapping02   <- results$mapping02
mappingCons <- results$mappingCons
mappingInc  <- results$mappingInc
results$total_cost

#suggested rule: for 'Inc' take the value of the concept_name
# fixes needed:
# wrong clean up / parsing
#Rheumatic tricuspid valve stenosis -> rheumatic tricuspid valve ste is

#maybe not needed!
# to add to the prompt: if target always has property of the source or vice versa, this mapping is equal
# for example hypertensive chronic kidney disease -> hypertensive renal disease should be equal, since hypertensive renal disease is always chronic
#add synonyms
#hypertensive chronic kidney disease with stage 5 chronic kidney disease or end stage renal disease
# hypertensive renal failure
# uphill

#still something wrong with negation


View(mappingCons[, c("concept_code", "orig_source_name", "source_norm_final", "target_concept_name", "outcome")])
View(mappingInc[, c("concept_code", "orig_source_name","source_norm_final", "target_concept_name", "outcome")])

write.csv(mappingCons[, c("concept_code", "orig_source_name", "source_norm_final", "target_concept_name", "outcome")], 'mappingG_Cons_rand200.csv', row.names = FALSE)
write.csv(mappingInc[, c("concept_code", "orig_source_name", "source_norm_final", "target_concept_name", "outcome")], 'mapping_G_rand200.csv', row.names = FALSE)
