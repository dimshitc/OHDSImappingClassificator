library(dplyr)
library(stringr)

test <-mapping02 %>%
  filter(str_starts(concept_code, "G04.3"))

#backing up tables and they will be used in the next run
mapping02GHv1 <-mapping02
resultsGHv1 <-results

mapping02GHv2 <-mapping02
resultsGHv2 <-results

#compare old and new results
mappingConsGHv1 <- resultsGHv1$mappingCons
mappingConsGHv2 <- resultsGHv2$mappingCons


library(dplyr)
dif <-
  mappingConsGHv1 %>%
  inner_join(
    mappingCons %>%
      select(concept_code, outcome_b = outcome),
    by = "concept_code"
  ) %>%
  filter(outcome != outcome_b)

View(dif)

write.csv(dif,
          "difGH.csv", row.names = FALSE)

#open the file
shell.exec("difGH.csv")

# 3 tables join

library(dplyr)

C <- mappingCons   %>% select(concept_code, source_norm_final, target_concept_name, outcome_A = outcome)
A <- mappingConsGHv1 %>% select(concept_code, outcome_B = outcome)
B <- mappingConsGHv2 %>% select(concept_code, outcome_C = outcome)

dif3GF <- A %>%
  full_join(B, by = "concept_code") %>%
  full_join(C, by = "concept_code") %>%
  # keep only rows where any outcome differs across the three (treat NA as a real value)
  filter(
    coalesce(outcome_A, "__NA__") != coalesce(outcome_B, "__NA__") |
      coalesce(outcome_A, "__NA__") != coalesce(outcome_C, "__NA__") |
      coalesce(outcome_B, "__NA__") != coalesce(outcome_C, "__NA__")
  ) %>%
  select(concept_code, source_norm_final, target_concept_name, outcome_A, outcome_B, outcome_C)

write.csv(dif3GF,
          "dif3GH.csv", row.names = FALSE)

#open the file
shell.exec("dif3GH.csv")


library(dplyr)

C <- mappingCons   %>% select(concept_code,
                                source_norm_final_C = source_norm_final,
                                target_concept_name_C = target_concept_name,
                                outcome_C = outcome)

A <- mappingConsGHv1 %>% select(concept_code,
                                source_norm_final_A = source_norm_final,
                                target_concept_name_A = target_concept_name,
                                outcome_A = outcome)

B <- mappingConsGHv2 %>% select(concept_code,
                                source_norm_final_B = source_norm_final,
                                target_concept_name_B = target_concept_name,
                                outcome_B = outcome)

library(sqldf)

dif3GF <- sqldf("
select a.concept_code, a.source_norm_final, a.target_concept_name, a.outcome, b.outcome, c.outcome
from mappingConsGHv1 A, mappingConsGHv2 B, mappingCons C
where a.concept_code = b.concept_code and a.concept_code = c.concept_code
and a.outcome != b.outcome or a.outcome != c.outcome or b.outcome !=c.outcome
")
