library(dplyr)
library(DatabaseConnector)

conn <- connect(connectionDetails)

#get table with source to concept mapping with synonyms of target concept
#to parameterise in a futuure
mapping <-
  DatabaseConnector::renderTranslateQuerySql(connection = conn,
                                             "select s.*, case when c.concept_id is not null then 1 else null end as if_concept_name from scratch.scratch_ddymshyt.i_chap_map_no_eq s
left join vocabulary.v20250827.concept c on target_concept_id = c.concept_id and target_concept_name = c.concept_name
order by s.concept_code, if_concept_name desc, target_concept_name"  ) #concept name should go before synonym name, as search will start from it

#mapping01 <-head(mapping, 20000)

#get random codes
set.seed(42)

codes_200 <- mapping %>%
  distinct(concept_code) %>%
  slice_sample(n = 200)

mapping02 <- mapping %>%
  semi_join(codes_200, by = "concept_code") %>%
  arrange(concept_code, desc(if_concept_name))

#codes <- c(
#  "F51.09",
#  "F52.8",
#  "F60.8",
#  "F60.89"
#)



#mapping02 <- mapping %>%  filter(concept_code =="I83.813")

#mapping02 <- tail (mapping,200)

#mapping02 <- mapping %>%  filter(concept_code %in% codes)
