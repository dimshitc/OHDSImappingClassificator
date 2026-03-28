-- SqlRender parameters:
--   @vocabularyDatabaseSchema  e.g. vocabulary.v20260227
--   @scratchDatabaseSchema     e.g. scratch.scratch_ddymshyt
--   @sourceVocabularyId        e.g. ICD10CM
--   @synonymLanguageConceptId  e.g. 4180186 (English synonyms)

drop table if exists @scratchDatabaseSchema.i_chap_mapped
;
-- source -> standard concept mappings with target concept synonyms
create table @scratchDatabaseSchema.i_chap_mapped as
with
map_to_cncp as (
  select * from (
    select
      c.concept_id,
      c.concept_class_id,
      c.concept_code,
      c.concept_name,
      c2.concept_id   as target_concept_id,
      c2.concept_code as target_concept_code,
      c2.concept_name as target_concept_name,
      count(1) over (partition by c.concept_id) as cnt
    from @vocabularyDatabaseSchema.concept c
    join @vocabularyDatabaseSchema.concept_relationship cr
      on c.concept_id = cr.concept_id_1
     and cr.relationship_id = 'Maps to'
    join @vocabularyDatabaseSchema.concept c2
      on cr.concept_id_2 = c2.concept_id
    where c.vocabulary_id = '@sourceVocabularyId'
  ) a
  where cnt = 1  -- only 1-to-1 source->target mappings
)
,
orii_map as (
  select * from map_to_cncp
  union
  -- add English synonyms of the target concept as additional candidate rows
  select distinct
    c.concept_id,
    c.concept_class_id,
    c.concept_code,
    c.concept_name,
    c2.concept_id   as target_concept_id,
    c2.concept_code as target_concept_code,
    replace(replace(s.concept_synonym_name, ' (disorder)', ''), '(finding)', '') as target_concept_name,
    1 as cnt
  from @vocabularyDatabaseSchema.concept c
  join @vocabularyDatabaseSchema.concept_relationship cr
    on c.concept_id = cr.concept_id_1
   and cr.relationship_id = 'Maps to'
  join @vocabularyDatabaseSchema.concept c2
    on cr.concept_id_2 = c2.concept_id
  join @vocabularyDatabaseSchema.concept_synonym s
    on s.concept_id = c2.concept_id
   and s.language_concept_id = @synonymLanguageConceptId
  where c.vocabulary_id = '@sourceVocabularyId'
    and c.concept_id in (select concept_id from map_to_cncp)
  order by concept_code
)
select
  concept_id,
  concept_class_id,
  concept_code,
  concept_name as orig_source_name,  -- unmodified vocabulary name (for QA)
  case
    when concept_name like '% and %'
     and not (
           -- keep "and" when name contains both/combined (genuine AND concept)
           -- exception: H26.06 (Combined forms of infantile and juvenile cataract)
           (lower(concept_name) rlike 'both|combined|mixed' and concept_code not like 'H26.06%' and concept_code not in ('T50.A2','42.5'))
        or concept_code in ('J35.03','N70.03','N70.13','N70.93','N83.33','N83.53','T40.71','T67.01','T83.59')
        or lower(concept_name) like '%heart and chronic kidney%'
     )
    then replace(concept_name, ' and ', ' or ')
    else concept_name
  end as source_name,               -- working name fed to LLM normalization (and->or applied)
  target_concept_id,
  target_concept_code,
  target_concept_name
from orii_map
;

