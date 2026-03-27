## ============================================================
## LLM_client.R
## Creates the ellmer Azure OpenAI client object.
## Source this file once; the `client` object is used by
## classify_mappings() and validate_uncertain() as an explicit
## parameter.
## ============================================================

library(ellmer)

client <- chat_azure_openai(
  endpoint    = gsub("/openai/deployments.*", "", keyring::key_get("genai_o3_endpoint")),
  api_version = "2024-12-01-preview",
  model       = "o3",
  credentials = function() keyring::key_get("genai_api_gpt4_key")
)
