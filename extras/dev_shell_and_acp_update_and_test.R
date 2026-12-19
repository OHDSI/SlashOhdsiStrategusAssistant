hades_lib <- "/ai-agent/HadesProject/renv/library/linux-ubuntu-noble/R-4.6/x86_64-pc-linux-gnu"
slashOhdsiAcpClient_repo_local <-  "/ai-agent/slashOhdsiAcpClient"
slashOhdsiStrategusAssistant_repo_local <- "/ai-agent/slashOhdsiStrategusAssistant"

Sys.setenv(
  R_LIBS_USER = hades_lib,
  ACP_URL = "http://127.0.0.1:8765",
  ACP_TIMEOUT = "1800"
)
.libPaths(unique(c(hades_lib, .libPaths())))

## remotes::install_local(
##   slashOhdsiAcpClient_repo_local,
##   lib = hades_lib,
##   dependencies = FALSE,
##   upgrade = "never",
##   force = TRUE,
##   build = FALSE
## )

remotes::install_local(
  slashOhdsiStrategusAssistant_repo_local,
  lib = hades_lib,
  dependencies = FALSE,
  upgrade = "never",
  force = TRUE,
  build = FALSE
)

stopifnot(
  requireNamespace("slashOhdsiAcpClient", quietly = TRUE),
  requireNamespace("slashOhdsiStrategusAssistant", quietly = TRUE)
)

client <- slashOhdsiAcpClient::acp_client(check = TRUE)
print(client)

slashOhdsiStrategusAssistant::runStrategusIncidenceShell(
  outputDir = file.path("/tmp/demo-strategus-cohort-incidence"),
  aiSupport = "enabled",
  showBanner = FALSE,
  executionTableDisplay = "console"
)
