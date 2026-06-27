# ============================================================
# 00_paths.R
# RGPH4 - caminhos centrais do projeto
# ============================================================
# Este arquivo evita caminhos fixos espalhados pelos scripts.
# Mantem nomes antigos como aliases durante a reorganizacao.
# ============================================================

normalizar_caminho_rgph4 <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

primeiro_existente_rgph4 <- function(...) {
  candidatos <- unlist(list(...), use.names = FALSE)
  candidatos <- candidatos[!is.na(candidatos) & nzchar(candidatos)]
  candidatos_norm <- normalizar_caminho_rgph4(candidatos)
  existentes <- candidatos_norm[file.exists(candidatos_norm) | dir.exists(candidatos_norm)]
  if (length(existentes) > 0) return(existentes[1])
  if (length(candidatos_norm) > 0) return(candidatos_norm[1])
  NA_character_
}

primeira_pasta_por_padrao_rgph4 <- function(parent, pattern, recursive = FALSE) {
  if (!dir.exists(parent)) return(NA_character_)
  dirs <- list.dirs(parent, recursive = recursive, full.names = TRUE)
  dirs <- dirs[dirs != normalizar_caminho_rgph4(parent)]
  achados <- dirs[grepl(pattern, basename(dirs), ignore.case = TRUE)]
  if (length(achados) > 0) return(normalizar_caminho_rgph4(achados[1]))
  NA_character_
}

pasta_com_arquivo_rgph4 <- function(parent, filename) {
  if (!dir.exists(parent)) return(NA_character_)
  arquivos <- list.files(parent, pattern = paste0("^", filename, "$"), recursive = TRUE, full.names = TRUE)
  if (length(arquivos) > 0) return(normalizar_caminho_rgph4(dirname(arquivos[1])))
  NA_character_
}

detectar_raiz_rgph4 <- function() {
  candidatos <- c(
    Sys.getenv("RGPH4_DIR_RAIZ", unset = ""),
    "C:/Analise de Dados",
    getwd()
  )

  atual <- normalizar_caminho_rgph4(getwd())
  for (i in seq_len(8)) {
    candidatos <- c(candidatos, atual)
    atual <- dirname(atual)
  }

  candidatos <- unique(normalizar_caminho_rgph4(candidatos[nzchar(candidatos)]))

  pontuar <- function(p) {
    pontos <- 0
    if (dir.exists(p)) pontos <- pontos + 1
    if (dir.exists(file.path(p, "Scripts"))) pontos <- pontos + 3
    if (dir.exists(file.path(p, "referencias"))) pontos <- pontos + 4
    if (dir.exists(file.path(p, "Outputs"))) pontos <- pontos + 3
    if (file.exists(file.path(p, "Analise de Dados.Rproj"))) pontos <- pontos + 3
    if (!is.na(pasta_com_arquivo_rgph4(file.path(p, "Scripts"), "00_paths.R"))) pontos <- pontos + 5
    pontos
  }

  pontuacao <- vapply(candidatos, pontuar, numeric(1))
  candidatos_validos <- candidatos[pontuacao == max(pontuacao) & pontuacao > 0]
  if (length(candidatos_validos) > 0) return(candidatos_validos[1])

  normalizar_caminho_rgph4("C:/Analise de Dados")
}

DIR_RAIZ <- detectar_raiz_rgph4()

DIR_SCRIPTS <- file.path(DIR_RAIZ, "Scripts")
ARQ_00_PATHS <- tryCatch(
  normalizar_caminho_rgph4(sys.frame(1)$ofile),
  error = function(e) NA_character_
)
DIR_SCRIPTS_APURACAO <- primeiro_existente_rgph4(
  if (!is.na(ARQ_00_PATHS) && file.exists(ARQ_00_PATHS)) dirname(ARQ_00_PATHS) else NA_character_,
  if (file.exists(file.path(getwd(), "00_paths.R"))) getwd() else NA_character_,
  pasta_com_arquivo_rgph4(DIR_SCRIPTS, "00_paths.R"),
  file.path(DIR_SCRIPTS, "Scripts_apuracao")
)

DIR_REFERENCIAS <- file.path(DIR_RAIZ, "referencias")
DIR_XML <- primeiro_existente_rgph4(
  file.path(DIR_REFERENCIAS, "xml"),
  DIR_REFERENCIAS,
  file.path(primeira_pasta_por_padrao_rgph4(DIR_RAIZ, "^Document"), "XML")
)
DIR_DICIONARIOS <- primeiro_existente_rgph4(
  file.path(DIR_REFERENCIAS, "dicionarios"),
  primeira_pasta_por_padrao_rgph4(DIR_RAIZ, "^Dicion"),
  DIR_REFERENCIAS
)
DIR_REGRAS <- primeiro_existente_rgph4(
  file.path(DIR_REFERENCIAS, "regras"),
  DIR_REFERENCIAS,
  file.path(primeira_pasta_por_padrao_rgph4(DIR_RAIZ, "^Document"), "Regras de entrada de dados")
)
DIR_METADADOS <- primeiro_existente_rgph4(
  file.path(DIR_REFERENCIAS, "metadados"),
  file.path(DIR_RAIZ, "metadados")
)
DIR_DOCUMENTACAO_TECNICA <- primeiro_existente_rgph4(
  file.path(DIR_REFERENCIAS, "documentacao_tecnica"),
  primeira_pasta_por_padrao_rgph4(DIR_RAIZ, "^Document")
)

DIR_DOCS <- file.path(DIR_RAIZ, "docs")
DIR_INPUT <- file.path(DIR_RAIZ, "Input")
DIR_DATABASE <- file.path(DIR_RAIZ, "Database")
DIR_OUTPUTS <- file.path(DIR_RAIZ, "Outputs")

DIR_BASES_RGPH4 <- primeiro_existente_rgph4(
  file.path(DIR_RAIZ, "Bases", "Bases RGPH4"),
  primeira_pasta_por_padrao_rgph4(DIR_RAIZ, "^Bases RGPH4"),
  file.path(DIR_DATABASE, "bases_rds"),
  DIR_INPUT
)

DIR_OUTPUT_VALIDACAO <- file.path(DIR_OUTPUTS, "output_validacao_rgph4")
DIR_OUTPUT_PLAUSIBILIDADE <- file.path(DIR_OUTPUTS, "output_plausibilidade_rgph4")
DIR_OUTPUT_INDICADORES <- file.path(DIR_OUTPUTS, "output_indicadores_preliminares_rgph4")
DIR_OUTPUT_VALIDACAO_REGRAS <- file.path(DIR_OUTPUTS, "output_validacao_regras")

ARQ_DICIONARIO_SAR <- primeiro_existente_rgph4(
  file.path(DIR_DICIONARIOS, "SAR RGPH.xlsx"),
  file.path(DIR_REFERENCIAS, "SAR RGPH.xlsx")
)

ARQ_REGRAS_FINAL <- primeiro_existente_rgph4(
  file.path(DIR_REGRAS, "regras final.xlsx"),
  file.path(DIR_REFERENCIAS, "regras final.xlsx")
)

ARQS_XML_RGPH4 <- list(
  edificio = primeiro_existente_rgph4(file.path(DIR_XML, "rgphgb_edificio.xml"), file.path(DIR_REFERENCIAS, "rgphgb_edificio.xml")),
  alojamento = primeiro_existente_rgph4(file.path(DIR_XML, "rgphgb_alojamento.xml"), file.path(DIR_REFERENCIAS, "rgphgb_alojamento.xml")),
  agregado = primeiro_existente_rgph4(file.path(DIR_XML, "rgphgb_agregado.xml"), file.path(DIR_REFERENCIAS, "rgphgb_agregado.xml")),
  agregado_listagem = primeiro_existente_rgph4(file.path(DIR_XML, "rgphgb_agregado_listagem.xml"), file.path(DIR_REFERENCIAS, "rgphgb_agregado_listagem.xml")),
  individuo = primeiro_existente_rgph4(file.path(DIR_XML, "rgphgb_individuo.xml"), file.path(DIR_REFERENCIAS, "rgphgb_individuo.xml")),
  agregado_emigracao = primeiro_existente_rgph4(file.path(DIR_XML, "rgphgb_agregado_emigracao.xml"), file.path(DIR_REFERENCIAS, "rgphgb_agregado_emigracao.xml")),
  agregado_mortalidade = primeiro_existente_rgph4(file.path(DIR_XML, "rgphgb_agregado_mortalidade.xml"), file.path(DIR_REFERENCIAS, "rgphgb_agregado_mortalidade.xml"))
)

# Aliases para scripts existentes.
pasta_raiz <- DIR_RAIZ
pasta_scripts <- DIR_SCRIPTS_APURACAO
pasta_bases <- DIR_BASES_RGPH4
pasta_dicionarios <- DIR_DICIONARIOS
pasta_output <- DIR_OUTPUT_VALIDACAO
pasta_output_validacao <- DIR_OUTPUT_VALIDACAO
pasta_output_plausibilidade <- DIR_OUTPUT_PLAUSIBILIDADE
pasta_saida_indicadores <- DIR_OUTPUT_INDICADORES
arquivo_dicionario <- ARQ_DICIONARIO_SAR
arquivo_dicionario_sar <- ARQ_DICIONARIO_SAR
