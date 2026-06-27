# ============================================================
# 20_configuracao_plausibilidade.R
# RGPH4 - Configuração da etapa de plausibilidade
# ============================================================
# Objetivo:
# - Definir parâmetros gerais da etapa de plausibilidade;
# - Criar uma estrutura objetiva de pastas de output;
# - Criar HTML de navegação na raiz e HTML síntese em cada pasta;
# - Padronizar nomes de arquivos, níveis de alerta, equipes e colunas;
# - Definir caminhos para regras de universo, dicionário de plausibilidade
#   e bases de plausibilidade;
# - Disponibilizar funções auxiliares comuns para os scripts seguintes.
#
# Premissas metodológicas desta etapa:
# - As bases de validação são preservadas como fonte original diagnosticada.
# - As bases de plausibilidade são criadas a partir das bases de validação.
# - As variáveis primárias serão recodificadas para não resposta e não se aplica
#   na etapa de plausibilidade.
# - Valores inválidos observados não devem ser substituídos nesta etapa; devem ser
#   preservados para análise e diagnóstico posterior.
# - Bases RDS não devem ter histórico com data/hora no nome.
# - Relatórios HTML não devem ter histórico com data/hora no nome.
# - CSVs de saída podem ter histórico com id/data da execução.
# - As marcas de plausibilidade devem separar alerta do registro e alerta de contexto:
#     MARCA_PLAUSIBILIDADE_REGISTRO
#     MARCA_PLAUSIBILIDADE_CONTEXTO
# ============================================================


# ------------------------------------------------------------
# 1. Opções gerais da sessão
# ------------------------------------------------------------

options(stringsAsFactors = FALSE)
options(scipen = 999)


# ------------------------------------------------------------
# 2. Identificação da execução
# ------------------------------------------------------------

if (exists("id_execucao")) {
  id_execucao_plausibilidade <- id_execucao
} else {
  id_execucao_plausibilidade <- format(Sys.time(), "%Y%m%d_%H%M%S")
}

if (exists("data_hora_execucao")) {
  data_hora_execucao_plausibilidade <- data_hora_execucao
} else {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("id_execucao")) {
  id_execucao <- id_execucao_plausibilidade
}

if (!exists("data_hora_execucao")) {
  data_hora_execucao <- data_hora_execucao_plausibilidade
}


# ------------------------------------------------------------
# 3. Pasta raiz do projeto
# ------------------------------------------------------------

if (!exists("pasta_raiz")) {
  pasta_raiz <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados"
}

arquivo_paths_rgph4 <- file.path(getwd(), "00_paths.R")
if (!file.exists(arquivo_paths_rgph4)) {
  arquivo_paths_rgph4 <- file.path(dirname(getwd()), "Scripts_apuração", "00_paths.R")
}
if (!file.exists(arquivo_paths_rgph4)) {
  arquivo_paths_rgph4 <- "C:/Analise de Dados/Scripts/Scripts_apuração/00_paths.R"
}
if (file.exists(arquivo_paths_rgph4)) {
  source(arquivo_paths_rgph4, encoding = "UTF-8")
}

pasta_raiz <- normalizePath(pasta_raiz, winslash = "/", mustWork = FALSE)


# ------------------------------------------------------------
# 4. Pastas e arquivos de entrada
# ------------------------------------------------------------

if (!exists("pasta_bases")) {
  pasta_bases <- file.path(pasta_raiz, "Bases", "Bases RGPH4")
}

if (!exists("pasta_dicionarios")) {
  pasta_dicionarios <- file.path(pasta_raiz, "Dicionários")
}

if (!exists("arquivo_dicionario_sar")) {
  arquivo_dicionario_sar <- file.path(pasta_dicionarios, "SAR RGPH.xlsx")
}

if (!exists("pasta_output_validacao")) {
  pasta_output_validacao <- file.path(pasta_raiz, "output_validacao_rgph4")
}

if (!exists("pasta_bases_validacao")) {
  pasta_bases_validacao <- file.path(pasta_output_validacao, "bases_validacao")
}

if (!exists("pasta_dicionarios_validacao")) {
  pasta_dicionarios_validacao <- file.path(pasta_output_validacao, "dicionarios_validacao")
}

arquivo_dicionario_validacao_expandido <- file.path(
  pasta_dicionarios_validacao,
  "dicionario_validacao_expandido.rds"
)

arquivo_metadados_variaveis_validacao <- file.path(
  pasta_dicionarios_validacao,
  "metadados_variaveis_validacao.rds"
)

arquivo_dicionario_regras_validacao <- file.path(
  pasta_dicionarios_validacao,
  "dicionario_regras_validacao.rds"
)

# A plausibilidade não depende de falhas formais consolidadas. Ela usa as bases
# de validação e preserva as marcas da validação existentes nas bases.
usar_falhas_validacao_formal <- FALSE
pasta_validacao_falhas <- NA_character_
pasta_validacao_resumos <- NA_character_
pasta_validacao_relatorios <- NA_character_


# ------------------------------------------------------------
# 5. Estrutura simplificada de pastas de saída
# ------------------------------------------------------------

pasta_output_plausibilidade <- if (exists("DIR_OUTPUT_PLAUSIBILIDADE")) {
  DIR_OUTPUT_PLAUSIBILIDADE
} else {
  file.path(pasta_raiz, "output_plausibilidade_rgph4")
}

# Estrutura oficial simplificada
pasta_regras_dicionarios <- file.path(pasta_output_plausibilidade, "01_regras_e_dicionarios")
pasta_bases_plausibilidade <- file.path(pasta_output_plausibilidade, "02_bases_plausibilidade")
pasta_diagnostico_recodificacao <- file.path(pasta_output_plausibilidade, "03_diagnosticos_recodificacao")
pasta_alertas_plausibilidade <- file.path(pasta_output_plausibilidade, "04_alertas_plausibilidade")
pasta_relatorios_plausibilidade <- file.path(pasta_output_plausibilidade, "05_relatorios")
pasta_dashboard_plausibilidade <- file.path(pasta_output_plausibilidade, "06_dashboard")
pasta_logs_plausibilidade <- file.path(pasta_output_plausibilidade, "07_logs")

# Subpastas de alertas
pasta_nao_declarados <- file.path(pasta_alertas_plausibilidade, "nao_declarados")
pasta_atipicos_univariados <- file.path(pasta_alertas_plausibilidade, "atipicos_univariados")
pasta_combinacoes_estranhas <- file.path(pasta_alertas_plausibilidade, "combinacoes_estranhas")
pasta_concentracao_alertas <- file.path(pasta_alertas_plausibilidade, "concentracao_alertas")
pasta_alertas_consolidados <- file.path(pasta_alertas_plausibilidade, "alertas_consolidados")

# Subpastas de relatórios
pasta_relatorios_diario <- file.path(pasta_relatorios_plausibilidade, "diario")
pasta_relatorios_executivo <- file.path(pasta_relatorios_plausibilidade, "executivo")
pasta_relatorios_equipes <- file.path(pasta_relatorios_plausibilidade, "equipes")
pasta_listagens_revisao <- file.path(pasta_relatorios_plausibilidade, "listagens_revisao")

# Aliases de compatibilidade com versões anteriores dos scripts.
# IMPORTANTE: estes aliases NÃO criam novas pastas antigas. Todos apontam para
# a estrutura simplificada definida acima.
pasta_regras_recodificacao <- pasta_regras_dicionarios
pasta_bases_analiticas <- pasta_bases_plausibilidade
pasta_variaveis_derivadas <- pasta_bases_plausibilidade
pasta_concentracao_espacial <- pasta_concentracao_alertas
pasta_concentracao_operacional <- pasta_concentracao_alertas
pasta_relatorios_executivos <- pasta_relatorios_executivo
pasta_historico_plausibilidade <- pasta_logs_plausibilidade

# Aliases de equipes: mantidos apenas para não quebrar scripts antigos.
# Não há mais subpastas equipe_A/equipe_B/equipe_C/equipe_D na estrutura simplificada.
pasta_relatorio_equipe_A <- pasta_relatorios_equipes
pasta_relatorio_equipe_B <- pasta_relatorios_equipes
pasta_relatorio_equipe_C <- pasta_relatorios_equipes
pasta_relatorio_equipe_D <- pasta_relatorios_equipes
pasta_listagem_equipe_A <- pasta_listagens_revisao
pasta_listagem_equipe_B <- pasta_listagens_revisao
pasta_listagem_equipe_C <- pasta_listagens_revisao
pasta_listagem_equipe_D <- pasta_listagens_revisao

pastas_plausibilidade <- unique(c(
  pasta_output_plausibilidade,
  pasta_regras_dicionarios,
  pasta_bases_plausibilidade,
  pasta_diagnostico_recodificacao,
  pasta_alertas_plausibilidade,
  pasta_nao_declarados,
  pasta_atipicos_univariados,
  pasta_combinacoes_estranhas,
  pasta_concentracao_alertas,
  pasta_alertas_consolidados,
  pasta_relatorios_plausibilidade,
  pasta_relatorios_diario,
  pasta_relatorios_executivo,
  pasta_relatorios_equipes,
  pasta_listagens_revisao,
  pasta_dashboard_plausibilidade,
  pasta_logs_plausibilidade
))

for (p in pastas_plausibilidade) {
  if (!dir.exists(p)) {
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
}

# Pastas antigas de versões anteriores que NÃO fazem parte da estrutura simplificada.
# O script não apaga arquivos. Apenas remove automaticamente pastas antigas vazias
# para reduzir confusão visual. Pastas antigas com conteúdo são preservadas.
pastas_obsoletas_plausibilidade <- file.path(
  pasta_output_plausibilidade,
  c(
    "bases_analiticas",
    "variaveis_derivadas",
    "nao_declarados",
    "atipicos_univariados",
    "combinacoes_estranhas",
    "concentracao_espacial",
    "concentracao_operacional",
    "alertas_consolidados",
    "listagens_revisao",
    "relatorios_equipes",
    "relatorios_executivos",
    "historico",
    "08_historico"
  )
)

pastas_obsoletas_existentes <- pastas_obsoletas_plausibilidade[dir.exists(pastas_obsoletas_plausibilidade)]
pastas_obsoletas_nao_removidas <- character(0)

for (p in pastas_obsoletas_existentes) {
  conteudo <- list.files(p, all.files = TRUE, no.. = TRUE, recursive = TRUE)
  if (length(conteudo) == 0) {
    unlink(p, recursive = TRUE, force = TRUE)
  } else {
    pastas_obsoletas_nao_removidas <- c(pastas_obsoletas_nao_removidas, p)
  }
}


# ------------------------------------------------------------
# 6. Bases de validação esperadas e bases de plausibilidade
# ------------------------------------------------------------

bases_validacao_entrada <- data.frame(
  modulo = c(
    "edificio",
    "alojamento",
    "agregado",
    "individuo",
    "agregado_emigracao",
    "agregado_mortalidade"
  ),
  arquivo_entrada = file.path(
    pasta_bases_validacao,
    c(
      "edificio_validacao.rds",
      "alojamento_validacao.rds",
      "agregado_validacao.rds",
      "individuo_validacao.rds",
      "agregado_emigracao_validacao.rds",
      "agregado_mortalidade_validacao.rds"
    )
  ),
  stringsAsFactors = FALSE
)

bases_plausibilidade_saida <- data.frame(
  modulo = c(
    "edificio",
    "alojamento",
    "agregado",
    "individuo",
    "emigracao",
    "mortalidade"
  ),
  arquivo_saida = file.path(
    pasta_bases_plausibilidade,
    c(
      "Edificio_plausibilidade.rds",
      "Alojamento_plausibilidade.rds",
      "Agregado_plausibilidade.rds",
      "Individuo_plausibilidade.rds",
      "Emigracao_plausibilidade.rds",
      "Mortalidade_plausibilidade.rds"
    )
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 7. Arquivos metodológicos da plausibilidade
# ------------------------------------------------------------

arquivo_regras_universo_variaveis <- file.path(
  pasta_regras_dicionarios,
  "regras_universo_variaveis.rds"
)

arquivo_regras_universo_variaveis_csv <- file.path(
  pasta_regras_dicionarios,
  paste0("regras_universo_variaveis.csv")
)

arquivo_dicionario_plausibilidade <- file.path(
  pasta_regras_dicionarios,
  "dicionario_plausibilidade.rds"
)

arquivo_dicionario_plausibilidade_csv <- file.path(
  pasta_regras_dicionarios,
  paste0("dicionario_plausibilidade.csv")
)

arquivo_metadados_variaveis_plausibilidade <- file.path(
  pasta_regras_dicionarios,
  "metadados_variaveis_plausibilidade.rds"
)

arquivo_metadados_variaveis_plausibilidade_csv <- file.path(
  pasta_regras_dicionarios,
  paste0("metadados_variaveis_plausibilidade.csv")
)

arquivo_dicionario_regras_plausibilidade <- file.path(
  pasta_regras_dicionarios,
  "dicionario_regras_plausibilidade.rds"
)

arquivo_dicionario_regras_plausibilidade_csv <- file.path(
  pasta_regras_dicionarios,
  paste0("dicionario_regras_plausibilidade.csv")
)

arquivo_relatorio_regras_dicionarios <- file.path(
  pasta_regras_dicionarios,
  "relatorio_regras_e_dicionarios.html"
)


# ------------------------------------------------------------
# 8. Parâmetros de recodificação da plausibilidade
# ------------------------------------------------------------

parametros_recodificacao_plausibilidade <- list(
  recodificar_nao_resposta = TRUE,
  recodificar_nao_se_aplica = TRUE,
  recodificar_invalidos = FALSE,
  tratamento_invalidos = "MANTER_VALOR_ORIGINAL",
  nao_se_aplica = NA,
  numerica_codigo_nao_resposta_por_tamanho = TRUE,
  numerica_formula_nao_resposta = "-(10^tamanho - 1)",
  alfanumerica_preencher_zeros_esquerda = TRUE,
  alfanumerica_codigo_nao_resposta_padrao = "99",
  alfanumerica_expandir_tamanho_em_caso_colisao = TRUE,
  observacao = paste(
    "Variáveis numéricas usam código negativo conforme o tamanho, por exemplo -9, -99, -999.",
    "Variáveis alfanuméricas são tratadas como texto, com zeros à esquerda e código de não resposta 99/999 quando necessário.",
    "Valores inválidos observados são preservados para análise."
  )
)

calcular_codigo_nao_resposta_numerica <- function(tamanho) {
  tamanho <- suppressWarnings(as.integer(tamanho))
  if (is.na(tamanho) || tamanho <= 0) {
    return(NA_real_)
  }
  -(10^tamanho - 1)
}

calcular_codigo_nao_resposta_alfanumerica <- function(tamanho_plausibilidade) {
  tamanho_plausibilidade <- suppressWarnings(as.integer(tamanho_plausibilidade))
  if (is.na(tamanho_plausibilidade) || tamanho_plausibilidade <= 0) {
    return(NA_character_)
  }
  paste(rep("9", tamanho_plausibilidade), collapse = "")
}

preencher_zeros_esquerda <- function(x, tamanho) {
  tamanho <- suppressWarnings(as.integer(tamanho))
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA_character_
  if (is.na(tamanho) || tamanho <= 0) {
    return(x)
  }
  out <- ifelse(
    is.na(x),
    NA_character_,
    sprintf(paste0("%0", tamanho, "s"), x)
  )
  out <- gsub(" ", "0", out, fixed = TRUE)
  out
}


# ------------------------------------------------------------
# 9. Índice de regras de plausibilidade
# ------------------------------------------------------------

prefixos_regras_plausibilidade <- data.frame(
  prefixo = c("PO", "PS", "PN", "PC", "PD", "PI"),
  grupo_regra = c(
    "Outlier / valor atípico",
    "Situação estranha / combinação suspeita",
    "Não resposta / ausência elevada",
    "Concentração operacional ou espacial",
    "Distribuição anormal",
    "Indicador preliminar incoerente"
  ),
  tipo_marca = c(
    "REGISTRO",
    "REGISTRO",
    "REGISTRO",
    "CONTEXTO",
    "CONTEXTO",
    "CONTEXTO"
  ),
  exemplo = c(
    "PO0001 = idade extremamente elevada",
    "PS0001 = criança com escolaridade incompatível",
    "PN0001 = não resposta elevada em variável-chave",
    "PC0001 = concentração de alertas por agente ou DR",
    "PD0001 = distribuição muito desequilibrada por sexo ou idade",
    "PI0001 = indicador preliminar fora do padrão esperado"
  ),
  stringsAsFactors = FALSE
)

colunas_dicionario_regras_plausibilidade <- c(
  "id_regra_plausibilidade",
  "prefixo",
  "grupo_regra",
  "tipo_marca",
  "script_origem",
  "modulo",
  "variavel_principal",
  "variaveis_associadas",
  "descricao_regra",
  "criterio_regra",
  "tipo_alerta",
  "gravidade_plausibilidade",
  "prioridade",
  "acao_sugerida",
  "ativo",
  "observacao"
)


# ------------------------------------------------------------
# 10. Mapa de equipes e temas da sala de veille
# ------------------------------------------------------------

equipes_plausibilidade <- data.frame(
  equipe = c("A", "B", "C", "D"),
  nome_equipe = c(
    "Equipe A - Painel e indicadores de acompanhamento",
    "Equipe B - Estrutura, agregado, emigração e mortalidade",
    "Equipe C - Demografia, migração, educação e deficiência",
    "Equipe D - Trabalho, estado civil e fecundidade"
  ),
  campo_principal = c(
    "Painel principal, cobertura, volumes, indicadores gerais e tendências",
    "Edifício, alojamento, agregado, condições de vida, emigração e mortalidade",
    "Indivíduo até deficiência: sexo, idade, parentesco, migração, educação e incapacidade",
    "Atividade econômica, rendimento, estado civil, fecundidade e fim do questionário"
  ),
  pasta_relatorio = c(
    pasta_relatorio_equipe_A,
    pasta_relatorio_equipe_B,
    pasta_relatorio_equipe_C,
    pasta_relatorio_equipe_D
  ),
  pasta_listagem = c(
    pasta_listagem_equipe_A,
    pasta_listagem_equipe_B,
    pasta_listagem_equipe_C,
    pasta_listagem_equipe_D
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 11. Níveis de alerta e prioridades
# ------------------------------------------------------------

niveis_alerta_plausibilidade <- data.frame(
  gravidade_plausibilidade = c(
    "Informativo",
    "Atenção",
    "Prioritário",
    "Crítico de plausibilidade"
  ),
  prioridade = c(4, 3, 2, 1),
  significado = c(
    "Caso válido apenas monitorado em painel ou relatório.",
    "Caso válido incomum que merece acompanhamento, sem necessidade imediata de campo.",
    "Caso válido com forte chance de erro ou impacto relevante; deve ser revisado pela equipe.",
    "Caso válido extremamente improvável, concentrado ou com impacto importante; deve ser priorizado para verificação."
  ),
  stringsAsFactors = FALSE
)

status_alerta_plausibilidade <- c(
  "Novo",
  "Persistente",
  "Enviado para campo",
  "Em análise central",
  "Corrigido",
  "Aceito como válido",
  "Não corrigível",
  "Descartado"
)

acoes_propostas_plausibilidade <- c(
  "Monitorar",
  "Revisar centralmente",
  "Verificar com supervisor",
  "Enviar para verificação de campo",
  "Revisar regra",
  "Aceitar como possível",
  "Aguardar mais dados"
)


# ------------------------------------------------------------
# 12. Colunas padronizadas dos alertas de plausibilidade
# ------------------------------------------------------------

colunas_alertas_plausibilidade <- c(
  "id_execucao",
  "data_execucao",
  "id_regra_plausibilidade",
  "tipo_marca_plausibilidade",
  "equipe_responsavel",
  "modulo",
  "tipo_alerta",
  "nome_controle",
  "variavel_concernida",
  "valores_observados",
  "unidade_analise",
  "COD_REGIAO",
  "COD_SETOR",
  "COD_ZONA_CONTROLE",
  "COD_DR",
  "COD_LOC",
  "EDA000",
  "ALA000",
  "AFA000",
  "INA000",
  "IND0010",
  "EMA000",
  "MOA000",
  "agente",
  "controlador",
  "tablet",
  "versao_app",
  "versao_xml",
  "data_sincronizacao",
  "gravidade_plausibilidade",
  "prioridade",
  "acao_proposta",
  "status_alerta",
  "observacao_tecnica"
)

colunas_sintese_plausibilidade <- c(
  "id_execucao",
  "data_execucao",
  "equipe_responsavel",
  "modulo",
  "tipo_alerta",
  "nome_controle",
  "gravidade_plausibilidade",
  "prioridade",
  "unidade_agregacao",
  "valor_agregacao",
  "unidades_analisadas",
  "alertas",
  "taxa_alerta",
  "alertas_novos",
  "alertas_persistentes",
  "alertas_prioritarios",
  "alertas_enviados_campo"
)

colunas_marcas_plausibilidade <- c(
  "STATUS_PLAUSIBILIDADE_REGISTRO",
  "MARCA_PLAUSIBILIDADE_REGISTRO",
  "QTD_ALERTAS_PLAUSIBILIDADE_REGISTRO",
  "GRAVIDADE_MAXIMA_PLAUSIBILIDADE_REGISTRO",
  "STATUS_PLAUSIBILIDADE_CONTEXTO",
  "MARCA_PLAUSIBILIDADE_CONTEXTO",
  "QTD_ALERTAS_PLAUSIBILIDADE_CONTEXTO",
  "GRAVIDADE_MAXIMA_PLAUSIBILIDADE_CONTEXTO"
)


# ------------------------------------------------------------
# 13. Parâmetros gerais para relatórios HTML
# ------------------------------------------------------------

parametros_html_plausibilidade <- list(
  limite_linhas_html = 500,
  limite_linhas_html_detalhado = 1000,
  titulo_projeto = "RGPH4 - Guiné-Bissau",
  subtitulo_rotina = "Análise diária de plausibilidade dos dados",
  cor_principal = "#12355b",
  cor_alerta = "#b8860b",
  cor_problema = "#b00020",
  cor_ok = "#237a35"
)

estilo_html_plausibilidade <- paste0(
  "<style>
  body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background-color: #f5f7fb; color: #222; }
  h1 { color: #12355b; margin-bottom: 4px; }
  h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d8e2ef; padding-bottom: 6px; }
  h3 { color: #24507f; margin-top: 22px; }
  .subtitulo { color: #555; margin-top: 0; margin-bottom: 22px; }
  .cards { display: flex; gap: 14px; flex-wrap: wrap; margin-bottom: 20px; }
  .card { background: white; border-radius: 10px; padding: 16px 18px; box-shadow: 0 2px 8px rgba(0,0,0,0.08); min-width: 180px; border-left: 6px solid #2f5f98; }
  .card.problema { border-left-color: #b00020; }
  .card.alerta { border-left-color: #b8860b; }
  .card.ok { border-left-color: #237a35; }
  .card.operacional { border-left-color: #6f42c1; }
  .card .numero { font-size: 28px; font-weight: bold; color: #12355b; }
  .card .rotulo { font-size: 13px; color: #666; margin-top: 4px; }
  table { border-collapse: collapse; width: 100%; background: white; box-shadow: 0 2px 8px rgba(0,0,0,0.06); border-radius: 8px; overflow: hidden; margin-bottom: 24px; }
  th { background: #12355b; color: white; text-align: left; padding: 9px; font-size: 13px; }
  td { border-bottom: 1px solid #e6e9ef; padding: 8px; font-size: 12px; vertical-align: top; }
  tr:nth-child(even) td { background: #f9fbfe; }
  .sem-registros { text-align: center; padding: 18px; color: #237a35; font-weight: bold; }
  .nota { background: #fff8e5; border-left: 6px solid #d49b00; padding: 12px 14px; border-radius: 8px; margin-bottom: 20px; font-size: 13px; }
  .box { background: white; border-radius: 10px; padding: 14px 16px; box-shadow: 0 2px 8px rgba(0,0,0,0.06); margin-bottom: 18px; }
  .rodape { color: #666; font-size: 12px; margin-top: 30px; }
  a { color: #0b5cad; text-decoration: none; font-weight: bold; }
  a:hover { text-decoration: underline; }
</style>"
)


# ------------------------------------------------------------
# 14. Funções auxiliares comuns
# ------------------------------------------------------------

campo_vazio <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

igual_codigo <- function(x, codigo) {
  trimws(as.character(x)) == as.character(codigo)
}

em_codigos <- function(x, codigos) {
  trimws(as.character(x)) %in% as.character(codigos)
}

converter_numero <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- toupper(x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  return(x)
}

escapar_html <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
}

gerar_linhas_tabela_html <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  if (is.null(df) || nrow(df) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }

  colunas_existentes <- colunas[colunas %in% names(df)]

  if (length(colunas_existentes) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }

  linhas <- apply(df[, colunas_existentes, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })

  paste(linhas, collapse = "\n")
}

criar_alertas_vazio <- function() {
  df <- as.data.frame(
    setNames(
      replicate(length(colunas_alertas_plausibilidade), character(0), simplify = FALSE),
      colunas_alertas_plausibilidade
    ),
    stringsAsFactors = FALSE
  )
  return(df)
}

padronizar_alertas_plausibilidade <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(criar_alertas_vazio())
  }

  df <- as.data.frame(df, stringsAsFactors = FALSE)

  for (c in colunas_alertas_plausibilidade) {
    if (!(c %in% names(df))) {
      df[[c]] <- ""
    }
  }

  df <- df[, colunas_alertas_plausibilidade, drop = FALSE]
  df[] <- lapply(df, as.character)

  df$id_execucao[campo_vazio(df$id_execucao)] <- id_execucao_plausibilidade
  df$data_execucao[campo_vazio(df$data_execucao)] <- as.character(data_hora_execucao_plausibilidade)
  df$status_alerta[campo_vazio(df$status_alerta)] <- "Novo"

  return(df)
}

inicializar_marcas_plausibilidade <- function(df) {
  if (is.null(df)) {
    return(df)
  }
  if (!"STATUS_PLAUSIBILIDADE_REGISTRO" %in% names(df)) df$STATUS_PLAUSIBILIDADE_REGISTRO <- "SEM_ALERTA"
  if (!"MARCA_PLAUSIBILIDADE_REGISTRO" %in% names(df)) df$MARCA_PLAUSIBILIDADE_REGISTRO <- ""
  if (!"QTD_ALERTAS_PLAUSIBILIDADE_REGISTRO" %in% names(df)) df$QTD_ALERTAS_PLAUSIBILIDADE_REGISTRO <- 0L
  if (!"GRAVIDADE_MAXIMA_PLAUSIBILIDADE_REGISTRO" %in% names(df)) df$GRAVIDADE_MAXIMA_PLAUSIBILIDADE_REGISTRO <- NA_character_
  if (!"STATUS_PLAUSIBILIDADE_CONTEXTO" %in% names(df)) df$STATUS_PLAUSIBILIDADE_CONTEXTO <- "SEM_ALERTA_CONTEXTO"
  if (!"MARCA_PLAUSIBILIDADE_CONTEXTO" %in% names(df)) df$MARCA_PLAUSIBILIDADE_CONTEXTO <- ""
  if (!"QTD_ALERTAS_PLAUSIBILIDADE_CONTEXTO" %in% names(df)) df$QTD_ALERTAS_PLAUSIBILIDADE_CONTEXTO <- 0L
  if (!"GRAVIDADE_MAXIMA_PLAUSIBILIDADE_CONTEXTO" %in% names(df)) df$GRAVIDADE_MAXIMA_PLAUSIBILIDADE_CONTEXTO <- NA_character_
  df
}

obter_arquivo_mais_recente <- function(pasta, padrao) {
  arquivos <- list.files(
    path = pasta,
    pattern = padrao,
    full.names = TRUE
  )

  if (length(arquivos) == 0) {
    return(NA_character_)
  }

  arquivos[which.max(file.info(arquivos)$mtime)]
}

# Convenção de nomes:
# - CSV: com histórico por id da execução.
# - HTML: sempre arquivo corrente, sem id/data.
# - RDS: sempre arquivo corrente, sem id/data.
criar_nome_arquivo_plausibilidade <- function(pasta, prefixo, extensao = "csv") {
  extensao <- gsub("^\\.", "", tolower(extensao))
  if (extensao == "csv") {
    nome <- paste0(prefixo, ".", extensao)
  } else {
    nome <- paste0(prefixo, ".", extensao)
  }
  file.path(pasta, nome)
}

criar_nome_csv_historico <- function(pasta, prefixo) {
  file.path(pasta, paste0(prefixo, ".csv"))
}

criar_nome_html_atual <- function(pasta, prefixo) {
  file.path(pasta, paste0(prefixo, ".html"))
}

criar_nome_rds_atual <- function(pasta, prefixo) {
  file.path(pasta, paste0(prefixo, ".rds"))
}

salvar_csv_seguro <- function(df, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }

  if (requireNamespace("readr", quietly = TRUE)) {
    readr::write_delim(df, arquivo, delim = ";", na = "")
  } else {
    write.table(
      df,
      arquivo,
      row.names = FALSE,
      sep = ";",
      fileEncoding = "UTF-8",
      na = "",
      quote = TRUE
    )
  }

  return(arquivo)
}

salvar_rds_atual <- function(objeto, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  saveRDS(objeto, arquivo)
  return(arquivo)
}


# ------------------------------------------------------------
# 15. Variáveis operacionais candidatas
# ------------------------------------------------------------

campos_operacionais_candidatos <- c(
  "TABLET", "ID_TABLET", "TABLET_ID", "DEVICE", "DEVICE_ID", "ID_DEVICE",
  "IMEI", "SERIAL", "SERIAL_NUMBER",
  "USER", "USERNAME", "UTILIZADOR", "USUARIO",
  "RECENSEADOR", "ID_RECENSEADOR", "COD_RECENSEADOR", "AGENTE", "ID_AGENTE",
  "CONTROLADOR", "ID_CONTROLADOR", "COD_CONTROLADOR",
  "SUPERVISOR", "ID_SUPERVISOR", "COD_SUPERVISOR",
  "APP_VERSION", "VERSAO_APP", "VERSAO_APK", "APK_VERSION",
  "XML_VERSION", "VERSAO_XML", "QUESTIONARIO_VERSION", "VERSAO_QUESTIONARIO",
  "DATA_SYNC", "DATA_SINCRONIZACAO", "DT_SYNC", "SYNC_DATE",
  "HORA_SYNC", "TIMESTAMP", "DATA_HORA", "CREATED_AT", "UPDATED_AT"
)


# ------------------------------------------------------------
# 16. Mapeamento inicial de módulos por equipe
# ------------------------------------------------------------

mapa_modulo_equipe <- data.frame(
  modulo = c(
    "edificio",
    "alojamento",
    "agregado",
    "agregado_emigracao",
    "agregado_mortalidade",
    "individuo_demografia",
    "individuo_migracao",
    "individuo_educacao",
    "individuo_deficiencia",
    "individuo_trabalho",
    "individuo_estado_civil",
    "individuo_fecundidade"
  ),
  equipe_responsavel = c(
    "B", "B", "B", "B", "B",
    "C", "C", "C", "C",
    "D", "D", "D"
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 17. Parâmetros de execução da plausibilidade
# ------------------------------------------------------------

opcoes_plausibilidade <- list(
  usar_mesmo_id_da_validacao_formal = TRUE,
  usar_falhas_validacao_formal = FALSE,
  excluir_falhas_formais_criticas = FALSE,
  manter_registros_com_falha_formal_marcados = FALSE,
  gerar_csv = TRUE,
  gerar_html = TRUE,
  gerar_relatorios_equipes = TRUE,
  gerar_relatorio_executivo = TRUE,
  atualizar_historico_csv = TRUE,
  gerar_historico_rds = FALSE,
  gerar_historico_html = FALSE,
  mostrar_mensagens_console = TRUE,
  limite_linhas_listagem_html = 500
)


# ------------------------------------------------------------
# 18. Arquivos opcionais da validação formal
# ------------------------------------------------------------

arquivo_falhas_formais_consolidadas_execucao <- NA_character_
arquivo_falhas_formais_consolidadas_mais_recente <- NA_character_


# ------------------------------------------------------------
# 19. Funções para criar HTMLs de navegação
# ------------------------------------------------------------

listar_arquivos_pasta <- function(pasta) {
  arquivos <- list.files(pasta, full.names = FALSE, recursive = FALSE)
  arquivos <- arquivos[!dir.exists(file.path(pasta, arquivos))]
  arquivos <- arquivos[arquivos != "index.html"]

  if (length(arquivos) == 0) {
    return("<p class='sem-registros'>Nenhum arquivo encontrado nesta pasta no momento.</p>")
  }

  linhas <- paste0(
    "<tr><td><a href='", escapar_html(arquivos), "'>", escapar_html(arquivos), "</a></td></tr>",
    collapse = "\n"
  )

  paste0(
    "<table><tr><th>Arquivo</th></tr>",
    linhas,
    "</table>"
  )
}

criar_index_pasta <- function(pasta, titulo, descricao, links = NULL) {
  if (!dir.exists(pasta)) {
    dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  }

  html_links <- ""
  if (!is.null(links) && nrow(links) > 0) {
    linhas_links <- apply(links, 1, function(x) {
      paste0(
        "<tr><td><a href='", escapar_html(x[["href"]]), "'>", escapar_html(x[["rotulo"]]), "</a></td>",
        "<td>", escapar_html(x[["descricao"]]), "</td></tr>"
      )
    })
    html_links <- paste0(
      "<h2>Subpastas e atalhos</h2><table><tr><th>Link</th><th>Descrição</th></tr>",
      paste(linhas_links, collapse = "\n"),
      "</table>"
    )
  }

  html <- paste0(
    "<!DOCTYPE html>\n<html lang='pt'>\n<head>\n<meta charset='UTF-8'>\n<title>", escapar_html(titulo), "</title>\n",
    estilo_html_plausibilidade,
    "\n</head>\n<body>\n",
    "<h1>", escapar_html(titulo), "</h1>\n",
    "<p class='subtitulo'>Atualizado em: ", escapar_html(as.character(Sys.time())), "</p>\n",
    "<div class='box'><p>", escapar_html(descricao), "</p>",
    "<p><strong>Pasta:</strong> ", escapar_html(pasta), "</p></div>\n",
    html_links,
    "<h2>Arquivos na pasta</h2>\n",
    listar_arquivos_pasta(pasta),
    "<p class='rodape'><a href='../index.html'>Voltar ao índice da pasta superior</a></p>",
    "\n</body>\n</html>"
  )

  writeLines(html, file.path(pasta, "index.html"), useBytes = TRUE)
}

criar_index_raiz_plausibilidade <- function() {
  links <- data.frame(
    href = c(
      "01_regras_e_dicionarios/index.html",
      "02_bases_plausibilidade/index.html",
      "03_diagnosticos_recodificacao/index.html",
      "04_alertas_plausibilidade/index.html",
      "05_relatorios/index.html",
      "06_dashboard/index.html",
      "07_logs/index.html"
    ),
    rotulo = c(
      "01_regras_e_dicionarios",
      "02_bases_plausibilidade",
      "03_diagnosticos_recodificacao",
      "04_alertas_plausibilidade",
      "05_relatorios",
      "06_dashboard",
      "07_logs"
    ),
    descricao = c(
      "Regras de universo, dicionário de plausibilidade, metadados de plausibilidade e índice de regras de plausibilidade.",
      "Bases RDS oficiais da etapa de plausibilidade, sem histórico no nome dos arquivos.",
      "Diagnósticos da recodificação de não resposta e não se aplica.",
      "Alertas de plausibilidade: não declarados, atípicos, combinações estranhas, concentração e consolidação.",
      "Relatórios HTML operacionais, executivos, por equipe e listagens de revisão.",
      "Insumos para futuro dashboard Shiny integrado.",
      "Logs e CSVs de configuração/execução."
    ),
    stringsAsFactors = FALSE
  )

  linhas_links <- apply(links, 1, function(x) {
    paste0(
      "<tr><td><a href='", escapar_html(x[["href"]]), "'>", escapar_html(x[["rotulo"]]), "</a></td>",
      "<td>", escapar_html(x[["descricao"]]), "</td></tr>"
    )
  })

  html <- paste0(
    "<!DOCTYPE html>\n<html lang='pt'>\n<head>\n<meta charset='UTF-8'>\n<title>RGPH4 - Índice da plausibilidade</title>\n",
    estilo_html_plausibilidade,
    "\n</head>\n<body>\n",
    "<h1>RGPH4 - Etapa de plausibilidade</h1>\n",
    "<p class='subtitulo'>Página principal de navegação dos outputs da plausibilidade. Atualizado em: ", escapar_html(as.character(Sys.time())), "</p>\n",
    "<div class='nota'>",
    "As bases RDS e relatórios HTML representam sempre a última posição. CSVs podem manter histórico com o ID da execução. Valores inválidos observados devem ser preservados para análise; a recodificação da etapa trata não resposta e não se aplica.",
    "</div>\n",
    "<h2>Pastas principais</h2>\n",
    "<table><tr><th>Pasta</th><th>Descrição</th></tr>",
    paste(linhas_links, collapse = "\n"),
    "</table>\n",
    "<h2>Marcas de plausibilidade</h2>\n",
    "<table><tr><th>Marca</th><th>Uso</th></tr>",
    "<tr><td>MARCA_PLAUSIBILIDADE_REGISTRO</td><td>Alertas detectados diretamente no próprio registro.</td></tr>",
    "<tr><td>MARCA_PLAUSIBILIDADE_CONTEXTO</td><td>Alertas herdados de uma unidade territorial ou operacional, como DR, agente, tablet ou setor.</td></tr>",
    "</table>",
    "\n</body>\n</html>"
  )

  writeLines(html, file.path(pasta_output_plausibilidade, "index.html"), useBytes = TRUE)
  writeLines(html, file.path(pasta_output_plausibilidade, "index_plausibilidade.html"), useBytes = TRUE)
}


# ------------------------------------------------------------
# 20. Criar HTMLs síntese das pastas
# ------------------------------------------------------------

criar_index_pasta(
  pasta_regras_dicionarios,
  "01 - Regras e dicionários da plausibilidade",
  "Contém regras de universo extraídas dos XMLs, dicionário de plausibilidade, metadados de plausibilidade e dicionário de regras de plausibilidade."
)

criar_index_pasta(
  pasta_bases_plausibilidade,
  "02 - Bases de plausibilidade",
  "Contém as bases RDS oficiais da etapa de plausibilidade. Cada base deve existir apenas em sua versão corrente, sem data/hora no nome."
)

criar_index_pasta(
  pasta_diagnostico_recodificacao,
  "03 - Diagnósticos da recodificação",
  "Contém diagnósticos da criação das bases de plausibilidade, incluindo não resposta, não se aplica, colisões de código e variáveis sem regra/metadado."
)

criar_index_pasta(
  pasta_alertas_plausibilidade,
  "04 - Alertas de plausibilidade",
  "Contém os resultados dos controles de plausibilidade organizados por tema.",
  links = data.frame(
    href = c(
      "nao_declarados/index.html",
      "atipicos_univariados/index.html",
      "combinacoes_estranhas/index.html",
      "concentracao_alertas/index.html",
      "alertas_consolidados/index.html"
    ),
    rotulo = c(
      "nao_declarados",
      "atipicos_univariados",
      "combinacoes_estranhas",
      "concentracao_alertas",
      "alertas_consolidados"
    ),
    descricao = c(
      "Alertas de não resposta e não declaração em variáveis selecionadas.",
      "Alertas de valores atípicos univariados.",
      "Alertas de combinações estranhas entre variáveis.",
      "Alertas de concentração territorial ou operacional.",
      "Base consolidada de alertas de plausibilidade."
    ),
    stringsAsFactors = FALSE
  )
)

criar_index_pasta(pasta_nao_declarados, "Alertas - Não declarados", "Saídas dos controles de não resposta e não declaração em variáveis selecionadas.")
criar_index_pasta(pasta_atipicos_univariados, "Alertas - Atípicos univariados", "Saídas dos controles de valores atípicos univariados.")
criar_index_pasta(pasta_combinacoes_estranhas, "Alertas - Combinações estranhas", "Saídas dos controles de combinações estranhas entre variáveis.")
criar_index_pasta(pasta_concentracao_alertas, "Alertas - Concentração", "Saídas dos controles de concentração territorial, operacional ou por contexto.")
criar_index_pasta(pasta_alertas_consolidados, "Alertas - Consolidados", "Bases consolidadas de alertas de plausibilidade.")

criar_index_pasta(
  pasta_relatorios_plausibilidade,
  "05 - Relatórios da plausibilidade",
  "Contém relatórios HTML correntes e listagens de apoio para revisão.",
  links = data.frame(
    href = c(
      "diario/index.html",
      "executivo/index.html",
      "equipes/index.html",
      "listagens_revisao/index.html"
    ),
    rotulo = c("diario", "executivo", "equipes", "listagens_revisao"),
    descricao = c(
      "Relatório diário da sala de veille.",
      "Relatório executivo da etapa de plausibilidade.",
      "Relatórios por equipe de análise.",
      "Listagens de registros para revisão."
    ),
    stringsAsFactors = FALSE
  )
)

criar_index_pasta(pasta_relatorios_diario, "Relatórios - Diário", "Relatório diário corrente da etapa de plausibilidade.")
criar_index_pasta(pasta_relatorios_executivo, "Relatórios - Executivo", "Relatório executivo corrente da etapa de plausibilidade.")
criar_index_pasta(pasta_relatorios_equipes, "Relatórios - Equipes", "Relatórios consolidados por equipe da sala de veille. Na estrutura simplificada, não são criadas subpastas separadas por equipe.")
criar_index_pasta(pasta_listagens_revisao, "Relatórios - Listagens de revisão", "Listagens de registros para revisão pelas equipes. Na estrutura simplificada, não são criadas subpastas separadas por equipe.")

criar_index_pasta(
  pasta_dashboard_plausibilidade,
  "06 - Dashboard",
  "Insumos para o futuro dashboard integrado de validação, plausibilidade, indicadores preliminares e etapas posteriores."
)

criar_index_pasta(
  pasta_logs_plausibilidade,
  "07 - Logs",
  "Logs, arquivos de configuração e resumos de execução da etapa de plausibilidade. CSVs podem manter histórico por execução."
)

criar_index_raiz_plausibilidade()


# ------------------------------------------------------------
# 21. Registrar configuração da execução
# ------------------------------------------------------------

configuracao_plausibilidade <- data.frame(
  parametro = c(
    "id_execucao_plausibilidade",
    "data_hora_execucao_plausibilidade",
    "pasta_raiz",
    "pasta_bases",
    "pasta_dicionarios",
    "arquivo_dicionario_sar",
    "pasta_output_validacao",
    "pasta_bases_validacao",
    "pasta_dicionarios_validacao",
    "usar_falhas_validacao_formal",
    "pasta_output_plausibilidade",
    "pasta_regras_dicionarios",
    "pasta_bases_plausibilidade",
    "pasta_diagnostico_recodificacao",
    "pasta_alertas_plausibilidade",
    "pasta_relatorios_plausibilidade",
    "pasta_dashboard_plausibilidade",
    "pasta_logs_plausibilidade",
    "arquivo_regras_universo_variaveis",
    "arquivo_dicionario_plausibilidade",
    "arquivo_metadados_variaveis_plausibilidade",
    "arquivo_dicionario_regras_plausibilidade",
    "gerar_historico_rds",
    "gerar_historico_html",
    "atualizar_historico_csv"
  ),
  valor = c(
    as.character(id_execucao_plausibilidade),
    as.character(data_hora_execucao_plausibilidade),
    as.character(pasta_raiz),
    as.character(pasta_bases),
    as.character(pasta_dicionarios),
    as.character(arquivo_dicionario_sar),
    as.character(pasta_output_validacao),
    as.character(pasta_bases_validacao),
    as.character(pasta_dicionarios_validacao),
    as.character(usar_falhas_validacao_formal),
    as.character(pasta_output_plausibilidade),
    as.character(pasta_regras_dicionarios),
    as.character(pasta_bases_plausibilidade),
    as.character(pasta_diagnostico_recodificacao),
    as.character(pasta_alertas_plausibilidade),
    as.character(pasta_relatorios_plausibilidade),
    as.character(pasta_dashboard_plausibilidade),
    as.character(pasta_logs_plausibilidade),
    as.character(arquivo_regras_universo_variaveis),
    as.character(arquivo_dicionario_plausibilidade),
    as.character(arquivo_metadados_variaveis_plausibilidade),
    as.character(arquivo_dicionario_regras_plausibilidade),
    as.character(opcoes_plausibilidade$gerar_historico_rds),
    as.character(opcoes_plausibilidade$gerar_historico_html),
    as.character(opcoes_plausibilidade$atualizar_historico_csv)
  ),
  stringsAsFactors = FALSE
)

arquivo_configuracao_plausibilidade <- criar_nome_csv_historico(
  pasta_logs_plausibilidade,
  "configuracao_plausibilidade"
)

salvar_csv_seguro(configuracao_plausibilidade, arquivo_configuracao_plausibilidade)

arquivo_equipes_plausibilidade <- criar_nome_csv_historico(
  pasta_logs_plausibilidade,
  "equipes_plausibilidade"
)

salvar_csv_seguro(equipes_plausibilidade, arquivo_equipes_plausibilidade)

arquivo_niveis_alerta_plausibilidade <- criar_nome_csv_historico(
  pasta_logs_plausibilidade,
  "niveis_alerta_plausibilidade"
)

salvar_csv_seguro(niveis_alerta_plausibilidade, arquivo_niveis_alerta_plausibilidade)

arquivo_prefixos_regras_plausibilidade <- criar_nome_csv_historico(
  pasta_regras_dicionarios,
  "prefixos_regras_plausibilidade"
)

salvar_csv_seguro(prefixos_regras_plausibilidade, arquivo_prefixos_regras_plausibilidade)


# ------------------------------------------------------------
# 22. Relatório HTML corrente da configuração
# ------------------------------------------------------------

arquivo_html_configuracao_plausibilidade <- criar_nome_html_atual(
  pasta_logs_plausibilidade,
  "relatorio_configuracao_plausibilidade"
)

pastas_configuradas_df <- data.frame(
  pasta = pastas_plausibilidade,
  existe = dir.exists(pastas_plausibilidade),
  stringsAsFactors = FALSE
)

html_configuracao <- paste0(
  "<!DOCTYPE html>\n<html lang='pt'>\n<head>\n<meta charset='UTF-8'>\n<title>Configuração da Plausibilidade - RGPH4</title>\n",
  estilo_html_plausibilidade,
  "\n</head>\n<body>\n",
  "<h1>Configuração da Rotina de Plausibilidade - RGPH4</h1>\n",
  "<p class='subtitulo'>Execução: ", escapar_html(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html(id_execucao_plausibilidade), "</p>\n",
  "<div class='cards'>",
  "<div class='card'><div class='numero'>", length(pastas_plausibilidade), "</div><div class='rotulo'>Pastas verificadas/criadas</div></div>",
  "<div class='card'><div class='numero'>", nrow(equipes_plausibilidade), "</div><div class='rotulo'>Equipes configuradas</div></div>",
  "<div class='card alerta'><div class='numero'>", length(colunas_alertas_plausibilidade), "</div><div class='rotulo'>Colunas padrão de alertas</div></div>",
  "<div class='card operacional'><div class='numero'>", nrow(prefixos_regras_plausibilidade), "</div><div class='rotulo'>Prefixos de regras de plausibilidade</div></div>",
  "</div>",
  "<div class='nota'>A estrutura foi simplificada: RDS e HTML representam sempre a última posição. CSVs podem manter histórico com o ID da execução. As marcas de plausibilidade são separadas entre registro e contexto.</div>",
  "<h2>Parâmetros principais</h2><table><tr><th>Parâmetro</th><th>Valor</th></tr>",
  gerar_linhas_tabela_html(configuracao_plausibilidade, c("parametro", "valor"), "Nenhum parâmetro registrado."),
  "</table>",
  "<h2>Pastas configuradas</h2><table><tr><th>Pasta</th><th>Existe</th></tr>",
  gerar_linhas_tabela_html(pastas_configuradas_df, c("pasta", "existe"), "Nenhuma pasta registrada."),
  "</table>",
  "<h2>Prefixos das regras de plausibilidade</h2><table><tr><th>Prefixo</th><th>Grupo</th><th>Tipo de marca</th><th>Exemplo</th></tr>",
  gerar_linhas_tabela_html(prefixos_regras_plausibilidade, c("prefixo", "grupo_regra", "tipo_marca", "exemplo"), "Nenhum prefixo registrado."),
  "</table>",
  "<h2>Equipes da sala de veille</h2><table><tr><th>Equipe</th><th>Nome</th><th>Campo principal</th><th>Pasta relatório</th><th>Pasta listagem</th></tr>",
  gerar_linhas_tabela_html(equipes_plausibilidade, c("equipe", "nome_equipe", "campo_principal", "pasta_relatorio", "pasta_listagem"), "Nenhuma equipe registrada."),
  "</table>",
  "<h2>Níveis de alerta de plausibilidade</h2><table><tr><th>Gravidade</th><th>Prioridade</th><th>Significado</th></tr>",
  gerar_linhas_tabela_html(niveis_alerta_plausibilidade, c("gravidade_plausibilidade", "prioridade", "significado"), "Nenhum nível registrado."),
  "</table>",
  "<p class='rodape'>CSV configuração: ", escapar_html(arquivo_configuracao_plausibilidade), "<br>",
  "HTML configuração: ", escapar_html(arquivo_html_configuracao_plausibilidade), "<br>",
  "Índice da plausibilidade: ", escapar_html(file.path(pasta_output_plausibilidade, "index_plausibilidade.html")), "</p>",
  "\n</body>\n</html>"
)

writeLines(html_configuracao, arquivo_html_configuracao_plausibilidade, useBytes = TRUE)

# Atualiza os índices depois da criação do relatório de configuração.
criar_index_pasta(
  pasta_logs_plausibilidade,
  "07 - Logs",
  "Logs, arquivos de configuração e resumos de execução da etapa de plausibilidade. CSVs podem manter histórico por execução."
)
criar_index_raiz_plausibilidade()


# ------------------------------------------------------------
# 23. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Configuração da plausibilidade concluída\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Pasta raiz:", pasta_raiz, "\n")
  cat("Pasta de saída:", pasta_output_plausibilidade, "\n")
  cat("Total de pastas verificadas/criadas:", length(pastas_plausibilidade), "\n")
  cat("Índice HTML:", file.path(pasta_output_plausibilidade, "index_plausibilidade.html"), "\n")
  cat("CSV configuração:", arquivo_configuracao_plausibilidade, "\n")
  cat("Relatório HTML:", arquivo_html_configuracao_plausibilidade, "\n")
  cat("============================================================\n")
}
