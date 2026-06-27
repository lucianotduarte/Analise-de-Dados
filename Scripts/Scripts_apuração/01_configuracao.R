# ============================================================
# 01_configuracao.R
# RGPH4 - Configuração geral da rotina diária de validação
# ============================================================
# Este script define caminhos, parâmetros, versões esperadas,
# datas de referência, nomes das tabelas e campos padronizados.
#
# IMPORTANTE:
# - Este script NÃO executa validações.
# - Ele apenas cria objetos de configuração usados pelos demais scripts.
# - As pastas falhas/resumos/relatorios NÃO recebem subpasta por execução.
# - O identificador da execução fica no nome dos arquivos de saída.
# ============================================================


# ------------------------------------------------------------
# 1. Identificação da execução
# ------------------------------------------------------------

data_execucao <- Sys.Date()
data_hora_execucao <- Sys.time()

# Identificador da execução: usado no nome dos arquivos
id_execucao <- format(data_hora_execucao, "%Y%m%d_%H%M%S")
 

# teste git

# ------------------------------------------------------------
# 2. Caminhos principais
# ------------------------------------------------------------
# Usar barra normal "/" para evitar erro no R com caminhos do Windows.
# Exemplo de erro evitado: '\A' is an unrecognized escape.

pasta_raiz <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados"

pasta_bases <- file.path(
  pasta_raiz,
  "Bases",
  "Bases RGPH4"
)

pasta_scripts <- file.path(
  pasta_raiz,
  "Scripts",
  "scripts_validacao_rgph4"
)

pasta_dicionarios <- file.path(
  pasta_raiz,
  "Dicionários"
)

pasta_output <- file.path(
  pasta_raiz,
  "output_validacao_rgph4"
)

arquivo_paths_rgph4 <- file.path(getwd(), "00_paths.R")
if (!file.exists(arquivo_paths_rgph4)) {
  arquivo_paths_rgph4 <- file.path(dirname(getwd()), "Scripts_apuração", "00_paths.R")
}
if (!file.exists(arquivo_paths_rgph4)) {
  arquivo_paths_rgph4 <- "C:/Analise de Dados/Scripts/Scripts_apuração/00_paths.R"
}
if (file.exists(arquivo_paths_rgph4)) {
  source(arquivo_paths_rgph4, encoding = "UTF-8")
  pasta_raiz <- DIR_RAIZ
  pasta_bases <- DIR_BASES_RGPH4
  pasta_scripts <- DIR_SCRIPTS_APURACAO
  pasta_dicionarios <- DIR_DICIONARIOS
  pasta_output <- DIR_OUTPUT_VALIDACAO
}

pasta_logs <- file.path(
  pasta_output,
  "logs"
)

# IMPORTANTE:
# Estas pastas são fixas. Não incluem id_execucao.
# O id_execucao será colocado apenas no nome dos arquivos.
pasta_falhas <- file.path(
  pasta_output,
  "falhas"
)

pasta_resumos <- file.path(
  pasta_output,
  "resumos"
)

pasta_relatorios <- file.path(
  pasta_output,
  "relatorios"
)

# pasta_historico <- file.path(
#   pasta_output,
#   "historico"
# )

# Pastas adicionais da nova arquitetura de validação.
# bases_validacao: guarda as bases RDS com variáveis derivadas,
# STATUS_VALIDACAO e MARCA_VALIDACAO.
# dicionarios_validacao: guarda o dicionário expandido de validação.
# diagnosticos: guarda diagnósticos auxiliares por regra/registro.
# relatorios_atuais: pode receber cópias sem id_execucao para consulta rápida.
pasta_bases_validacao <- file.path(
  pasta_output,
  "bases_validacao"
)

pasta_dicionarios_validacao <- file.path(
  pasta_output,
  "dicionarios_validacao"
)

# pasta_diagnosticos_validacao <- file.path(
#   pasta_output,
#   "diagnosticos"
# )

# pasta_relatorios_atuais <- file.path(
#   pasta_output,
#   "relatorios_atuais"
# )

# Criar pastas, se ainda não existirem
# pastas_criar <- c(
#   pasta_scripts,
#   pasta_dicionarios,
#   pasta_output,
#   pasta_logs,
#   pasta_falhas,
#   pasta_resumos,
#   pasta_relatorios,
#   # pasta_historico,
#   pasta_bases_validacao,
#   pasta_dicionarios_validacao,
#   # pasta_diagnosticos_validacao,
#   # pasta_relatorios_atuais
# )



# Criar pastas, se ainda não existirem
pastas_criar <- c(
  pasta_logs,
  pasta_falhas,
  pasta_resumos,
  pasta_relatorios,
  pasta_bases_validacao,
  pasta_dicionarios_validacao
)

for (p in pastas_criar) {
  if (!dir.exists(p)) {
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
}


# ------------------------------------------------------------
# 3. Arquivos CSV que serão lidos
# ------------------------------------------------------------
# A tabela de listagem de indivíduos está mergeada com individuo.csv.
# Portanto, não haverá arquivo separado para listagem.

arquivos_csv <- list(
  edificio = file.path(pasta_bases, "edificio.csv"),
  alojamento = file.path(pasta_bases, "alojamento.csv"),
  agregado = file.path(pasta_bases, "agregado.csv"),
  individuo = file.path(pasta_bases, "individuo.csv"),
  agregado_emigracao = file.path(pasta_bases, "agregado_emigracao.csv"),
  agregado_mortalidade = file.path(pasta_bases, "agregado_mortalidade.csv")
)


# ------------------------------------------------------------
# 4. Dicionário de dados
# ------------------------------------------------------------
# O dicionário oficial deve ficar gravado na pasta "Dicionários"
# dentro da pasta raiz do projeto.

arquivo_dicionario <- file.path(
  pasta_dicionarios,
  "SAR RGPH.xlsx"
)
if (exists("ARQ_DICIONARIO_SAR")) {
  arquivo_dicionario <- ARQ_DICIONARIO_SAR
}


# ------------------------------------------------------------
# 5. Módulos esperados na rotina de validação
# ------------------------------------------------------------

modulos_esperados <- c(
  "edificio",
  "alojamento",
  "agregado",
  "individuo",
  "agregado_emigracao",
  "agregado_mortalidade"
)

# Ordem hierárquica conceitual do CAPI
ordem_hierarquica <- c(
  "edificio",
  "alojamento",
  "agregado",
  "individuo",
  "agregado_emigracao",
  "agregado_mortalidade"
)


# ------------------------------------------------------------
# 6. Versões esperadas dos XMLs
# ------------------------------------------------------------
# Atualizar sempre que houver nova versão do APK/XML.

versoes_xml_esperadas <- list(
  edificio = "1.5.1",
  alojamento = "1.6.1",
  agregado = "1.5.8",
  agregado_listagem = "1.4.5",
  individuo = "6.5.6",
  agregado_emigracao = "1.4.3",
  agregado_mortalidade = "1.5.8"
)


# ------------------------------------------------------------
# 7. Datas de referência usadas nas validações
# ------------------------------------------------------------
# Ajustar conforme a versão final do XML/aplicativo.

# Data de início da coleta operacional
data_inicio_coleta <- as.Date("2026-06-01")

# Data de referência usada para idade no XML atual
data_referencia_idade <- as.Date("2026-06-01")

# Período de referência do trabalho na versão atual do XML de indivíduo
# Observação: foi informado fim em 2026-06-31, mas junho tem 30 dias.
# Para evitar NA no R, foi registrada a data válida 2026-06-30.
periodo_trabalho_inicio <- as.Date("2026-06-25")
periodo_trabalho_fim <- as.Date("2026-06-30")

# Período de referência de 12 meses para fecundidade/mortalidade
periodo_12m_inicio <- as.Date("2025-06-01")
periodo_12m_fim <- as.Date("2026-05-31")

# Limites operacionais para idade
idade_maxima_erro <- 140
idade_maxima_alerta <- 100
idade_minima_estado_civil <- 12
idade_minima_atividade_economica <- 5
idade_minima_forca_trabalho <- 15
idade_minima_fecundidade <- 12
idade_maxima_fecundidade_12m <- 49


# ------------------------------------------------------------
# 8. Campos de identificação esperados
# ------------------------------------------------------------
# Estes nomes podem ser ajustados depois da leitura real das bases.
# Eles serão usados nos relatórios de falhas e nos cruzamentos hierárquicos.

campos_identificacao <- list(
  edificio = c(
    "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC",
    "EDA000", "COD_ESTRUTURA", "ED_COD_GEO_FIXO"
  ),
  alojamento = c(
    "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC",
    "EDA000", "ALA000", "ALAQRCODE"
  ),
  agregado = c(
    "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC",
    "EDA000", "ALA000", "AFA000"
  ),
  individuo = c(
    "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC",
    "EDA000", "ALA000", "AFA000", "INA000", "IND0010"
  ),
  agregado_emigracao = c(
    "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC",
    "EDA000", "ALA000", "AFA000", "EMA000"
  ),
  agregado_mortalidade = c(
    "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC",
    "EDA000", "ALA000", "AFA000", "MOA000"
  )
)


# ------------------------------------------------------------
# 9. Campos operacionais esperados
# ------------------------------------------------------------
# Usados para relatórios por tablet, agente, controlador e versão.
# Nem todos precisam existir em todas as tabelas.

campos_operacionais <- c(
  "ID_TABLET",
  "TABLET_ID",
  "COD_TABLET",
  "AGENTE",
  "ID_AGENTE",
  "RECENSEADOR",
  "CONTROLADOR",
  "ID_CONTROLADOR",
  "VERSAO_APP",
  "VERSAO_XML",
  "DATA_SINCRONIZACAO",
  "DATA_ENVIO",
  "DATA_ATUALIZACAO"
)


# ------------------------------------------------------------
# 10. Variáveis da listagem dentro de individuo.csv
# ------------------------------------------------------------
# Como a listagem e o indivíduo completo foram mergeados no servidor,
# o script 40_validar_listagem_no_individuo.R usará estas variáveis
# dentro da própria tabela individuo.csv.

vars_listagem_individuos <- c(
  "INA000",
  "IND0010",
  "IND0020",
  "IND0021",
  "IND0022",
  "IND0030",
  "IND0040",
  "IND0050",
  "IND0060",
  "IND0060A",
  "VISITA",
  "NOME_INDIVIDUO",
  "SEXO_INDIVIDUO"
)

# Variáveis que indicam abertura/preenchimento do questionário individual completo.
# Usadas para detectar o bug conhecido:
# IND0040 = 2 e IND0050 = 2 com formulário individual aberto.

vars_questionario_individual_completo <- c(
  "IND0070", "IND0071", "IND0072", "IND0073",
  "IND0080", "IND0081", "IND0082",
  "IDADE_INDIVIDUO_EM_ANOS",
  "IND0090", "IND0100", "IND0110", "IND0111", "IND0112",
  "IND0113", "IND0114", "IND0115", "IND0116", "IND0117", "IND0117X",
  "IND0120", "IND0130", "IND0140", "IND0150",
  "IND0160", "IND0163", "IND0166", "IND0170", "IND0180", "IND0190",
  "IND0200", "IND0201", "IND0210", "IND0211",
  "IND0220", "IND0230", "IND0240", "IND0250", "IND0260", "IND0270",
  "IND0280", "IND0290", "IND0300", "IND0310", "IND0320", "IND0330", "IND0340",
  "IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365",
  "IND0366", "IND0367", "IND0368", "IND0369", "IND0370",
  "IND0380", "IND0381", "IND0390",
  "IND0400", "IND0410", "IND0420", "IND0430", "IND0440", "IND0450",
  "IND0460", "IND0470",
  "IND0480", "IND0490", "IND0501", "IND0502", "IND0511", "IND0512",
  "IND0513", "IND0514", "IND0515", "IND0520", "IND052A", "IND052B", "IND052C",
  "IND0530", "IND0540",
  "RE01", "RE02"
)


# ------------------------------------------------------------
# 11. Variáveis por grandes blocos do questionário individual
# ------------------------------------------------------------
# Usadas para verificar blocos preenchidos fora do universo.

vars_bloco_incapacidade <- c(
  "IND0280", "IND0290", "IND0300", "IND0310",
  "IND0320", "IND0330", "IND0340"
)

# IND0440 e IND0450 são variáveis de rendimento. Elas não fazem parte
# do bloco de trabalho e podem estar preenchidas para qualquer pessoa,
# independentemente da idade.
vars_rendimento_sem_restricao_idade <- c("IND0440", "IND0450")

vars_bloco_atividade_economica <- c(
  "IND0350", "IND0361", "IND0362", "IND0363", "IND0364",
  "IND0365", "IND0366", "IND0367", "IND0368", "IND0369",
  "IND0370", "IND0380", "IND0381", "IND0390", "IND0400",
  "IND0410", "IND0420", "IND0430"
)

vars_detalhe_trabalho_15mais <- c(
  "IND0400", "IND0410", "IND0420", "IND0430"
)

vars_bloco_fecundidade <- c(
  "IND0480", "IND0490", "IND0501", "IND0502",
  "IND0511", "IND0512", "IND0513", "IND0514", "IND0515",
  "IND0520", "IND052A", "IND052B", "IND052C",
  "IND0530", "IND0540"
)


# ------------------------------------------------------------
# 12. Severidades padronizadas
# ------------------------------------------------------------

severidades <- c(
  critica = "Crítica",
  alta = "Alta",
  media = "Média",
  baixa = "Baixa",
  alerta = "Alerta",
  falha_conhecida_xml = "Falha conhecida XML/APK"
)


# ------------------------------------------------------------
# 13. Falhas conhecidas do XML/APK em monitoramento
# ------------------------------------------------------------
# Estas falhas não devem ser confundidas com erro do recenseador.
# Devem ser monitoradas por versão do APK/XML até a correção.

falhas_conhecidas_xml <- data.frame(
  codigo_falha = c(
    "XML_LISTAGEM_001"
  ),
  descricao = c(
    "IND0040=2 e IND0050=2 abre indevidamente o questionário individual completo"
  ),
  modulo = c(
    "individuo"
  ),
  status = c(
    "Encaminhado ao desenvolvedor CAPI para correção"
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 14. Arquivos de saída padronizados
# ------------------------------------------------------------
# O id_execucao fica no nome do arquivo, não na pasta.

arquivos_saida <- list(
  falhas_edificio = file.path(
    pasta_falhas,
    paste0("falhas_edificio_", id_execucao, ".csv")
  ),
  falhas_alojamento = file.path(
    pasta_falhas,
    paste0("falhas_alojamento_", id_execucao, ".csv")
  ),
  falhas_agregado = file.path(
    pasta_falhas,
    paste0("falhas_agregado_", id_execucao, ".csv")
  ),
  falhas_listagem = file.path(
    pasta_falhas,
    paste0("falhas_listagem_no_individuo_", id_execucao, ".csv")
  ),
  falhas_individuo = file.path(
    pasta_falhas,
    paste0("falhas_questionario_individuo_", id_execucao, ".csv")
  ),
  falhas_emigracao = file.path(
    pasta_falhas,
    paste0("falhas_agregado_emigracao_", id_execucao, ".csv")
  ),
  falhas_mortalidade = file.path(
    pasta_falhas,
    paste0("falhas_agregado_mortalidade_", id_execucao, ".csv")
  ),
  falhas_hierarquia = file.path(
    pasta_falhas,
    paste0("falhas_integridade_hierarquica_", id_execucao, ".csv")
  ),
  falhas_geral = file.path(
    pasta_falhas,
    paste0("falhas_geral_detalhado_", id_execucao, ".csv")
  ),
  resumo_geral = file.path(
    pasta_resumos,
    paste0("resumo_geral_falhas_", id_execucao, ".csv")
  ),
  relatorio_html = file.path(
    pasta_relatorios,
    paste0("relatorio_validacao_diaria_", id_execucao, ".html")
  ),
  log_execucao = file.path(
    pasta_logs,
    paste0("log_validacao_", id_execucao, ".txt")
  )
)


# ------------------------------------------------------------
# 15. Opções gerais de execução
# ------------------------------------------------------------

opcoes_execucao <- list(
  ler_tudo_como_texto = TRUE,
  converter_vazios_para_na = FALSE,
  salvar_csv_falhas_por_modulo = TRUE,
  salvar_resumos = TRUE,
  gerar_relatorio_html = TRUE,
  manter_historico = TRUE,
  parar_se_arquivo_faltando = FALSE,
  mostrar_mensagens_console = TRUE
)



# ------------------------------------------------------------
# 15.1 Funções para bases de validação persistidas
# ------------------------------------------------------------

inicializar_base_validacao <- function(base) {
  if (is.null(base)) {
    return(base)
  }

  if (!is.data.frame(base)) {
    return(base)
  }

  if (!("STATUS_VALIDACAO" %in% names(base))) {
    base$STATUS_VALIDACAO <- "VALIDO"
  }

  if (!("MARCA_VALIDACAO" %in% names(base))) {
    base$MARCA_VALIDACAO <- ""
  }

  if (!("QTD_FALHAS_VALIDACAO" %in% names(base))) {
    base$QTD_FALHAS_VALIDACAO <- 0L
  }

  if (!("QTD_FALHAS_CRITICAS_VALIDACAO" %in% names(base))) {
    base$QTD_FALHAS_CRITICAS_VALIDACAO <- 0L
  }

  if (!("GRAVIDADE_MAXIMA_VALIDACAO" %in% names(base))) {
    base$GRAVIDADE_MAXIMA_VALIDACAO <- ""
  }

  base
}

atualizar_base_com_falhas_validacao <- function(base, falhas, nome_modulo = NA_character_) {
  base <- inicializar_base_validacao(base)

  if (is.null(base) || !is.data.frame(base) || nrow(base) == 0) {
    return(base)
  }

  if (is.null(falhas) || !is.data.frame(falhas) || nrow(falhas) == 0) {
    return(base)
  }

  if (!("id_registro" %in% names(falhas))) {
    return(base)
  }

  ids <- suppressWarnings(as.integer(falhas$id_registro))
  ok <- !is.na(ids) & ids >= 1 & ids <= nrow(base)

  if (!any(ok)) {
    return(base)
  }

  falhas_ok <- falhas[ok, , drop = FALSE]
  falhas_ok$.id_linha_base <- ids[ok]

  if ("id_regra" %in% names(falhas_ok)) {
    marca_base <- as.character(falhas_ok$id_regra)
  } else if ("regra" %in% names(falhas_ok)) {
    marca_base <- as.character(falhas_ok$regra)
  } else if ("variavel" %in% names(falhas_ok)) {
    marca_base <- as.character(falhas_ok$variavel)
  } else {
    marca_base <- "FALHA_VALIDACAO"
  }

  falhas_ok$.marca_base <- marca_base
  falhas_ok$.marca_base[is.na(falhas_ok$.marca_base) | trimws(falhas_ok$.marca_base) == ""] <- "FALHA_VALIDACAO"

  if (!("gravidade" %in% names(falhas_ok))) {
    falhas_ok$gravidade <- "Alta"
  }

  ids_unicos <- sort(unique(falhas_ok$.id_linha_base))

  for (idx in ids_unicos) {
    falhas_idx <- falhas_ok[falhas_ok$.id_linha_base == idx, , drop = FALSE]

    novas_marcas <- unique(trimws(as.character(falhas_idx$.marca_base)))
    novas_marcas <- novas_marcas[!is.na(novas_marcas) & novas_marcas != ""]

    marcas_atuais <- strsplit(as.character(base$MARCA_VALIDACAO[idx]), ";", fixed = TRUE)[[1]]
    marcas_atuais <- trimws(marcas_atuais)
    marcas_atuais <- marcas_atuais[!is.na(marcas_atuais) & marcas_atuais != ""]

    marcas_finais <- unique(c(marcas_atuais, novas_marcas))
    base$MARCA_VALIDACAO[idx] <- paste(marcas_finais, collapse = "; ")

    gravidades <- unique(as.character(falhas_idx$gravidade))
    gravidades <- gravidades[!is.na(gravidades) & trimws(gravidades) != ""]

    if ("Crítica" %in% gravidades) {
      base$STATUS_VALIDACAO[idx] <- "CRITICO"
      base$GRAVIDADE_MAXIMA_VALIDACAO[idx] <- "Crítica"
    } else if (length(gravidades) > 0 && base$STATUS_VALIDACAO[idx] != "CRITICO") {
      base$STATUS_VALIDACAO[idx] <- "COM_FALHA"
      if (base$GRAVIDADE_MAXIMA_VALIDACAO[idx] == "") {
        base$GRAVIDADE_MAXIMA_VALIDACAO[idx] <- gravidades[1]
      }
    }

    base$QTD_FALHAS_VALIDACAO[idx] <- length(marcas_finais)
    base$QTD_FALHAS_CRITICAS_VALIDACAO[idx] <- sum(as.character(falhas_ok$gravidade[falhas_ok$.id_linha_base == idx]) == "Crítica", na.rm = TRUE)
  }

  base
}

gravar_base_validacao <- function(base, nome_modulo) {
  if (is.null(base) || !is.data.frame(base)) {
    return(invisible(NULL))
  }

  if (!exists("pasta_bases_validacao")) {
    return(invisible(NULL))
  }

  if (!dir.exists(pasta_bases_validacao)) {
    dir.create(pasta_bases_validacao, recursive = TRUE, showWarnings = FALSE)
  }

  arquivo_execucao <- file.path(
    pasta_bases_validacao,
    paste0(nome_modulo, "_validacao_", id_execucao, ".rds")
  )

  arquivo_atual <- file.path(
    pasta_bases_validacao,
    paste0(nome_modulo, "_validacao_atual.rds")
  )

  saveRDS(base, arquivo_execucao)
  saveRDS(base, arquivo_atual)

  invisible(list(execucao = arquivo_execucao, atual = arquivo_atual))
}


# ------------------------------------------------------------
# 15.2 Dicionário de regras de validação e formatação de falhas
# ------------------------------------------------------------
# Estas funções garantem que cada regra de falha receba um identificador
# único e persistente. As marcas gravadas nas bases de validação passam a
# usar estes códigos, por exemplo: I0001; I0007.

obter_prefixo_regra_validacao <- function(modulo) {
  modulo <- tolower(trimws(as.character(modulo)))

  if (modulo %in% c("edificio", "estrutura")) return("ED")
  if (modulo %in% c("alojamento")) return("H")
  if (modulo %in% c("agregado")) return("A")
  if (modulo %in% c("individuo", "individuo_listagem", "listagem", "listagem_individuo")) return("I")
  if (modulo %in% c("agregado_emigracao", "emigracao", "emigracao_internacional")) return("EM")
  if (modulo %in% c("agregado_mortalidade", "mortalidade")) return("M")
  if (modulo %in% c("integridade", "hierarquia", "operacional")) return("R")

  return("G")
}

obter_descricao_variavel_validacao <- function(variavel) {
  variavel <- toupper(trimws(as.character(variavel)))

  if (length(variavel) == 0 || is.na(variavel) || variavel == "") {
    return("")
  }

  if (exists("lista_labels_variaveis") && variavel %in% names(lista_labels_variaveis)) {
    desc <- as.character(lista_labels_variaveis[[variavel]])
    if (!is.na(desc) && trimws(desc) != "") return(desc)
  }

  if (exists("dic_variaveis") && is.data.frame(dic_variaveis) && all(c("variavel", "descricao") %in% names(dic_variaveis))) {
    temp <- dic_variaveis[dic_variaveis$variavel == variavel & !is.na(dic_variaveis$descricao), , drop = FALSE]
    if (nrow(temp) > 0) return(as.character(temp$descricao[1]))
  }

  return("")
}

formatar_variavel_validacao <- function(variavel) {
  variavel_original <- trimws(as.character(variavel))
  variavel_codigo <- toupper(variavel_original)

  desc <- vapply(
    variavel_codigo,
    obter_descricao_variavel_validacao,
    character(1),
    USE.NAMES = FALSE
  )

  tem_desc <- !is.na(desc) & trimws(desc) != "" & desc != variavel_codigo
  resultado <- variavel_original
  resultado[tem_desc] <- paste0(variavel_original[tem_desc], " (", desc[tem_desc], ")")
  resultado
}

carregar_dicionario_regras_validacao_atual <- function() {
  if (!exists("pasta_dicionarios_validacao")) {
    return(data.frame(stringsAsFactors = FALSE))
  }

  arquivo <- file.path(pasta_dicionarios_validacao, "dicionario_regras_validacao_atual.rds")

  if (file.exists(arquivo)) {
    obj <- tryCatch(readRDS(arquivo), error = function(e) data.frame(stringsAsFactors = FALSE))
    if (is.data.frame(obj)) return(obj)
  }

  data.frame(
    id_regra = character(),
    prefixo = character(),
    modulo = character(),
    script = character(),
    variavel_codigo = character(),
    variavel_descricao = character(),
    regra_descricao = character(),
    detalhe_modelo = character(),
    gravidade = character(),
    chave_regra = character(),
    ativa = logical(),
    primeira_execucao = character(),
    ultima_execucao = character(),
    stringsAsFactors = FALSE
  )
}

gerar_proximo_id_regra_validacao <- function(dicionario, prefixo) {
  if (is.null(dicionario) || !is.data.frame(dicionario) || nrow(dicionario) == 0 || !("id_regra" %in% names(dicionario))) {
    return(paste0(prefixo, "0001"))
  }

  ids <- as.character(dicionario$id_regra)
  ids <- ids[!is.na(ids) & grepl(paste0("^", prefixo, "[0-9]{4}$"), ids)]

  if (length(ids) == 0) {
    return(paste0(prefixo, "0001"))
  }

  nums <- suppressWarnings(as.integer(sub(paste0("^", prefixo), "", ids)))
  nums <- nums[!is.na(nums)]

  if (length(nums) == 0) {
    return(paste0(prefixo, "0001"))
  }

  paste0(prefixo, sprintf("%04d", max(nums) + 1L))
}

salvar_dicionario_regras_validacao <- function(dicionario) {
  if (!exists("pasta_dicionarios_validacao")) return(invisible(NULL))

  if (!dir.exists(pasta_dicionarios_validacao)) {
    dir.create(pasta_dicionarios_validacao, recursive = TRUE, showWarnings = FALSE)
  }

  arquivo_atual_rds <- file.path(pasta_dicionarios_validacao, "dicionario_regras_validacao_atual.rds")
  arquivo_atual_csv <- file.path(pasta_dicionarios_validacao, "dicionario_regras_validacao_atual.csv")

  arquivo_execucao_rds <- file.path(
    pasta_dicionarios_validacao,
    paste0("dicionario_regras_validacao_", id_execucao, ".rds")
  )

  arquivo_execucao_csv <- file.path(
    pasta_dicionarios_validacao,
    paste0("dicionario_regras_validacao_", id_execucao, ".csv")
  )

  saveRDS(dicionario, arquivo_atual_rds)
  saveRDS(dicionario, arquivo_execucao_rds)

  if (requireNamespace("readr", quietly = TRUE)) {
    readr::write_csv2(dicionario, arquivo_atual_csv)
    readr::write_csv2(dicionario, arquivo_execucao_csv)
  } else {
    utils::write.csv2(dicionario, arquivo_atual_csv, row.names = FALSE, fileEncoding = "UTF-8")
    utils::write.csv2(dicionario, arquivo_execucao_csv, row.names = FALSE, fileEncoding = "UTF-8")
  }

  invisible(list(
    atual_rds = arquivo_atual_rds,
    atual_csv = arquivo_atual_csv,
    execucao_rds = arquivo_execucao_rds,
    execucao_csv = arquivo_execucao_csv
  ))
}

padronizar_falhas_com_dicionario_regras <- function(falhas, modulo_padrao, script_nome = NA_character_) {
  if (is.null(falhas) || !is.data.frame(falhas) || nrow(falhas) == 0) {
    return(falhas)
  }

  if (!("modulo" %in% names(falhas))) falhas$modulo <- modulo_padrao
  if (!("variavel" %in% names(falhas))) falhas$variavel <- NA_character_
  if (!("regra" %in% names(falhas))) falhas$regra <- NA_character_
  if (!("detalhe" %in% names(falhas))) falhas$detalhe <- NA_character_
  if (!("gravidade" %in% names(falhas))) falhas$gravidade <- "Alta"

  falhas$modulo[is.na(falhas$modulo) | trimws(as.character(falhas$modulo)) == ""] <- modulo_padrao

  falhas$variavel_codigo <- toupper(trimws(as.character(falhas$variavel)))
  falhas$regra_descricao <- trimws(as.character(falhas$regra))
  falhas$detalhe_modelo <- trimws(as.character(falhas$detalhe))
  falhas$script <- as.character(script_nome)

  falhas$variavel_descricao <- vapply(
    falhas$variavel_codigo,
    obter_descricao_variavel_validacao,
    character(1),
    USE.NAMES = FALSE
  )

  falhas$prefixo <- vapply(
    falhas$modulo,
    obter_prefixo_regra_validacao,
    character(1),
    USE.NAMES = FALSE
  )

  falhas$chave_regra <- paste(
    falhas$prefixo,
    tolower(as.character(falhas$modulo)),
    toupper(as.character(falhas$variavel_codigo)),
    as.character(falhas$regra_descricao),
    sep = "||"
  )

  dicionario <- carregar_dicionario_regras_validacao_atual()

  colunas_dic <- c(
    "id_regra", "prefixo", "modulo", "script", "variavel_codigo",
    "variavel_descricao", "regra_descricao", "detalhe_modelo", "gravidade",
    "chave_regra", "ativa", "primeira_execucao", "ultima_execucao"
  )

  for (col in colunas_dic) {
    if (!(col %in% names(dicionario))) dicionario[[col]] <- if (col == "ativa") logical(0) else character(0)
  }

  if (nrow(dicionario) > 0) {
    dicionario <- dicionario[, colunas_dic, drop = FALSE]
  } else {
    dicionario <- data.frame(
      id_regra = character(), prefixo = character(), modulo = character(), script = character(),
      variavel_codigo = character(), variavel_descricao = character(), regra_descricao = character(),
      detalhe_modelo = character(), gravidade = character(), chave_regra = character(), ativa = logical(),
      primeira_execucao = character(), ultima_execucao = character(), stringsAsFactors = FALSE
    )
  }

  regras_unicas <- unique(falhas[, c(
    "prefixo", "modulo", "script", "variavel_codigo", "variavel_descricao",
    "regra_descricao", "detalhe_modelo", "gravidade", "chave_regra"
  ), drop = FALSE])

  regras_unicas <- regras_unicas[order(regras_unicas$prefixo, regras_unicas$modulo, regras_unicas$variavel_codigo, regras_unicas$regra_descricao), , drop = FALSE]

  for (i in seq_len(nrow(regras_unicas))) {
    chave <- as.character(regras_unicas$chave_regra[i])
    idx_existente <- which(dicionario$chave_regra == chave)

    if (length(idx_existente) == 0) {
      prefixo <- as.character(regras_unicas$prefixo[i])
      novo_id <- gerar_proximo_id_regra_validacao(dicionario, prefixo)

      nova <- data.frame(
        id_regra = novo_id,
        prefixo = prefixo,
        modulo = as.character(regras_unicas$modulo[i]),
        script = as.character(regras_unicas$script[i]),
        variavel_codigo = as.character(regras_unicas$variavel_codigo[i]),
        variavel_descricao = as.character(regras_unicas$variavel_descricao[i]),
        regra_descricao = as.character(regras_unicas$regra_descricao[i]),
        detalhe_modelo = as.character(regras_unicas$detalhe_modelo[i]),
        gravidade = as.character(regras_unicas$gravidade[i]),
        chave_regra = chave,
        ativa = TRUE,
        primeira_execucao = id_execucao,
        ultima_execucao = id_execucao,
        stringsAsFactors = FALSE
      )

      dicionario <- dplyr::bind_rows(dicionario, nova)
    } else {
      dicionario$ultima_execucao[idx_existente[1]] <- id_execucao
      dicionario$gravidade[idx_existente[1]] <- as.character(regras_unicas$gravidade[i])
      dicionario$ativa[idx_existente[1]] <- TRUE
    }
  }

  salvar_dicionario_regras_validacao(dicionario)

  mapa <- dicionario[, c("chave_regra", "id_regra"), drop = FALSE]
  falhas <- dplyr::left_join(falhas, mapa, by = "chave_regra")

  falhas$variavel <- formatar_variavel_validacao(falhas$variavel_codigo)
  falhas$regra <- paste0(falhas$id_regra, " - ", falhas$regra_descricao)

  falhas
}


# ------------------------------------------------------------
# 16. Verificação inicial das pastas e arquivos de entrada
# ------------------------------------------------------------
# Esta etapa apenas emite avisos. Ela não interrompe a execução.
# A leitura efetiva dos dados será feita no script 03_ler_dados_brutos.R.

if (!dir.exists(pasta_bases)) {
  warning(paste("A pasta de bases não existe:", pasta_bases))
}

for (nome in names(arquivos_csv)) {
  if (!file.exists(arquivos_csv[[nome]])) {
    warning(paste("Arquivo CSV não encontrado:", nome, "-", arquivos_csv[[nome]]))
  }
}

if (!file.exists(arquivo_dicionario)) {
  warning(paste("Arquivo de dicionário não encontrado:", arquivo_dicionario))
}


# ------------------------------------------------------------
# 17. Mensagem final de configuração
# ------------------------------------------------------------

if (opcoes_execucao$mostrar_mensagens_console) {
  cat("============================================================\n")
  cat("Configuração carregada - Validação diária RGPH4\n")
  cat("Data/hora da execução:", as.character(data_hora_execucao), "\n")
  cat("ID da execução:", id_execucao, "\n")
  cat("Pasta das bases:", pasta_bases, "\n")
  cat("Pasta dos scripts:", pasta_scripts, "\n")
  cat("Pasta dos dicionários:", pasta_dicionarios, "\n")
  cat("Pasta de saída:", pasta_output, "\n")
  cat("Pasta de falhas:", pasta_falhas, "\n")
  cat("Pasta de resumos:", pasta_resumos, "\n")
  cat("Pasta de relatórios:", pasta_relatorios, "\n")
  cat("Pasta de bases de validação:", pasta_bases_validacao, "\n")
  cat("Pasta de dicionários de validação:", pasta_dicionarios_validacao, "\n")
  cat("============================================================\n")
}
