# ============================================================
# 25_detectar_combinacoes_estranhas.R
# RGPH4 - Detecção de combinações estranhas / regras bivariadas - Parte 1
# ============================================================
# Objetivo:
# - Aplicar apenas as regras bivariadas e multivariadas previstas no documento
#   Specification_controles_salle_de_veille_RGPH mk até o ponto 6;
# - Identificar combinações válidas isoladamente, mas estranhas em conjunto;
# - Gerar alertas padronizados para a sala de veille;
# - Manter as regras univariadas nos scripts 24/24b;
# - Deixar as regras posteriores para o script 25b.
#
# Grupos de regras tratados neste script:
#   1. Parentesco e composição do agregado;
#   2. Idade x parentesco;
#   3. Idade x documentos de identificação;
#   4. Parentes biológicos presentes x parentesco;
#   5. Idade x frequência escolar;
#   6. Idade x nível escolar frequentado/atingido.
#
# As regras a partir do ponto 7 ficam no script:
#   25b_detectar_combinacoes_estranhas_parte2.R
#
# Deve ser executado depois de:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
#   22_criar_variaveis_derivadas_plausibilidade.R
#   22b_criar_indicador_idade_presumida.R
#   23_analisar_nao_declarados_elegiveis.R
#   24_detectar_atipicos_univariados.R
#   24b_regras_univariadas_documento.R
# ============================================================


# ------------------------------------------------------------
# Nomes dos arquivos de saída sem id_execucao_plausibilidade.
# O ID pode continuar como coluna nas tabelas e no texto dos relatórios,
# mas não deve ser acrescentado aos nomes dos arquivos.
# ------------------------------------------------------------

# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(dplyr)
library(readr)
library(stringr)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("id_execucao_plausibilidade")) {
  stop("Objeto 'id_execucao_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_variaveis_derivadas")) {
  stop("Objeto 'pasta_variaveis_derivadas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_combinacoes_estranhas")) {
  stop("Objeto 'pasta_combinacoes_estranhas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!dir.exists(pasta_combinacoes_estranhas)) {
  dir.create(pasta_combinacoes_estranhas, recursive = TRUE, showWarnings = FALSE)
}

if (!exists("estilo_html_plausibilidade")) {
  estilo_html_plausibilidade <- "<style>body{font-family:Arial;margin:28px;} table{border-collapse:collapse;width:100%;} th,td{border:1px solid #ddd;padding:6px;} th{background:#12355b;color:white;}</style>"
}

if (!exists("opcoes_plausibilidade")) {
  opcoes_plausibilidade <- list(
    mostrar_mensagens_console = TRUE,
    limite_linhas_listagem_html = 500
  )
}

if (is.null(opcoes_plausibilidade$limite_linhas_listagem_html)) {
  opcoes_plausibilidade$limite_linhas_listagem_html <- 500
}


# ------------------------------------------------------------
# 3. Funções auxiliares
# ------------------------------------------------------------

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

converter_numero_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

get_chr <- function(df, coluna) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  if (coluna %in% names(df)) return(as.character(df[[coluna]]))
  rep(NA_character_, nrow(df))
}

get_num <- function(df, coluna) {
  converter_numero_local(get_chr(df, coluna))
}

eq_codigo <- function(x, codigo) {
  !campo_vazio(x) & trimws(as.character(x)) == as.character(codigo)
}

get_field <- function(df, ids, candidatos) {
  candidatos <- candidatos[candidatos %in% names(df)]
  if (length(candidatos) == 0) return(rep("", length(ids)))
  
  resultado <- rep("", length(ids))
  for (campo in candidatos) {
    valor <- as.character(df[[campo]][ids])
    idx <- campo_vazio(resultado) & !campo_vazio(valor)
    resultado[idx] <- valor[idx]
  }
  resultado
}

escapar_html_local <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
}

gerar_linhas_tabela_html_local <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  if (is.null(df) || nrow(df) == 0) {
    return(paste0("<tr><td colspan='", length(colunas), "' class='sem-registros'>", mensagem_vazia, "</td></tr>"))
  }
  
  colunas_existentes <- colunas[colunas %in% names(df)]
  
  if (length(colunas_existentes) == 0) {
    return(paste0("<tr><td colspan='", length(colunas), "' class='sem-registros'>", mensagem_vazia, "</td></tr>"))
  }
  
  linhas <- apply(df[, colunas_existentes, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html_local(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}

criar_nome_arquivo_local <- function(pasta, prefixo, extensao = "csv") {
  file.path(pasta, paste0(prefixo, ".", extensao))
}

salvar_csv_seguro_local <- function(df, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  readr::write_csv2(df, arquivo)
  return(arquivo)
}

salvar_rds_seguro_local <- function(objeto, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  saveRDS(objeto, arquivo)
  return(arquivo)
}

obter_arquivo_mais_recente_local <- function(pasta, padrao) {
  arquivos <- list.files(path = pasta, pattern = padrao, full.names = TRUE)
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[which.max(file.info(arquivos)$mtime)]
}

prioridade_por_gravidade <- function(gravidade) {
  dplyr::case_when(
    gravidade == "Crítico de plausibilidade" ~ 1L,
    gravidade == "Prioritário" ~ 2L,
    gravidade == "Atenção" ~ 3L,
    TRUE ~ 4L
  )
}

montar_valores_observados <- function(df, ids, variaveis) {
  variaveis_existentes <- variaveis[variaveis %in% names(df)]
  if (length(variaveis_existentes) == 0) return(rep("", length(ids)))
  
  sapply(ids, function(i) {
    paste(
      sapply(variaveis_existentes, function(v) {
        paste0(v, "=", as.character(df[[v]][i]))
      }),
      collapse = " | "
    )
  })
}

criar_alertas_vazio_local <- function() {
  colunas <- c(
    "id_execucao", "data_execucao", "equipe_responsavel", "modulo",
    "tipo_alerta", "nome_controle", "variavel_concernida", "valores_observados",
    "unidade_analise", "COD_REGIAO", "COD_SETOR", "COD_ZONA_CONTROLE", "COD_DR",
    "COD_LOC", "EDA000", "ALA000", "AFA000", "INA000", "IND0010",
    "EMA000", "MOA000", "agente", "controlador", "tablet", "versao_app",
    "versao_xml", "data_sincronizacao", "gravidade_plausibilidade", "prioridade",
    "acao_proposta", "status_alerta", "observacao_tecnica"
  )
  
  as.data.frame(
    setNames(replicate(length(colunas), character(0), simplify = FALSE), colunas),
    stringsAsFactors = FALSE
  )
}

alertas_combinacoes_estranhas <- criar_alertas_vazio_local()

regras_combinacoes_executadas <- data.frame(
  nome_controle = character(),
  modulo = character(),
  equipe_responsavel = character(),
  variavel_concernida = character(),
  universo_avaliado = integer(),
  alertas = integer(),
  status = character(),
  observacao = character(),
  stringsAsFactors = FALSE
)

registrar_regra <- function(nome_controle, modulo, equipe, variavel, universo_avaliado, alertas, status = "Executada", observacao = "") {
  regras_combinacoes_executadas <<- bind_rows(
    regras_combinacoes_executadas,
    data.frame(
      nome_controle = nome_controle,
      modulo = modulo,
      equipe_responsavel = equipe,
      variavel_concernida = variavel,
      universo_avaliado = as.integer(universo_avaliado),
      alertas = as.integer(alertas),
      status = status,
      observacao = observacao,
      stringsAsFactors = FALSE
    )
  )
}

adicionar_alertas <- function(df, ids, modulo, equipe, unidade_analise, nome_controle,
                              variaveis, gravidade = "Atenção",
                              acao = "Revisar centralmente",
                              observacao = "Combinação estranha conforme especificação.") {
  
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) return(NULL)
  
  novas <- data.frame(
    id_execucao = rep(id_execucao_plausibilidade, length(ids)),
    data_execucao = rep(as.character(data_hora_execucao_plausibilidade), length(ids)),
    equipe_responsavel = rep(equipe, length(ids)),
    modulo = rep(modulo, length(ids)),
    tipo_alerta = rep("Combinação estranha", length(ids)),
    nome_controle = rep(nome_controle, length(ids)),
    variavel_concernida = rep(paste(variaveis, collapse = "; "), length(ids)),
    valores_observados = montar_valores_observados(df, ids, variaveis),
    unidade_analise = rep(unidade_analise, length(ids)),
    COD_REGIAO = get_field(df, ids, c("COD_REGIAO", "AG_COD_REGIAO", "AL_COD_REGIAO", "ED_COD_REGIAO")),
    COD_SETOR = get_field(df, ids, c("COD_SETOR", "AG_COD_SETOR", "AL_COD_SETOR", "ED_COD_SETOR")),
    COD_ZONA_CONTROLE = get_field(df, ids, c("COD_ZONA_CONTROLE", "COD_ZC", "ZONA_CONTROLE")),
    COD_DR = get_field(df, ids, c("COD_DR", "AG_COD_DR", "AL_COD_DR", "ED_COD_DR")),
    COD_LOC = get_field(df, ids, c("COD_LOC", "AG_COD_LOC", "AL_COD_LOC", "ED_COD_LOC")),
    EDA000 = get_field(df, ids, c("EDA000", "AG_EDA000", "AL_EDA000")),
    ALA000 = get_field(df, ids, c("ALA000", "AG_ALA000")),
    AFA000 = get_field(df, ids, c("AFA000")),
    INA000 = get_field(df, ids, c("INA000")),
    IND0010 = get_field(df, ids, c("IND0010")),
    EMA000 = get_field(df, ids, c("EMA000")),
    MOA000 = get_field(df, ids, c("MOA000")),
    agente = get_field(df, ids, c("agente", "RECENSEADOR", "ID_RECENSEADOR", "COD_RECENSEADOR", "AGENTE", "ID_AGENTE", "USER", "USERNAME")),
    controlador = get_field(df, ids, c("controlador", "CONTROLADOR", "ID_CONTROLADOR", "COD_CONTROLADOR")),
    tablet = get_field(df, ids, c("tablet", "TABLET", "ID_TABLET", "TABLET_ID", "DEVICE", "DEVICE_ID", "IMEI")),
    versao_app = get_field(df, ids, c("versao_app", "APP_VERSION", "VERSAO_APP", "VERSAO_APK", "APK_VERSION")),
    versao_xml = get_field(df, ids, c("versao_xml", "XML_VERSION", "VERSAO_XML", "QUESTIONARIO_VERSION", "VERSAO_QUESTIONARIO")),
    data_sincronizacao = get_field(df, ids, c("data_sincronizacao", "DATA_SYNC", "DATA_SINCRONIZACAO", "DT_SYNC", "SYNC_DATE", "TIMESTAMP", "UPDATED_AT")),
    gravidade_plausibilidade = rep(gravidade, length(ids)),
    prioridade = rep(as.character(prioridade_por_gravidade(gravidade)), length(ids)),
    acao_proposta = rep(acao, length(ids)),
    status_alerta = rep("Novo", length(ids)),
    observacao_tecnica = rep(observacao, length(ids)),
    stringsAsFactors = FALSE
  )
  
  alertas_combinacoes_estranhas <<- bind_rows(alertas_combinacoes_estranhas, novas)
}

aplicar_regra_condicao <- function(df, cond, nome_controle, modulo, equipe, unidade_analise,
                                   variaveis, gravidade = "Atenção",
                                   acao = "Revisar centralmente",
                                   observacao = "Regra de combinação estranha.") {
  
  if (is.null(df) || nrow(df) == 0) {
    registrar_regra(nome_controle, modulo, equipe, paste(variaveis, collapse = "; "), 0, 0, "Não executada", "Base vazia.")
    return(NULL)
  }
  
  cond[is.na(cond)] <- FALSE
  ids <- which(cond)
  
  adicionar_alertas(
    df = df,
    ids = ids,
    modulo = modulo,
    equipe = equipe,
    unidade_analise = unidade_analise,
    nome_controle = nome_controle,
    variaveis = variaveis,
    gravidade = gravidade,
    acao = acao,
    observacao = observacao
  )
  
  registrar_regra(
    nome_controle = nome_controle,
    modulo = modulo,
    equipe = equipe,
    variavel = paste(variaveis, collapse = "; "),
    universo_avaliado = length(cond),
    alertas = length(ids),
    status = "Executada",
    observacao = observacao
  )
}


# ------------------------------------------------------------
# 4. Carregar bases derivadas
# ------------------------------------------------------------

if (exists("bases_plausibilidade_derivadas")) {
  bases_derivadas <- bases_plausibilidade_derivadas
} else {
  arquivo_bases_derivadas <- file.path(
    pasta_variaveis_derivadas,
    "bases_plausibilidade_derivadas_com_indicador_idade_presumida_lista.rds"
  )
  
  if (!file.exists(arquivo_bases_derivadas)) {
    arquivo_bases_derivadas <- file.path(
      pasta_variaveis_derivadas,
      "bases_plausibilidade_derivadas_lista.rds"
    )
  }
  
  if (!file.exists(arquivo_bases_derivadas)) {
    arquivo_bases_derivadas <- obter_arquivo_mais_recente_local(
      pasta_variaveis_derivadas,
      "^bases_plausibilidade_derivadas.*_lista_.*\\.rds$"
    )
  }
  
  if (is.na(arquivo_bases_derivadas) || !file.exists(arquivo_bases_derivadas)) {
    stop("Lista de bases derivadas não encontrada. Execute antes os scripts 22 e 22b.")
  }
  
  bases_derivadas <- readRDS(arquivo_bases_derivadas)
}

individuo_df <- if ("individuo" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$individuo, stringsAsFactors = FALSE) else data.frame()

if (nrow(individuo_df) == 0) {
  stop("Base de indivíduo derivada vazia. Não há registros para aplicar as regras bivariadas.")
}


# ------------------------------------------------------------
# 5. Preparar variáveis auxiliares de indivíduo
# ------------------------------------------------------------

idade <- get_num(individuo_df, "IDADE_REVOLU_PLAUSIBILIDADE")
sexo <- get_chr(individuo_df, "IND0030")
parentesco <- get_chr(individuo_df, "IND0060")
freq_escola <- get_chr(individuo_df, "IND0240")
anos_freq_1 <- get_num(individuo_df, "TOT_ANNEES_FREQUENTE_1_PLAUS")
anos_freq_2 <- get_num(individuo_df, "TOT_ANNEES_FREQUENTE_2_PLAUS")

# Informação do chefe do agregado.
if ("AFA000" %in% names(individuo_df)) {
  chefe_info <- individuo_df %>%
    mutate(
      .idade = get_num(., "IDADE_REVOLU_PLAUSIBILIDADE"),
      .sexo = get_chr(., "IND0030"),
      .parentesco = get_chr(., "IND0060")
    ) %>%
    filter(.parentesco == "1") %>%
    group_by(AFA000) %>%
    summarise(
      IDADE_CM_PLAUS = first(.idade),
      SEXO_CM_PLAUS = first(.sexo),
      QTD_CM_PLAUS = n(),
      .groups = "drop"
    )
  
  individuo_df <- individuo_df %>%
    left_join(chefe_info, by = "AFA000")
  
  tmp_chefes <- individuo_df %>%
    mutate(
      .parentesco = get_chr(., "IND0060"),
      .COD_REGIAO = get_chr(., "COD_REGIAO"),
      .COD_SETOR = get_chr(., "COD_SETOR"),
      .COD_ZONA_CONTROLE = get_chr(., "COD_ZONA_CONTROLE"),
      .COD_DR = get_chr(., "COD_DR"),
      .COD_LOC = get_chr(., "COD_LOC"),
      .EDA000 = get_chr(., "EDA000"),
      .ALA000 = get_chr(., "ALA000"),
      .INA000 = get_chr(., "INA000"),
      .IND0010 = get_chr(., "IND0010"),
      .agente = get_chr(., "agente"),
      .controlador = get_chr(., "controlador"),
      .tablet = get_chr(., "tablet")
    )
  
  resumo_chefes <- tmp_chefes %>%
    group_by(AFA000) %>%
    summarise(
      QTD_CHEFES_PLAUS = sum(.parentesco == "1", na.rm = TRUE),
      COD_REGIAO = first(.COD_REGIAO),
      COD_SETOR = first(.COD_SETOR),
      COD_ZONA_CONTROLE = first(.COD_ZONA_CONTROLE),
      COD_DR = first(.COD_DR),
      COD_LOC = first(.COD_LOC),
      EDA000 = first(.EDA000),
      ALA000 = first(.ALA000),
      INA000 = first(.INA000),
      IND0010 = first(.IND0010),
      agente = first(.agente),
      controlador = first(.controlador),
      tablet = first(.tablet),
      .groups = "drop"
    )
} else {
  resumo_chefes <- data.frame()
}

idade_cm <- get_num(individuo_df, "IDADE_CM_PLAUS")
sexo_cm <- get_chr(individuo_df, "SEXO_CM_PLAUS")


# ------------------------------------------------------------
# 6. Parentesco e composição do agregado
# ------------------------------------------------------------

if (nrow(resumo_chefes) > 0) {
  aplicar_regra_condicao(
    resumo_chefes,
    resumo_chefes$QTD_CHEFES_PLAUS != 1,
    "Número de chefes do agregado diferente de um",
    "individuo_parentesco", "C", "agregado",
    c("AFA000", "QTD_CHEFES_PLAUS"),
    "Crítico de plausibilidade", "Verificar com supervisor",
    "Regra do documento: para cada agregado, a soma de IND0060==1 deve ser exatamente 1."
  )
} else {
  registrar_regra("Número de chefes do agregado diferente de um", "individuo_parentesco", "C", "AFA000; IND0060", 0, 0, "Não executada", "Não foi possível montar resumo de chefes por agregado.")
}

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(parentesco, 2) & !campo_vazio(sexo) & !campo_vazio(sexo_cm) & sexo == sexo_cm,
  "Chefe do agregado e cônjuge com mesmo sexo",
  "individuo_parentesco", "C", "individuo",
  c("IND0060", "IND0030", "SEXO_CM_PLAUS", "AFA000", "IND0010"),
  "Atenção", "Revisar centralmente",
  "Regra do documento: se IND0060==2 e sexo do cônjuge é igual ao sexo do chefe, gerar alerta."
)


# ------------------------------------------------------------
# 7. Idade x parentesco
# ------------------------------------------------------------

aplicar_regra_condicao(
  individuo_df,
  !is.na(idade) & idade < 10 & eq_codigo(parentesco, 1),
  "Chefe de agregado com menos de 10 anos",
  "individuo_parentesco", "C", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0060", "AFA000", "IND0010"),
  "Crítico de plausibilidade", "Verificar com supervisor",
  "Regra do documento: se age_revolu < 10 e IND0060==1, gerar alerta."
)

aplicar_regra_condicao(
  individuo_df,
  !is.na(idade) & idade < 10 & eq_codigo(parentesco, 2),
  "Cônjuge do chefe com menos de 10 anos",
  "individuo_parentesco", "C", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0060", "AFA000", "IND0010"),
  "Crítico de plausibilidade", "Verificar com supervisor",
  "Regra do documento: se age_revolu < 10 e IND0060==2, gerar alerta."
)

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(parentesco, 3) & eq_codigo(sexo_cm, 2) & !is.na(idade_cm) & !is.na(idade) & (idade_cm - idade < 12),
  "Diferença de idade entre chefe mulher e filho inferior a 12 anos",
  "individuo_parentesco", "C", "individuo",
  c("IND0060", "IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IDADE_CM_PLAUS", "SEXO_CM_PLAUS", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "Regra do documento: se filho do chefe e chefe mulher, diferença de idade deve ser pelo menos 12 anos."
)

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(parentesco, 3) & eq_codigo(sexo_cm, 1) & !is.na(idade_cm) & !is.na(idade) & (idade_cm - idade < 15),
  "Diferença de idade entre chefe homem e filho inferior a 15 anos",
  "individuo_parentesco", "C", "individuo",
  c("IND0060", "IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IDADE_CM_PLAUS", "SEXO_CM_PLAUS", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "Regra do documento: se filho do chefe e chefe homem, diferença de idade deve ser pelo menos 15 anos."
)


# ------------------------------------------------------------
# 8. Idade x documentos de identificação
# ------------------------------------------------------------

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(get_chr(individuo_df, "IND0111"), 1) & !is.na(idade) & idade < 18,
  "Pessoa menor de 18 anos com cartão de eleitor",
  "individuo_documentos", "C", "individuo",
  c("IND0111", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "Regra do documento: se IND0111==1 e idade_revolu < 18, gerar alerta."
)

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(get_chr(individuo_df, "IND0112"), 1) & !is.na(idade) & idade < 16,
  "Pessoa menor de 16 anos com carta de condução",
  "individuo_documentos", "C", "individuo",
  c("IND0112", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "Regra do documento: se IND0112==1 e idade_revolu < 16, gerar alerta."
)


# ------------------------------------------------------------
# 9. Parentes biológicos presentes x parentesco
# ------------------------------------------------------------

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(get_chr(individuo_df, "IND0200"), 1) & eq_codigo(get_chr(individuo_df, "IND0201"), 1) & !eq_codigo(parentesco, 3),
  "Mãe biológica presente como chefe, mas pessoa não declarada como filho/filha",
  "individuo_parentes_biologicos", "C", "individuo",
  c("IND0200", "IND0201", "IND0060", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
  "Atenção", "Revisar centralmente",
  "Regra do documento: se mãe biológica é chefe do agregado, parentesco deveria ser filho/filha."
)

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(get_chr(individuo_df, "IND0210"), 1) & eq_codigo(get_chr(individuo_df, "IND0211"), 1) & !eq_codigo(parentesco, 3),
  "Pai biológico presente como chefe, mas pessoa não declarada como filho/filha",
  "individuo_parentes_biologicos", "C", "individuo",
  c("IND0210", "IND0211", "IND0060", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
  "Atenção", "Revisar centralmente",
  "Regra do documento: se pai biológico é chefe do agregado, parentesco deveria ser filho/filha."
)

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(get_chr(individuo_df, "IND0200"), 1) & eq_codigo(get_chr(individuo_df, "IND0201"), 1) & !is.na(idade_cm) & !is.na(idade) & (idade_cm - idade < 12),
  "Diferença de idade com mãe biológica inferior a 12 anos",
  "individuo_parentes_biologicos", "C", "individuo",
  c("IND0200", "IND0201", "IDADE_REVOLU_PLAUSIBILIDADE", "IDADE_CM_PLAUS", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "Regra do documento: diferença de idade entre mãe biológica e filho/filha deve ser pelo menos 12 anos."
)

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(get_chr(individuo_df, "IND0210"), 1) & eq_codigo(get_chr(individuo_df, "IND0211"), 1) & !is.na(idade_cm) & !is.na(idade) & (idade_cm - idade < 15),
  "Diferença de idade com pai biológico inferior a 15 anos",
  "individuo_parentes_biologicos", "C", "individuo",
  c("IND0210", "IND0211", "IDADE_REVOLU_PLAUSIBILIDADE", "IDADE_CM_PLAUS", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "Regra do documento: diferença de idade entre pai biológico e filho/filha deve ser pelo menos 15 anos."
)


# ------------------------------------------------------------
# 10. Idade x frequência escolar e nível escolar
# ------------------------------------------------------------

aplicar_regra_condicao(
  individuo_df,
  !is.na(idade) & idade < 3 & eq_codigo(freq_escola, 1),
  "Pessoa menor de 3 anos frequenta escola",
  "individuo_educacao", "C", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "AFA000", "IND0010"),
  "Atenção", "Revisar centralmente",
  "Regra do documento: se idade < 3 e IND0240==1, gerar alerta."
)

aplicar_regra_condicao(
  individuo_df,
  !is.na(idade) & idade >= 55 & eq_codigo(freq_escola, 1),
  "Pessoa de 55 anos ou mais frequenta escola",
  "individuo_educacao", "C", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS", "AFA000", "IND0010"),
  "Atenção", "Revisar centralmente",
  "Regra do documento: se idade >= 55 e IND0240==1, gerar alerta de idade avançada para frequência escolar."
)

# Idade avançada para nível atualmente frequentado.
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade > 8  & anos_freq_1 == 0,       "Idade avançada para pré-escolar", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Atenção", "Revisar centralmente", "Regra do documento: idade > 8 e nível frequentado 0.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade > 17 & anos_freq_1 %in% 1:6,    "Idade avançada para ensino básico", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Atenção", "Revisar centralmente", "Regra do documento: idade > 17 e nível frequentado entre 1 e 6.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade > 22 & anos_freq_1 %in% 7:9,    "Idade avançada para secundário 1", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Atenção", "Revisar centralmente", "Regra do documento: idade > 22 e nível frequentado entre 7 e 9.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade > 27 & anos_freq_1 %in% 10:12,  "Idade avançada para secundário 2", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Atenção", "Revisar centralmente", "Regra do documento: idade > 27 e nível frequentado entre 10 e 12.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade > 50 & anos_freq_1 >= 13,       "Idade avançada para ensino superior", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Atenção", "Revisar centralmente", "Regra do documento: idade > 50 e nível frequentado >= 13.")

# Muito jovem para nível atualmente frequentado.
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade < 2  & anos_freq_1 == 0,      "Muito jovem para pré-escolar", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra do documento: idade < 2 e nível frequentado 0.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade < 6  & anos_freq_1 %in% 5:6,  "Muito jovem para nível primário avançado", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra do documento: idade < 6 e nível frequentado entre 5 e 6.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade < 8  & anos_freq_1 %in% 8:9,  "Muito jovem para secundário 1", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra do documento: idade < 8 e nível frequentado entre 8 e 9.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade < 10 & anos_freq_1 %in% 10:12,"Muito jovem para secundário 2", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra do documento: idade < 10 e nível frequentado entre 10 e 12.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_1) & idade < 15 & anos_freq_1 >= 13,     "Muito jovem para ensino superior", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_1_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra do documento: idade < 15 e nível frequentado >= 13.")

# Para quem deixou de frequentar, aplicar apenas regras de pessoa muito jovem para nível atingido.
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_2) & idade < 6  & anos_freq_2 %in% 5:6,   "Muito jovem para nível primário atingido", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_2_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra derivada do documento para nível atingido: idade muito baixa para nível declarado.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_2) & idade < 8  & anos_freq_2 %in% 8:9,   "Muito jovem para secundário 1 atingido", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_2_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra derivada do documento para nível atingido: idade muito baixa para nível declarado.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_2) & idade < 10 & anos_freq_2 %in% 10:12, "Muito jovem para secundário 2 atingido", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_2_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra derivada do documento para nível atingido: idade muito baixa para nível declarado.")
aplicar_regra_condicao(individuo_df, !is.na(idade) & !is.na(anos_freq_2) & idade < 15 & anos_freq_2 >= 13,      "Muito jovem para ensino superior atingido", "individuo_educacao", "C", "individuo", c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0240", "TOT_ANNEES_FREQUENTE_2_PLAUS"), "Prioritário", "Verificar com supervisor", "Regra derivada do documento para nível atingido: idade muito baixa para nível declarado.")


# ------------------------------------------------------------
# 11. Resumos
# ------------------------------------------------------------

if (nrow(alertas_combinacoes_estranhas) > 0) {
  alertas_combinacoes_estranhas <- alertas_combinacoes_estranhas %>%
    mutate(
      prioridade = as.integer(prioridade),
      prioridade = ifelse(is.na(prioridade), prioridade_por_gravidade(gravidade_plausibilidade), prioridade)
    ) %>%
    arrange(prioridade, equipe_responsavel, modulo, nome_controle, COD_REGIAO, COD_SETOR, COD_DR)
}

resumo_combinacoes_estranhas <- alertas_combinacoes_estranhas %>%
  group_by(equipe_responsavel, modulo, nome_controle, variavel_concernida, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_combinacoes_estranhas) == 0) {
  resumo_combinacoes_estranhas <- data.frame(
    equipe_responsavel = character(), modulo = character(), nome_controle = character(),
    variavel_concernida = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_combinacoes_por_modulo <- alertas_combinacoes_estranhas %>%
  group_by(equipe_responsavel, modulo, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_combinacoes_por_modulo) == 0) {
  resumo_combinacoes_por_modulo <- data.frame(
    equipe_responsavel = character(), modulo = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_combinacoes_por_regiao <- alertas_combinacoes_estranhas %>%
  filter(!campo_vazio(COD_REGIAO)) %>%
  group_by(COD_REGIAO, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, equipe_responsavel)

if (nrow(resumo_combinacoes_por_regiao) == 0) {
  resumo_combinacoes_por_regiao <- data.frame(
    COD_REGIAO = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_combinacoes_por_dr <- alertas_combinacoes_estranhas %>%
  filter(!campo_vazio(COD_DR)) %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)

if (nrow(resumo_combinacoes_por_dr) == 0) {
  resumo_combinacoes_por_dr <- data.frame(
    COD_REGIAO = character(), COD_SETOR = character(), COD_DR = character(),
    equipe_responsavel = character(), modulo = character(), alertas = integer(),
    stringsAsFactors = FALSE
  )
}

resumo_combinacoes_por_agente <- alertas_combinacoes_estranhas %>%
  filter(!campo_vazio(agente)) %>%
  group_by(agente, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), agente)

if (nrow(resumo_combinacoes_por_agente) == 0) {
  resumo_combinacoes_por_agente <- data.frame(
    agente = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 12. Salvar saídas
# ------------------------------------------------------------

arquivo_alertas_combinacoes <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "alertas_combinacoes_estranhas", "csv")
arquivo_alertas_combinacoes_rds <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "alertas_combinacoes_estranhas", "rds")
arquivo_resumo_combinacoes <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas", "csv")
arquivo_regras_combinacoes <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "regras_combinacoes_estranhas_executadas", "csv")
arquivo_resumo_modulo <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_por_modulo", "csv")
arquivo_resumo_regiao <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_por_regiao", "csv")
arquivo_resumo_dr <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_por_dr", "csv")
arquivo_resumo_agente <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_por_agente", "csv")
arquivo_html_combinacoes <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "relatorio_combinacoes_estranhas", "html")

salvar_csv_seguro_local(alertas_combinacoes_estranhas, arquivo_alertas_combinacoes)
salvar_rds_seguro_local(alertas_combinacoes_estranhas, arquivo_alertas_combinacoes_rds)
salvar_csv_seguro_local(resumo_combinacoes_estranhas, arquivo_resumo_combinacoes)
salvar_csv_seguro_local(regras_combinacoes_executadas, arquivo_regras_combinacoes)
salvar_csv_seguro_local(resumo_combinacoes_por_modulo, arquivo_resumo_modulo)
salvar_csv_seguro_local(resumo_combinacoes_por_regiao, arquivo_resumo_regiao)
salvar_csv_seguro_local(resumo_combinacoes_por_dr, arquivo_resumo_dr)
salvar_csv_seguro_local(resumo_combinacoes_por_agente, arquivo_resumo_agente)

# ============================================================
# 25_item13_relatorio_html.R
# RGPH4 - Item 13: Relatório HTML das combinações estranhas - Parte 1
# ============================================================
# Objetivo:
# - Gerar apenas o relatório HTML do script 25;
# - Deve ser executado depois do script 25 até o item 12, ou depois que os
#   arquivos CSV/RDS do script 25 já tiverem sido gravados;
# - Serve como bloco separado para evitar que o script 25 fique muito longo.
# ============================================================


# ------------------------------------------------------------
# 1. Verificações iniciais
# ------------------------------------------------------------

if (!exists("id_execucao_plausibilidade")) {
  stop("Objeto 'id_execucao_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_combinacoes_estranhas")) {
  stop("Objeto 'pasta_combinacoes_estranhas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("opcoes_plausibilidade")) {
  opcoes_plausibilidade <- list(
    mostrar_mensagens_console = TRUE,
    limite_linhas_listagem_html = 500
  )
}

if (is.null(opcoes_plausibilidade$limite_linhas_listagem_html)) {
  opcoes_plausibilidade$limite_linhas_listagem_html <- 500
}

if (!dir.exists(pasta_combinacoes_estranhas)) {
  dir.create(pasta_combinacoes_estranhas, recursive = TRUE, showWarnings = FALSE)
}


# ------------------------------------------------------------
# 2. Funções auxiliares mínimas
# ------------------------------------------------------------

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

if (!exists("escapar_html_local")) {
  escapar_html_local <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    return(x)
  }
}

if (!exists("gerar_linhas_tabela_html_local")) {
  gerar_linhas_tabela_html_local <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
    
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
      celulas <- paste0("<td>", escapar_html_local(linha), "</td>", collapse = "")
      paste0("<tr>", celulas, "</tr>")
    })
    
    paste(linhas, collapse = "\n")
  }
}

if (!exists("criar_nome_arquivo_local")) {
  criar_nome_arquivo_local <- function(pasta, prefixo, extensao = "csv") {
    file.path(pasta, paste0(prefixo, ".", extensao))
  }
}

if (!exists("estilo_html_plausibilidade")) {
  estilo_html_plausibilidade <- "
  <style>
    body {
      font-family: Arial, Helvetica, sans-serif;
      margin: 28px;
      background: #f5f7fb;
      color: #1f2933;
    }
    h1 {
      color: #12355b;
      margin-bottom: 4px;
    }
    h2 {
      color: #12355b;
      margin-top: 28px;
      border-bottom: 2px solid #d9e2ec;
      padding-bottom: 6px;
    }
    .subtitulo {
      color: #52606d;
      margin-top: 0;
    }
    .cards {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(180px, 1fr));
      gap: 14px;
      margin: 22px 0;
    }
    .card {
      background: white;
      border-radius: 10px;
      padding: 16px;
      box-shadow: 0 1px 5px rgba(0,0,0,0.08);
      border-left: 6px solid #486581;
    }
    .card.problema { border-left-color: #c0392b; }
    .card.alerta { border-left-color: #f39c12; }
    .card.operacional { border-left-color: #2f80ed; }
    .numero {
      font-size: 26px;
      font-weight: bold;
      margin-bottom: 4px;
    }
    .rotulo {
      color: #52606d;
      font-size: 13px;
    }
    .nota {
      background: #fff7e6;
      border-left: 5px solid #f39c12;
      padding: 12px 14px;
      margin: 18px 0;
      border-radius: 8px;
    }
    table {
      border-collapse: collapse;
      width: 100%;
      background: white;
      margin-top: 10px;
      box-shadow: 0 1px 4px rgba(0,0,0,0.05);
    }
    th, td {
      border: 1px solid #d9e2ec;
      padding: 7px 8px;
      font-size: 12px;
      vertical-align: top;
    }
    th {
      background: #12355b;
      color: white;
      text-align: left;
    }
    tr:nth-child(even) td {
      background: #f8fafc;
    }
    .sem-registros {
      text-align: center;
      color: #52606d;
      font-style: italic;
    }
    .rodape {
      margin-top: 28px;
      color: #52606d;
      font-size: 12px;
    }
  </style>"
}


# ------------------------------------------------------------
# 3. Localizar ou carregar objetos necessários
# ------------------------------------------------------------

arquivo_alertas_combinacoes <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "alertas_combinacoes_estranhas",
  "csv"
)

arquivo_alertas_combinacoes_rds <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "alertas_combinacoes_estranhas",
  "rds"
)

arquivo_resumo_combinacoes <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "resumo_combinacoes_estranhas",
  "csv"
)

arquivo_regras_combinacoes <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "regras_combinacoes_estranhas_executadas",
  "csv"
)

arquivo_resumo_modulo <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "resumo_combinacoes_estranhas_por_modulo",
  "csv"
)

arquivo_resumo_regiao <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "resumo_combinacoes_estranhas_por_regiao",
  "csv"
)

arquivo_resumo_dr <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "resumo_combinacoes_estranhas_por_dr",
  "csv"
)

arquivo_resumo_agente <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "resumo_combinacoes_estranhas_por_agente",
  "csv"
)

arquivo_html_combinacoes <- criar_nome_arquivo_local(
  pasta_combinacoes_estranhas,
  "relatorio_combinacoes_estranhas",
  "html"
)

# Se o script for executado isoladamente, tenta carregar os CSVs já gravados.
if (!exists("alertas_combinacoes_estranhas")) {
  if (file.exists(arquivo_alertas_combinacoes)) {
    alertas_combinacoes_estranhas <- readr::read_csv(arquivo_alertas_combinacoes, show_col_types = FALSE)
  } else {
    alertas_combinacoes_estranhas <- data.frame(stringsAsFactors = FALSE)
  }
}

if (!exists("resumo_combinacoes_estranhas")) {
  if (file.exists(arquivo_resumo_combinacoes)) {
    resumo_combinacoes_estranhas <- readr::read_csv(arquivo_resumo_combinacoes, show_col_types = FALSE)
  } else {
    resumo_combinacoes_estranhas <- data.frame(stringsAsFactors = FALSE)
  }
}

if (!exists("regras_combinacoes_executadas")) {
  if (file.exists(arquivo_regras_combinacoes)) {
    regras_combinacoes_executadas <- readr::read_csv(arquivo_regras_combinacoes, show_col_types = FALSE)
  } else {
    regras_combinacoes_executadas <- data.frame(stringsAsFactors = FALSE)
  }
}

if (!exists("resumo_combinacoes_por_modulo")) {
  if (file.exists(arquivo_resumo_modulo)) {
    resumo_combinacoes_por_modulo <- readr::read_csv(arquivo_resumo_modulo, show_col_types = FALSE)
  } else {
    resumo_combinacoes_por_modulo <- data.frame(stringsAsFactors = FALSE)
  }
}

if (!exists("resumo_combinacoes_por_regiao")) {
  if (file.exists(arquivo_resumo_regiao)) {
    resumo_combinacoes_por_regiao <- readr::read_csv(arquivo_resumo_regiao, show_col_types = FALSE)
  } else {
    resumo_combinacoes_por_regiao <- data.frame(stringsAsFactors = FALSE)
  }
}

if (!exists("resumo_combinacoes_por_dr")) {
  if (file.exists(arquivo_resumo_dr)) {
    resumo_combinacoes_por_dr <- readr::read_csv(arquivo_resumo_dr, show_col_types = FALSE)
  } else {
    resumo_combinacoes_por_dr <- data.frame(stringsAsFactors = FALSE)
  }
}

if (!exists("resumo_combinacoes_por_agente")) {
  if (file.exists(arquivo_resumo_agente)) {
    resumo_combinacoes_por_agente <- readr::read_csv(arquivo_resumo_agente, show_col_types = FALSE)
  } else {
    resumo_combinacoes_por_agente <- data.frame(stringsAsFactors = FALSE)
  }
}


# ------------------------------------------------------------
# 4. Indicadores principais do relatório
# ------------------------------------------------------------

total_alertas <- nrow(alertas_combinacoes_estranhas)

total_prioritarios <- if ("gravidade_plausibilidade" %in% names(alertas_combinacoes_estranhas)) {
  sum(alertas_combinacoes_estranhas$gravidade_plausibilidade %in% c("Prioritário", "Crítico de plausibilidade"), na.rm = TRUE)
} else {
  0
}

total_regras_executadas <- if ("status" %in% names(regras_combinacoes_executadas)) {
  sum(regras_combinacoes_executadas$status == "Executada", na.rm = TRUE)
} else {
  0
}

total_regras_nao_executadas <- if ("status" %in% names(regras_combinacoes_executadas)) {
  sum(regras_combinacoes_executadas$status != "Executada", na.rm = TRUE)
} else {
  0
}

total_modulos <- if ("modulo" %in% names(alertas_combinacoes_estranhas)) {
  length(unique(alertas_combinacoes_estranhas$modulo[!campo_vazio(alertas_combinacoes_estranhas$modulo)]))
} else {
  0
}

total_regioes <- if ("COD_REGIAO" %in% names(alertas_combinacoes_estranhas)) {
  length(unique(alertas_combinacoes_estranhas$COD_REGIAO[!campo_vazio(alertas_combinacoes_estranhas$COD_REGIAO)]))
} else {
  0
}

top_alertas <- head(alertas_combinacoes_estranhas, opcoes_plausibilidade$limite_linhas_listagem_html)
top_dr <- head(resumo_combinacoes_por_dr, 30)
top_agente <- head(resumo_combinacoes_por_agente, 30)


# ------------------------------------------------------------
# 5. Construir relatório HTML
# ------------------------------------------------------------

html_combinacoes <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Combinações Estranhas - Parte 1 - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Relatório de Combinações Estranhas - Parte 1 - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas de combinação</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários/críticos</div></div>
  <div class='card'><div class='numero'>", total_regras_executadas, "</div><div class='rotulo'>Regras executadas</div></div>
  <div class='card alerta'><div class='numero'>", total_regras_nao_executadas, "</div><div class='rotulo'>Regras não executadas</div></div>
  <div class='card operacional'><div class='numero'>", total_modulos, "</div><div class='rotulo'>Módulos com alerta</div></div>
  <div class='card operacional'><div class='numero'>", total_regioes, "</div><div class='rotulo'>Regiões com alerta</div></div>
</div>

<div class='nota'>
Este relatório identifica apenas os pontos 1 a 6 das combinações estranhas: parentesco e composição do agregado, idade x parentesco, idade x documentos, parentes biológicos, idade x frequência escolar e idade x nível escolar. As regras posteriores ficam no script 25b.
</div>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Variáveis</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_combinacoes_estranhas,
    c("equipe_responsavel", "modulo", "nome_controle", "variavel_concernida", "gravidade_plausibilidade", "prioridade", "alertas"),
    "Nenhum alerta de combinação encontrado."
  ), "
</table>

<h2>Regras executadas</h2>
<table>
  <tr><th>Controle</th><th>Módulo</th><th>Equipe</th><th>Variáveis</th><th>Universo avaliado</th><th>Alertas</th><th>Status</th><th>Observação</th></tr>
  ", gerar_linhas_tabela_html_local(
    regras_combinacoes_executadas,
    c("nome_controle", "modulo", "equipe_responsavel", "variavel_concernida", "universo_avaliado", "alertas", "status", "observacao"),
    "Nenhuma regra registrada."
  ), "
</table>

<h2>Resumo por módulo</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_combinacoes_por_modulo,
    c("equipe_responsavel", "modulo", "gravidade_plausibilidade", "prioridade", "alertas"),
    "Nenhum alerta por módulo."
  ), "
</table>

<h2>Resumo por região</h2>
<table>
  <tr><th>Região</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_combinacoes_por_regiao,
    c("COD_REGIAO", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por região."
  ), "
</table>

<h2>Ranking por DR</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>DR</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_dr,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por DR."
  ), "
</table>

<h2>Ranking por agente</h2>
<table>
  <tr><th>Agente</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_agente,
    c("agente", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por agente."
  ), "
</table>

<h2>Alertas detalhados</h2>
<p class='subtitulo'>Mostrando no máximo ", opcoes_plausibilidade$limite_linhas_listagem_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>Prioridade</th><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Região</th><th>Setor</th><th>DR</th><th>Agregado</th><th>Indivíduo</th><th>Variáveis</th><th>Valores observados</th><th>Ação proposta</th>
  </tr>
  ", gerar_linhas_tabela_html_local(
    top_alertas,
    c("prioridade", "equipe_responsavel", "modulo", "nome_controle", "COD_REGIAO", "COD_SETOR", "COD_DR", "AFA000", "INA000", "variavel_concernida", "valores_observados", "acao_proposta"),
    "Nenhum alerta detalhado."
  ), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Alertas detalhados CSV</td><td>", escapar_html_local(arquivo_alertas_combinacoes), "</td></tr>
  <tr><td>Alertas detalhados RDS</td><td>", escapar_html_local(arquivo_alertas_combinacoes_rds), "</td></tr>
  <tr><td>Resumo por regra CSV</td><td>", escapar_html_local(arquivo_resumo_combinacoes), "</td></tr>
  <tr><td>Regras executadas CSV</td><td>", escapar_html_local(arquivo_regras_combinacoes), "</td></tr>
  <tr><td>Resumo por módulo CSV</td><td>", escapar_html_local(arquivo_resumo_modulo), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_resumo_regiao), "</td></tr>
  <tr><td>Resumo por DR CSV</td><td>", escapar_html_local(arquivo_resumo_dr), "</td></tr>
  <tr><td>Resumo por agente CSV</td><td>", escapar_html_local(arquivo_resumo_agente), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_local(arquivo_html_combinacoes), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 25_item13_relatorio_html.R. Esta é a Parte 1 das regras de combinações estranhas; a Parte 2 está no script 25b.
</p>

</body>
</html>"
)

writeLines(html_combinacoes, arquivo_html_combinacoes, useBytes = TRUE)


# ------------------------------------------------------------
# 6. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Relatório HTML das combinações estranhas - parte 1 gerado\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas:", total_alertas, "\n")
  cat("Alertas prioritários/críticos:", total_prioritarios, "\n")
  cat("Regras executadas:", total_regras_executadas, "\n")
  cat("Regras não executadas:", total_regras_nao_executadas, "\n")
  cat("Relatório HTML:", arquivo_html_combinacoes, "\n")
  cat("============================================================\n")
}

