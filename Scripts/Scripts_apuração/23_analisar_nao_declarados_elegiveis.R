# ============================================================
# 23_analisar_nao_declarados_elegiveis.R
# RGPH4 - Análise de não declarados em universos elegíveis
# ============================================================
# Objetivo:
# - Identificar campos vazios que representam não declaração verdadeira,
#   isto é, perguntas vazias quando a pessoa/agregado era elegível para responder;
# - Respeitar os universos de idade, sexo e fluxo de preenchimento;
# - Gerar alertas padronizados para a sala de veille;
# - Gerar CSVs e relatório HTML com a mesma lógica visual da etapa de validação.
#
# Esta etapa não trata valor fora de domínio nem quebra formal de XML/CAPI.
# Ela identifica lacunas em registros formalmente válidos, úteis para a análise
# de plausibilidade e acompanhamento da qualidade do preenchimento.
#
# Deve ser executado depois de:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
#   22_criar_variaveis_derivadas_plausibilidade.R
#   22b_criar_indicador_idade_presumida.R  # recomendado, mas não obrigatório
# ============================================================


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

if (!exists("pasta_nao_declarados")) {
  stop("Objeto 'pasta_nao_declarados' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!dir.exists(pasta_nao_declarados)) {
  dir.create(pasta_nao_declarados, recursive = TRUE, showWarnings = FALSE)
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

em_codigos <- function(x, codigos) {
  !campo_vazio(x) & trimws(as.character(x)) %in% as.character(codigos)
}

cond_to_ids <- function(cond) {
  cond[is.na(cond)] <- FALSE
  which(cond)
}

primeira_variavel_existente <- function(df, candidatos) {
  candidatos[candidatos %in% names(df)][1]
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

criar_nome_arquivo_local <- function(pasta, prefixo, extensao = "csv") {
  file.path(
    pasta,
    paste0(prefixo, "_", id_execucao_plausibilidade, ".", extensao)
  )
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

alertas_nao_declarados <- criar_alertas_vazio_local()

regras_nao_declarados_executadas <- data.frame(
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

registrar_execucao_regra <- function(nome_controle, modulo, equipe, variavel, universo_avaliado, alertas, status = "Executada", observacao = "") {
  regras_nao_declarados_executadas <<- bind_rows(
    regras_nao_declarados_executadas,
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
                              observacao = "Campo vazio no universo elegível.") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) return(NULL)
  
  novas <- data.frame(
    id_execucao = rep(id_execucao_plausibilidade, length(ids)),
    data_execucao = rep(as.character(data_hora_execucao_plausibilidade), length(ids)),
    equipe_responsavel = rep(equipe, length(ids)),
    modulo = rep(modulo, length(ids)),
    tipo_alerta = rep("Não declarado elegível", length(ids)),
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
  
  alertas_nao_declarados <<- bind_rows(alertas_nao_declarados, novas)
}

aplicar_regra_missing <- function(df, cond_universo, variavel, nome_controle, modulo, equipe,
                                  unidade_analise = "individuo", variaveis_contexto = character(),
                                  gravidade = "Atenção", acao = "Revisar centralmente",
                                  observacao = "Campo vazio no universo elegível.") {
  
  if (is.null(df) || nrow(df) == 0) {
    registrar_execucao_regra(nome_controle, modulo, equipe, variavel, 0, 0, "Não executada", "Base vazia.")
    return(NULL)
  }
  
  if (!(variavel %in% names(df))) {
    registrar_execucao_regra(nome_controle, modulo, equipe, variavel, 0, 0, "Não executada", paste0("Variável ", variavel, " ausente na base."))
    return(NULL)
  }
  
  cond_universo[is.na(cond_universo)] <- FALSE
  universo_ids <- which(cond_universo)
  alerta_ids <- which(cond_universo & campo_vazio(df[[variavel]]))
  
  variaveis_alerta <- unique(c(variavel, variaveis_contexto))
  
  adicionar_alertas(
    df = df,
    ids = alerta_ids,
    modulo = modulo,
    equipe = equipe,
    unidade_analise = unidade_analise,
    nome_controle = nome_controle,
    variaveis = variaveis_alerta,
    gravidade = gravidade,
    acao = acao,
    observacao = observacao
  )
  
  registrar_execucao_regra(
    nome_controle = nome_controle,
    modulo = modulo,
    equipe = equipe,
    variavel = variavel,
    universo_avaliado = length(universo_ids),
    alertas = length(alerta_ids),
    status = "Executada",
    observacao = observacao
  )
}


# ------------------------------------------------------------
# 4. Carregar bases derivadas
# ------------------------------------------------------------
# Ordem de prioridade alinhada à estrutura definida no script 20:
#   1) objeto já existente em memória;
#   2) lista final gerada pelo 22b, com indicador de idade presumida;
#   3) lista gerada pelo 22;
#   4) arquivo-lista mais recente disponível em 02_bases_plausibilidade.
# ------------------------------------------------------------

if (exists("bases_plausibilidade_derivadas")) {
  bases_derivadas <- bases_plausibilidade_derivadas
  arquivo_bases_derivadas <- NA_character_
} else {
  arquivos_candidatos_bases_derivadas <- c(
    file.path(
      pasta_variaveis_derivadas,
      paste0("bases_plausibilidade_derivadas_com_indicador_idade_presumida_lista_", id_execucao_plausibilidade, ".rds")
    ),
    file.path(
      pasta_variaveis_derivadas,
      paste0("bases_plausibilidade_derivadas_lista_", id_execucao_plausibilidade, ".rds")
    )
  )

  arquivos_candidatos_bases_derivadas <- arquivos_candidatos_bases_derivadas[
    file.exists(arquivos_candidatos_bases_derivadas)
  ]

  arquivo_bases_derivadas <- if (length(arquivos_candidatos_bases_derivadas) > 0) {
    arquivos_candidatos_bases_derivadas[1]
  } else {
    NA_character_
  }

  if (is.na(arquivo_bases_derivadas) || !file.exists(arquivo_bases_derivadas)) {
    arquivo_bases_derivadas <- obter_arquivo_mais_recente_local(
      pasta_variaveis_derivadas,
      "^bases_plausibilidade_derivadas_com_indicador_idade_presumida_lista_.*\\.rds$"
    )
  }

  if (is.na(arquivo_bases_derivadas) || !file.exists(arquivo_bases_derivadas)) {
    arquivo_bases_derivadas <- obter_arquivo_mais_recente_local(
      pasta_variaveis_derivadas,
      "^bases_plausibilidade_derivadas_lista_.*\\.rds$"
    )
  }

  if (is.na(arquivo_bases_derivadas) || !file.exists(arquivo_bases_derivadas)) {
    stop(
      "Lista de bases derivadas não encontrada em: ", pasta_variaveis_derivadas,
      "
Execute antes os scripts 22 e 22b.",
      call. = FALSE
    )
  }

  bases_derivadas <- readRDS(arquivo_bases_derivadas)
}

if (!is.list(bases_derivadas)) {
  stop("O arquivo de bases derivadas não contém uma lista de bases: ", arquivo_bases_derivadas, call. = FALSE)
}


individuo_df <- if ("individuo" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$individuo, stringsAsFactors = FALSE) else data.frame()
agregado_df <- if ("agregado" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$agregado, stringsAsFactors = FALSE) else data.frame()
alojamento_df <- if ("alojamento" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$alojamento, stringsAsFactors = FALSE) else data.frame()
edificio_df <- if ("edificio" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$edificio, stringsAsFactors = FALSE) else data.frame()
emigracao_df <- if ("agregado_emigracao" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$agregado_emigracao, stringsAsFactors = FALSE) else data.frame()
mortalidade_df <- if ("agregado_mortalidade" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$agregado_mortalidade, stringsAsFactors = FALSE) else data.frame()


# ------------------------------------------------------------
# 5. Variáveis de apoio para indivíduo
# ------------------------------------------------------------

idade <- get_num(individuo_df, "IDADE_REVOLU_PLAUSIBILIDADE")
sexo <- get_chr(individuo_df, "IND0030")
ind0240 <- get_chr(individuo_df, "IND0240")
statut15 <- get_num(individuo_df, "STATUT_ACTIVITE_15_PLAUS")
ind0480 <- get_chr(individuo_df, "IND0480")

universo_todos_ind <- rep(TRUE, nrow(individuo_df))
universo_3mais <- !is.na(idade) & idade >= 3
universo_5mais <- !is.na(idade) & idade >= 5
universo_15mais <- !is.na(idade) & idade >= 15
universo_mulher_12mais <- eq_codigo(sexo, 2) & !is.na(idade) & idade >= 12
universo_mulher_12_49 <- eq_codigo(sexo, 2) & !is.na(idade) & idade >= 12 & idade <= 49
universo_ocupado_15mais <- universo_15mais & !is.na(statut15) & statut15 == 1


# ------------------------------------------------------------
# 6. Não declarados básicos do indivíduo
# ------------------------------------------------------------

aplicar_regra_missing(
  individuo_df, universo_todos_ind, "IND0030",
  "Sexo não declarado",
  "individuo", "C", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "IND0030 deveria estar preenchida para todos os indivíduos."
)

aplicar_regra_missing(
  individuo_df, universo_todos_ind, "IND0060",
  "Parentesco com chefe do agregado não declarado",
  "individuo", "C", "individuo",
  c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "IND0060 deveria estar preenchida para todos os indivíduos listados."
)

# Idade não determinada é tratada como alerta próprio, pois pode ter ocorrido
# por ausência de data de nascimento, idade em anos e idade em meses.
if (nrow(individuo_df) > 0) {
  ids_idade_na <- cond_to_ids(is.na(idade))
  adicionar_alertas(
    individuo_df, ids_idade_na,
    "individuo", "C", "individuo",
    "Idade não determinada",
    c("IND0071", "IND0072", "IND0073", "IND0081", "IND0082", "IDADE_REVOLU_PLAUSIBILIDADE"),
    "Prioritário", "Verificar com supervisor",
    "Não foi possível determinar idade por data de nascimento, idade em anos ou idade em meses."
  )
  registrar_execucao_regra("Idade não determinada", "individuo", "C", "IDADE_REVOLU_PLAUSIBILIDADE", nrow(individuo_df), length(ids_idade_na), "Executada", "Pessoa sem idade derivada para plausibilidade.")
}


# ------------------------------------------------------------
# 7. Não declarados de educação
# ------------------------------------------------------------

aplicar_regra_missing(
  individuo_df, universo_3mais, "IND0240",
  "Frequência escolar atual não declarada para pessoa de 3 anos ou mais",
  "individuo_educacao", "C", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0030"),
  "Atenção", "Revisar centralmente",
  "IND0240 deveria estar preenchida para pessoas de 3 anos ou mais."
)

# Nível/ano frequentado atualmente.
if (nrow(individuo_df) > 0) {
  cond_nivel_atual <- !is.na(idade) & idade >= 5 & eq_codigo(ind0240, 1)
  if ("TOT_ANNEES_FREQUENTE_1_PLAUS" %in% names(individuo_df)) {
    ids <- cond_to_ids(cond_nivel_atual & is.na(get_num(individuo_df, "TOT_ANNEES_FREQUENTE_1_PLAUS")))
    adicionar_alertas(
      individuo_df, ids,
      "individuo_educacao", "C", "individuo",
      "Nível/ano atualmente frequentado não declarado",
      c("IND0240", "IND0251", "IND0252", "IND0253", "IND0254", "IND0255", "IND0256", "TOT_ANNEES_FREQUENTE_1_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE"),
      "Atenção", "Revisar centralmente",
      "Pessoa de 5 anos ou mais que frequenta escola, mas sem nível/ano frequentado derivável."
    )
    registrar_execucao_regra("Nível/ano atualmente frequentado não declarado", "individuo_educacao", "C", "TOT_ANNEES_FREQUENTE_1_PLAUS", sum(cond_nivel_atual, na.rm = TRUE), length(ids), "Executada", "Universo: 5 anos ou mais e IND0240=1.")
  } else {
    registrar_execucao_regra("Nível/ano atualmente frequentado não declarado", "individuo_educacao", "C", "TOT_ANNEES_FREQUENTE_1_PLAUS", 0, 0, "Não executada", "Variável derivada ausente.")
  }
}

# Nível/ano anteriormente frequentado.
if (nrow(individuo_df) > 0) {
  cond_nivel_anterior <- !is.na(idade) & idade >= 5 & eq_codigo(ind0240, 2)
  if ("TOT_ANNEES_FREQUENTE_2_PLAUS" %in% names(individuo_df)) {
    ids <- cond_to_ids(cond_nivel_anterior & is.na(get_num(individuo_df, "TOT_ANNEES_FREQUENTE_2_PLAUS")))
    adicionar_alertas(
      individuo_df, ids,
      "individuo_educacao", "C", "individuo",
      "Nível/ano anteriormente frequentado não declarado",
      c("IND0240", "IND0261", "IND0262", "IND0263", "IND0264", "IND0265", "IND0266", "TOT_ANNEES_FREQUENTE_2_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE"),
      "Atenção", "Revisar centralmente",
      "Pessoa de 5 anos ou mais que não frequenta escola, mas sem nível/ano anterior derivável."
    )
    registrar_execucao_regra("Nível/ano anteriormente frequentado não declarado", "individuo_educacao", "C", "TOT_ANNEES_FREQUENTE_2_PLAUS", sum(cond_nivel_anterior, na.rm = TRUE), length(ids), "Executada", "Universo: 5 anos ou mais e IND0240=2.")
  } else {
    registrar_execucao_regra("Nível/ano anteriormente frequentado não declarado", "individuo_educacao", "C", "TOT_ANNEES_FREQUENTE_2_PLAUS", 0, 0, "Não executada", "Variável derivada ausente.")
  }
}


# ------------------------------------------------------------
# 8. Não declarados no fluxo de atividade econômica
# ------------------------------------------------------------

aplicar_regra_missing(
  individuo_df, universo_5mais, "IND0350",
  "Trabalho remunerado não declarado para pessoa de 5 anos ou mais",
  "individuo_trabalho", "D", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0350 deveria estar preenchida para pessoas de 5 anos ou mais."
)

ind0350 <- get_chr(individuo_df, "IND0350")
ind0361 <- get_chr(individuo_df, "IND0361")
ind0362 <- get_chr(individuo_df, "IND0362")
ind0363 <- get_chr(individuo_df, "IND0363")
ind0364 <- get_chr(individuo_df, "IND0364")
ind0365 <- get_chr(individuo_df, "IND0365")
ind0366 <- get_chr(individuo_df, "IND0366")
ind0367 <- get_chr(individuo_df, "IND0367")
ind0368 <- get_chr(individuo_df, "IND0368")
ind0369 <- get_chr(individuo_df, "IND0369")

aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2), "IND0361", "Cobertura de trabalho IND0361 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0361 deveria estar preenchida quando IND0350=2 para pessoa de 5 anos ou mais.")
aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2), "IND0362", "Cobertura de trabalho IND0362 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IND0361", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0362 deveria estar preenchida no fluxo de cobertura de trabalho.")
aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2), "IND0363", "Cobertura de trabalho IND0363 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IND0361", "IND0362", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0363 deveria estar preenchida no fluxo de cobertura de trabalho.")
aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2) & eq_codigo(ind0363, 2), "IND0364", "Cobertura de trabalho IND0364 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IND0361", "IND0362", "IND0363", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0364 deveria estar preenchida no fluxo de cobertura de trabalho.")
aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2) & eq_codigo(ind0363, 2) & eq_codigo(ind0364, 2), "IND0365", "Cobertura de trabalho IND0365 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0365 deveria estar preenchida no fluxo de cobertura de trabalho.")
aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2) & eq_codigo(ind0363, 2) & eq_codigo(ind0364, 2) & eq_codigo(ind0365, 2), "IND0366", "Cobertura de trabalho IND0366 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0366 deveria estar preenchida no fluxo de cobertura de trabalho.")
aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2) & eq_codigo(ind0363, 2) & eq_codigo(ind0364, 2) & eq_codigo(ind0365, 2) & eq_codigo(ind0366, 2), "IND0367", "Cobertura de trabalho IND0367 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365", "IND0366", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0367 deveria estar preenchida no fluxo de cobertura de trabalho.")
aplicar_regra_missing(individuo_df, universo_5mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2) & eq_codigo(ind0363, 2) & eq_codigo(ind0364, 2) & eq_codigo(ind0365, 2) & eq_codigo(ind0366, 2) & eq_codigo(ind0367, 2), "IND0368", "Cobertura de trabalho IND0368 não declarada", "individuo_trabalho", "D", "individuo", c("IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365", "IND0366", "IND0367", "IDADE_REVOLU_PLAUSIBILIDADE"), "Atenção", "Revisar centralmente", "IND0368 deveria estar preenchida no fluxo de cobertura de trabalho.")

aplicar_regra_missing(
  individuo_df,
  universo_15mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2) & eq_codigo(ind0363, 2) & eq_codigo(ind0364, 2) & eq_codigo(ind0365, 2) & eq_codigo(ind0366, 2) & eq_codigo(ind0367, 2) & eq_codigo(ind0368, 2),
  "IND0369",
  "Trabalho em negócio pessoal IND0369 não declarado",
  "individuo_trabalho", "D", "individuo",
  c("IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365", "IND0366", "IND0367", "IND0368", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0369 deveria estar preenchida para pessoas de 15 anos ou mais que responderam não nas perguntas anteriores de trabalho."
)

aplicar_regra_missing(
  individuo_df,
  universo_15mais & eq_codigo(ind0350, 2) & eq_codigo(ind0361, 2) & eq_codigo(ind0362, 2) & eq_codigo(ind0363, 2) & eq_codigo(ind0364, 2) & eq_codigo(ind0365, 2) & eq_codigo(ind0366, 2) & eq_codigo(ind0367, 2) & eq_codigo(ind0368, 2) & em_codigos(ind0369, c(1, 2)),
  "IND0370",
  "Razão da ausência de trabalho IND0370 não declarada",
  "individuo_trabalho", "D", "individuo",
  c("IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365", "IND0366", "IND0367", "IND0368", "IND0369", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0370 deveria estar preenchida para pessoas de 15 anos ou mais no fluxo aplicável."
)


# ------------------------------------------------------------
# 9. Não declarados de profissão, atividade, categoria e rendimento
# ------------------------------------------------------------

aplicar_regra_missing(
  individuo_df, universo_ocupado_15mais, "IND0400",
  "Profissão principal não declarada para ocupado de 15 anos ou mais",
  "individuo_trabalho", "D", "individuo",
  c("STATUT_ACTIVITE_15_PLAUS", "ACTIF_OCCUPE_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Prioritário", "Revisar centralmente",
  "IND0400 deveria estar preenchida para pessoa ocupada de 15 anos ou mais."
)

aplicar_regra_missing(
  individuo_df, universo_ocupado_15mais, "IND0410",
  "Atividade principal da empresa não declarada para ocupado de 15 anos ou mais",
  "individuo_trabalho", "D", "individuo",
  c("STATUT_ACTIVITE_15_PLAUS", "ACTIF_OCCUPE_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Prioritário", "Revisar centralmente",
  "IND0410 deveria estar preenchida para pessoa ocupada de 15 anos ou mais."
)

aplicar_regra_missing(
  individuo_df, universo_ocupado_15mais, "IND0420",
  "Categoria socioprofissional não declarada para ocupado de 15 anos ou mais",
  "individuo_trabalho", "D", "individuo",
  c("STATUT_ACTIVITE_15_PLAUS", "ACTIF_OCCUPE_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Prioritário", "Revisar centralmente",
  "IND0420 deveria estar preenchida para pessoa ocupada de 15 anos ou mais."
)

aplicar_regra_missing(
  individuo_df, universo_ocupado_15mais, "IND0430",
  "Setor institucional não declarado para ocupado de 15 anos ou mais",
  "individuo_trabalho", "D", "individuo",
  c("STATUT_ACTIVITE_15_PLAUS", "ACTIF_OCCUPE_PLAUS", "IND0420", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Prioritário", "Revisar centralmente",
  "IND0430 deveria estar preenchida para pessoa ocupada de 15 anos ou mais quando aplicável."
)

aplicar_regra_missing(
  individuo_df, universo_15mais, "IND0440",
  "Rendimento mensal habitual não declarado para pessoa de 15 anos ou mais",
  "individuo_trabalho", "D", "individuo",
  c("STATUT_ACTIVITE_15_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0440 deveria estar preenchida para pessoa de 15 anos ou mais, conforme especificação de controle."
)

aplicar_regra_missing(
  individuo_df, universo_15mais, "IND0450",
  "Rendimento mensal percebido não declarado para pessoa de 15 anos ou mais",
  "individuo_trabalho", "D", "individuo",
  c("STATUT_ACTIVITE_15_PLAUS", "IND0440", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0450 deveria estar preenchida para pessoa de 15 anos ou mais, conforme especificação de controle."
)


# ------------------------------------------------------------
# 10. Não declarados de fecundidade
# ------------------------------------------------------------

aplicar_regra_missing(
  individuo_df, universo_mulher_12mais, "IND0480",
  "Declaração de nascidos vivos não preenchida para mulher de 12 anos ou mais",
  "individuo_fecundidade", "D", "individuo",
  c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Prioritário", "Revisar centralmente",
  "IND0480 deveria estar preenchida para mulheres de 12 anos ou mais."
)

aplicar_regra_missing(
  individuo_df, universo_mulher_12mais & eq_codigo(ind0480, 1), "IND0490",
  "Total de filhos nascidos vivos não declarado",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0030", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Prioritário", "Revisar centralmente",
  "IND0490 deveria estar preenchida quando IND0480=1."
)

aplicar_regra_missing(
  individuo_df, universo_mulher_12mais & eq_codigo(ind0480, 1), "IND0501",
  "Filhos homens nascidos vivos não declarado",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0490", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0501 deveria estar preenchida quando IND0480=1."
)

aplicar_regra_missing(
  individuo_df, universo_mulher_12mais & eq_codigo(ind0480, 1), "IND0502",
  "Filhas mulheres nascidas vivas não declarado",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0490", "IND0501", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0502 deveria estar preenchida quando IND0480=1."
)

aplicar_regra_missing(
  individuo_df, universo_mulher_12mais & eq_codigo(ind0480, 1), "IND0511",
  "Filhos homens sobreviventes não declarado",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0501", "IND0502", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0511 deveria estar preenchida quando IND0480=1."
)

aplicar_regra_missing(
  individuo_df, universo_mulher_12mais & eq_codigo(ind0480, 1), "IND0512",
  "Filhas mulheres sobreviventes não declarado",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0501", "IND0502", "IND0511", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0512 deveria estar preenchida quando IND0480=1."
)

# Nascimentos nos últimos 12 meses: nomes podem variar. O script procura
# primeiro IN_113A e depois alternativas conhecidas, sem interromper se ausentes.
var_nasc_12m <- primeira_variavel_existente(individuo_df, c("IN_113A", "IN113A", "IND0513", "IND0510"))
if (!is.na(var_nasc_12m)) {
  aplicar_regra_missing(
    individuo_df, universo_mulher_12_49, var_nasc_12m,
    "Nascimentos vivos nos últimos 12 meses não declarado",
    "individuo_fecundidade", "D", "individuo",
    c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE"),
    "Atenção", "Revisar centralmente",
    "Pergunta sobre nascimentos vivos nos últimos 12 meses deveria estar preenchida para mulheres de 12 a 49 anos."
  )
} else {
  registrar_execucao_regra("Nascimentos vivos nos últimos 12 meses não declarado", "individuo_fecundidade", "D", "IN_113A/alternativas", 0, 0, "Não executada", "Nenhuma variável candidata encontrada na base.")
}

aplicar_regra_missing(
  individuo_df, universo_mulher_12mais & eq_codigo(ind0480, 1), "IND0520",
  "Data de nascimento do último filho nascido vivo não declarada",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0490", "IDADE_REVOLU_PLAUSIBILIDADE"),
  "Atenção", "Revisar centralmente",
  "IND0520 deveria estar preenchida quando a mulher declarou ter tido nascidos vivos."
)


# ------------------------------------------------------------
# 11. Não declarados de agregado, emigração e mortalidade
# ------------------------------------------------------------

# Agregado: variáveis principais de quantidades e ocorrência, se existirem.
aplicar_regra_missing(
  agregado_df, rep(TRUE, nrow(agregado_df)), "AFH001",
  "Número de pessoas no agregado não declarado",
  "agregado", "B", "agregado",
  c("AFA000"),
  "Prioritário", "Verificar com supervisor",
  "AFH001 deveria estar preenchida para agregados familiares."
)

aplicar_regra_missing(
  agregado_df, rep(TRUE, nrow(agregado_df)), "AFF001",
  "Ocorrência de emigração internacional no agregado não declarada",
  "agregado", "B", "agregado",
  c("AFA000", "AFH001"),
  "Atenção", "Revisar centralmente",
  "AFF001 deveria indicar se há emigrantes internacionais no agregado."
)

aplicar_regra_missing(
  agregado_df, eq_codigo(get_chr(agregado_df, "AFF001"), 1), "AFF002",
  "Quantidade de emigrantes internacionais não declarada",
  "agregado", "B", "agregado",
  c("AFA000", "AFF001"),
  "Atenção", "Revisar centralmente",
  "AFF002 deveria estar preenchida quando AFF001=1."
)

aplicar_regra_missing(
  agregado_df, rep(TRUE, nrow(agregado_df)), "AFG001",
  "Ocorrência de óbito no agregado não declarada",
  "agregado", "B", "agregado",
  c("AFA000", "AFH001"),
  "Atenção", "Revisar centralmente",
  "AFG001 deveria indicar se houve óbito no agregado no período de referência."
)

aplicar_regra_missing(
  agregado_df, eq_codigo(get_chr(agregado_df, "AFG001"), 1), "AFG002",
  "Quantidade de óbitos no agregado não declarada",
  "agregado", "B", "agregado",
  c("AFA000", "AFG001"),
  "Atenção", "Revisar centralmente",
  "AFG002 deveria estar preenchida quando AFG001=1."
)

# Emigração internacional: principais campos do registro detalhado.
vars_emigracao_obrigatorias <- c("EMA001", "EMA002", "EMA003", "EMA004", "EMA004A", "EMA005", "EMA006", "EMA007", "EMA008", "EMA009", "EMA010")
for (v in vars_emigracao_obrigatorias) {
  aplicar_regra_missing(
    emigracao_df, rep(TRUE, nrow(emigracao_df)), v,
    paste0("Campo ", v, " não declarado no registro de emigração"),
    "agregado_emigracao", "B", "emigrante",
    c("AFA000", "EMA000"),
    "Atenção", "Revisar centralmente",
    paste0(v, " deveria estar preenchida para cada emigrante internacional registrado.")
  )
}

# Mortalidade: principais campos do registro detalhado.
vars_mortalidade_obrigatorias <- c("MOA001", "MOA002A", "MOA005", "MOA009")
for (v in vars_mortalidade_obrigatorias) {
  aplicar_regra_missing(
    mortalidade_df, rep(TRUE, nrow(mortalidade_df)), v,
    paste0("Campo ", v, " não declarado no registro de mortalidade"),
    "agregado_mortalidade", "B", "obito",
    c("AFA000", "MOA000"),
    "Atenção", "Revisar centralmente",
    paste0(v, " deveria estar preenchida para cada óbito registrado.")
  )
}

aplicar_regra_missing(
  mortalidade_df, eq_codigo(get_chr(mortalidade_df, "MOA002A"), 1), "MOA002",
  "Idade em dias do falecido não declarada",
  "agregado_mortalidade", "B", "obito",
  c("MOA002A", "AFA000", "MOA000"),
  "Atenção", "Revisar centralmente",
  "MOA002 deveria estar preenchida quando MOA002A=1."
)

aplicar_regra_missing(
  mortalidade_df, eq_codigo(get_chr(mortalidade_df, "MOA002A"), 2), "MOA003",
  "Idade em meses do falecido não declarada",
  "agregado_mortalidade", "B", "obito",
  c("MOA002A", "AFA000", "MOA000"),
  "Atenção", "Revisar centralmente",
  "MOA003 deveria estar preenchida quando MOA002A=2."
)

aplicar_regra_missing(
  mortalidade_df, eq_codigo(get_chr(mortalidade_df, "MOA002A"), 3), "MOA004",
  "Idade em anos do falecido não declarada",
  "agregado_mortalidade", "B", "obito",
  c("MOA002A", "AFA000", "MOA000"),
  "Atenção", "Revisar centralmente",
  "MOA004 deveria estar preenchida quando MOA002A=3."
)

aplicar_regra_missing(
  mortalidade_df, eq_codigo(get_chr(mortalidade_df, "MOA005"), 1), "MOA006",
  "Data de falecimento não declarada",
  "agregado_mortalidade", "B", "obito",
  c("MOA005", "AFA000", "MOA000"),
  "Atenção", "Revisar centralmente",
  "MOA006 deveria estar preenchida quando MOA005=1."
)

aplicar_regra_missing(
  mortalidade_df,
  get_num(mortalidade_df, "UNIVERSO_MORTALIDADE_MATERNA_PLAUS") == 1,
  "MOC002",
  "Mortalidade materna não declarada para óbito de mulher de 12 a 49 anos",
  "agregado_mortalidade", "B", "obito",
  c("MOA001", "IDADE_FALECIDO_ANOS_PLAUS", "AFA000", "MOA000"),
  "Prioritário", "Revisar centralmente",
  "MOC002 deveria estar preenchida para óbito de mulher de 12 a 49 anos."
)


# ------------------------------------------------------------
# 12. Padronizar e resumir alertas
# ------------------------------------------------------------

if (nrow(alertas_nao_declarados) > 0) {
  alertas_nao_declarados <- alertas_nao_declarados %>%
    mutate(
      prioridade = as.integer(prioridade),
      prioridade = ifelse(is.na(prioridade), prioridade_por_gravidade(gravidade_plausibilidade), prioridade)
    ) %>%
    arrange(prioridade, equipe_responsavel, modulo, nome_controle, COD_REGIAO, COD_SETOR, COD_DR)
}

resumo_nao_declarados <- alertas_nao_declarados %>%
  group_by(equipe_responsavel, modulo, nome_controle, variavel_concernida, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_nao_declarados) == 0) {
  resumo_nao_declarados <- data.frame(
    equipe_responsavel = character(), modulo = character(), nome_controle = character(),
    variavel_concernida = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_nao_declarados_por_modulo <- alertas_nao_declarados %>%
  group_by(equipe_responsavel, modulo, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_nao_declarados_por_modulo) == 0) {
  resumo_nao_declarados_por_modulo <- data.frame(
    equipe_responsavel = character(), modulo = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_nao_declarados_por_regiao <- alertas_nao_declarados %>%
  filter(!campo_vazio(COD_REGIAO)) %>%
  group_by(COD_REGIAO, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, equipe_responsavel)

if (nrow(resumo_nao_declarados_por_regiao) == 0) {
  resumo_nao_declarados_por_regiao <- data.frame(
    COD_REGIAO = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_nao_declarados_por_dr <- alertas_nao_declarados %>%
  filter(!campo_vazio(COD_DR)) %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)

if (nrow(resumo_nao_declarados_por_dr) == 0) {
  resumo_nao_declarados_por_dr <- data.frame(
    COD_REGIAO = character(), COD_SETOR = character(), COD_DR = character(),
    equipe_responsavel = character(), modulo = character(), alertas = integer(),
    stringsAsFactors = FALSE
  )
}

resumo_nao_declarados_por_agente <- alertas_nao_declarados %>%
  filter(!campo_vazio(agente)) %>%
  group_by(agente, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), agente)

if (nrow(resumo_nao_declarados_por_agente) == 0) {
  resumo_nao_declarados_por_agente <- data.frame(
    agente = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 13. Salvar saídas
# ------------------------------------------------------------

arquivo_alertas_nao_declarados <- criar_nome_arquivo_local(pasta_nao_declarados, "alertas_nao_declarados", "csv")
arquivo_alertas_nao_declarados_rds <- criar_nome_arquivo_local(pasta_nao_declarados, "alertas_nao_declarados", "rds")
arquivo_resumo_nao_declarados <- criar_nome_arquivo_local(pasta_nao_declarados, "resumo_nao_declarados", "csv")
arquivo_resumo_modulo <- criar_nome_arquivo_local(pasta_nao_declarados, "resumo_nao_declarados_por_modulo", "csv")
arquivo_resumo_regiao <- criar_nome_arquivo_local(pasta_nao_declarados, "resumo_nao_declarados_por_regiao", "csv")
arquivo_resumo_dr <- criar_nome_arquivo_local(pasta_nao_declarados, "resumo_nao_declarados_por_dr", "csv")
arquivo_resumo_agente <- criar_nome_arquivo_local(pasta_nao_declarados, "resumo_nao_declarados_por_agente", "csv")
arquivo_regras_executadas <- criar_nome_arquivo_local(pasta_nao_declarados, "regras_nao_declarados_executadas", "csv")
arquivo_html_nao_declarados <- criar_nome_arquivo_local(pasta_nao_declarados, "relatorio_nao_declarados", "html")

salvar_csv_seguro_local(alertas_nao_declarados, arquivo_alertas_nao_declarados)
salvar_rds_seguro_local(alertas_nao_declarados, arquivo_alertas_nao_declarados_rds)
salvar_csv_seguro_local(resumo_nao_declarados, arquivo_resumo_nao_declarados)
salvar_csv_seguro_local(resumo_nao_declarados_por_modulo, arquivo_resumo_modulo)
salvar_csv_seguro_local(resumo_nao_declarados_por_regiao, arquivo_resumo_regiao)
salvar_csv_seguro_local(resumo_nao_declarados_por_dr, arquivo_resumo_dr)
salvar_csv_seguro_local(resumo_nao_declarados_por_agente, arquivo_resumo_agente)
salvar_csv_seguro_local(regras_nao_declarados_executadas, arquivo_regras_executadas)


# ------------------------------------------------------------
# 14. Relatório HTML
# ------------------------------------------------------------

total_alertas <- nrow(alertas_nao_declarados)
total_regras_executadas <- sum(regras_nao_declarados_executadas$status == "Executada", na.rm = TRUE)
total_regras_nao_executadas <- sum(regras_nao_declarados_executadas$status != "Executada", na.rm = TRUE)
total_prioritarios <- sum(alertas_nao_declarados$gravidade_plausibilidade %in% c("Prioritário", "Crítico de plausibilidade"), na.rm = TRUE)
total_modulos <- length(unique(alertas_nao_declarados$modulo[!campo_vazio(alertas_nao_declarados$modulo)]))
total_regioes <- length(unique(alertas_nao_declarados$COD_REGIAO[!campo_vazio(alertas_nao_declarados$COD_REGIAO)]))

top_alertas <- head(alertas_nao_declarados, opcoes_plausibilidade$limite_linhas_listagem_html)
top_dr <- head(resumo_nao_declarados_por_dr, 30)
top_agente <- head(resumo_nao_declarados_por_agente, 30)

html_nao_declarados <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Não Declarados Elegíveis - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Relatório de Não Declarados em Universos Elegíveis - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas de não declaração</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários/críticos</div></div>
  <div class='card'><div class='numero'>", total_regras_executadas, "</div><div class='rotulo'>Regras executadas</div></div>
  <div class='card alerta'><div class='numero'>", total_regras_nao_executadas, "</div><div class='rotulo'>Regras não executadas</div></div>
  <div class='card operacional'><div class='numero'>", total_modulos, "</div><div class='rotulo'>Módulos com alerta</div></div>
  <div class='card operacional'><div class='numero'>", total_regioes, "</div><div class='rotulo'>Regiões com alerta</div></div>
</div>

<div class='nota'>
Este relatório identifica campos vazios quando a unidade era elegível para responder, considerando idade, sexo e fluxo do questionário. Um campo vazio por salto legítimo não deve ser tratado como não declarado. Estes alertas orientam revisão central e eventual verificação com supervisores.
</div>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Variável</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_nao_declarados,
    c("equipe_responsavel", "modulo", "nome_controle", "variavel_concernida", "gravidade_plausibilidade", "prioridade", "alertas"),
    "Nenhum alerta de não declaração encontrado."
  ), "
</table>

<h2>Resumo por módulo</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_nao_declarados_por_modulo,
    c("equipe_responsavel", "modulo", "gravidade_plausibilidade", "prioridade", "alertas"),
    "Nenhum alerta por módulo."
  ), "
</table>

<h2>Resumo por região</h2>
<table>
  <tr><th>Região</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_nao_declarados_por_regiao,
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

<h2>Regras executadas</h2>
<table>
  <tr><th>Controle</th><th>Módulo</th><th>Equipe</th><th>Variável</th><th>Universo avaliado</th><th>Alertas</th><th>Status</th><th>Observação</th></tr>
  ", gerar_linhas_tabela_html_local(
    regras_nao_declarados_executadas,
    c("nome_controle", "modulo", "equipe_responsavel", "variavel_concernida", "universo_avaliado", "alertas", "status", "observacao"),
    "Nenhuma regra registrada."
  ), "
</table>

<h2>Alertas detalhados</h2>
<p class='subtitulo'>Mostrando no máximo ", opcoes_plausibilidade$limite_linhas_listagem_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>Prioridade</th><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Região</th><th>Setor</th><th>DR</th><th>Agregado</th><th>Indivíduo</th><th>Variável</th><th>Valores observados</th><th>Ação proposta</th>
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
  <tr><td>Alertas detalhados CSV</td><td>", escapar_html_local(arquivo_alertas_nao_declarados), "</td></tr>
  <tr><td>Alertas detalhados RDS</td><td>", escapar_html_local(arquivo_alertas_nao_declarados_rds), "</td></tr>
  <tr><td>Resumo por regra CSV</td><td>", escapar_html_local(arquivo_resumo_nao_declarados), "</td></tr>
  <tr><td>Resumo por módulo CSV</td><td>", escapar_html_local(arquivo_resumo_modulo), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_resumo_regiao), "</td></tr>
  <tr><td>Resumo por DR CSV</td><td>", escapar_html_local(arquivo_resumo_dr), "</td></tr>
  <tr><td>Resumo por agente CSV</td><td>", escapar_html_local(arquivo_resumo_agente), "</td></tr>
  <tr><td>Regras executadas CSV</td><td>", escapar_html_local(arquivo_regras_executadas), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_local(arquivo_html_nao_declarados), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 23_analisar_nao_declarados_elegiveis.R.
</p>

</body>
</html>"
)

writeLines(html_nao_declarados, arquivo_html_nao_declarados, useBytes = TRUE)


# ------------------------------------------------------------
# 15. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Análise de não declarados elegíveis concluída\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas:", total_alertas, "\n")
  cat("Alertas prioritários/críticos:", total_prioritarios, "\n")
  cat("Regras executadas:", total_regras_executadas, "\n")
  cat("Regras não executadas:", total_regras_nao_executadas, "\n")
  cat("Alertas CSV:", arquivo_alertas_nao_declarados, "\n")
  cat("Relatório HTML:", arquivo_html_nao_declarados, "\n")
  cat("============================================================\n")
}
