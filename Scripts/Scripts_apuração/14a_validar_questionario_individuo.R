# ============================================================
# 14_validar_questionario_individuo.R
# RGPH4 - Validação diária do questionário individual completo
# ============================================================
# Este script valida regras estruturais, domínios, universos e saltos
# do questionário individual completo gravado em individuo.csv.
#
# No servidor, a listagem de indivíduos e o questionário individual
# completo estão mergeados em uma única tabela: individuo.csv.
# A listagem é validada no script 13_validar_listagem_no_individuo.R.
# Este script concentra-se nas perguntas posteriores da ficha individual.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#   03_ler_dados_brutos.R
#   04_auditar_estrutura_tabelas.R
#   05_preparar_bases_derivadas.R
#   10_validar_edificio.R
#   11_validar_alojamento.R
#   12_validar_agregado.R
#   13_validar_listagem_no_individuo.R
#
# Princípios:
# - Não alterar os dados originais.
# - Não transformar vazios em NA.
# - Usar campo_vazio() apenas no momento da regra.
# - Registrar apenas falhas que não deveriam passar pelo XML/CAPI.
# - Valores improváveis, mas válidos, não são tratados neste script.
#
# Regra de saída:
# - As pastas são fixas: resumos, falhas e relatorios.
# - O identificador da execução, id_execucao, entra no nome dos
#   arquivos para evitar sobrescrever resultados anteriores.
# - O script gera saída em CSV e relatório HTML.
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

if (!exists("individuo")) {
  stop("Objeto 'individuo' não existe. Execute antes o script 03_ler_dados_brutos.R.")
}

if (!exists("pasta_falhas")) {
  stop("Objeto 'pasta_falhas' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_resumos")) {
  stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_relatorios")) {
  stop("Objeto 'pasta_relatorios' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("id_execucao")) {
  stop("Objeto 'id_execucao' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("data_hora_execucao")) {
  data_hora_execucao <- Sys.time()
}

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

if (!exists("igual_codigo")) {
  igual_codigo <- function(x, codigo) {
    trimws(as.character(x)) == as.character(codigo)
  }
}

if (!exists("em_codigos")) {
  em_codigos <- function(x, codigos) {
    trimws(as.character(x)) %in% as.character(codigos)
  }
}

for (p in c(pasta_falhas, pasta_resumos, pasta_relatorios)) {
  if (!dir.exists(p)) {
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
}




# ------------------------------------------------------------
# Filtro metodológico: somente alojamentos comuns
# ------------------------------------------------------------
# Registros com INACOL = 1 correspondem a alojamentos coletivos e
# não devem entrar nas validações dos scripts 13 e 14.
# Variáveis iniciadas por INU pertencem às pessoas residentes em
# alojamentos coletivos e também são removidas da análise.

filtrar_individuos_alojamentos_comuns_local <- function(df) {
  if (is.null(df) || !is.data.frame(df)) {
    return(df)
  }

  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$LINHA_ORIGINAL_VALIDACAO <- seq_len(nrow(df))

  nomes_upper <- toupper(names(df))
  names(df) <- nomes_upper

  n_inicial <- nrow(df)

  if ("INACOL" %in% names(df)) {
    inac <- trimws(as.character(df$INACOL))

    # Mantém somente alojamentos comuns.
    # Exclui INACOL = 1 ou 01. Se a variável estiver rotulada como texto
    # começando por "1", também exclui.
    df <- df[
      !(inac %in% c("1", "01") | grepl("^0?1(\\D|$)", inac)),
      ,
      drop = FALSE
    ]
  } else {
    warning("Variável INACOL não encontrada. O filtro de alojamentos coletivos não foi aplicado.")
  }

  vars_inu <- grep("^INU", names(df), value = TRUE)

  if (length(vars_inu) > 0) {
    df <- df[, setdiff(names(df), vars_inu), drop = FALSE]
  }

  attr(df, "registros_antes_filtro_inacol") <- n_inicial
  attr(df, "registros_depois_filtro_inacol") <- nrow(df)
  attr(df, "registros_excluidos_inacol_1") <- n_inicial - nrow(df)
  attr(df, "variaveis_inu_removidas") <- vars_inu

  df
}

remapear_id_registro_para_base_original_local <- function(falhas, base_filtrada) {
  if (is.null(falhas) || !is.data.frame(falhas) || nrow(falhas) == 0) {
    return(falhas)
  }

  if (!("id_registro" %in% names(falhas))) {
    return(falhas)
  }

  if (!("LINHA_ORIGINAL_VALIDACAO" %in% names(base_filtrada))) {
    return(falhas)
  }

  ids_filtrados <- suppressWarnings(as.integer(falhas$id_registro))
  ok <- !is.na(ids_filtrados) &
    ids_filtrados >= 1 &
    ids_filtrados <= nrow(base_filtrada)

  falhas$id_registro[ok] <- base_filtrada$LINHA_ORIGINAL_VALIDACAO[ids_filtrados[ok]]

  falhas
}


# ------------------------------------------------------------
# 2.1. Carregar base de validação e funções locais de persistência
# ------------------------------------------------------------
# A partir desta etapa, o script deve trabalhar sobre a base de validação
# produzida pelo script 05, preservando as variáveis derivadas já criadas.
#
# Padrão adotado:
# - carregar, quando existir, <modulo>_validacao.rds;
# - atualizar STATUS_VALIDACAO e MARCA_VALIDACAO com as falhas do módulo;
# - regravar somente <modulo>_validacao.rds;
# - não gravar versões *_atual.rds nem versões com data/hora.

obter_pasta_bases_validacao_local <- function() {
  if (exists("pasta_bases_validacao")) {
    return(pasta_bases_validacao)
  }

  if (exists("pasta_saida")) {
    return(file.path(pasta_saida, "bases_validacao"))
  }

  if (exists("pasta_output")) {
    return(file.path(pasta_output, "bases_validacao"))
  }

  file.path(getwd(), "output_validacao_rgph4", "bases_validacao")
}

inicializar_marcas_validacao_modulo_local <- function(base_modulo) {
  if (is.null(base_modulo) || !is.data.frame(base_modulo)) return(base_modulo)

  if (!("STATUS_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$STATUS_VALIDACAO <- "VALIDO"
  }

  if (!("MARCA_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$MARCA_VALIDACAO <- ""
  }

  if (!("QTD_FALHAS_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$QTD_FALHAS_VALIDACAO <- 0L
  }

  if (!("QTD_FALHAS_CRITICAS_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$QTD_FALHAS_CRITICAS_VALIDACAO <- 0L
  }

  if (!("QTD_FALHAS_ALTAS_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$QTD_FALHAS_ALTAS_VALIDACAO <- 0L
  }

  if (!("QTD_FALHAS_MEDIAS_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$QTD_FALHAS_MEDIAS_VALIDACAO <- 0L
  }

  if (!("QTD_FALHAS_ATENCAO_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$QTD_FALHAS_ATENCAO_VALIDACAO <- 0L
  }

  if (!("GRAVIDADE_MAXIMA_VALIDACAO" %in% names(base_modulo))) {
    base_modulo$GRAVIDADE_MAXIMA_VALIDACAO <- ""
  }

  base_modulo
}

carregar_base_validacao_modulo_local <- function(nome_modulo, base_original) {
  pasta_local <- obter_pasta_bases_validacao_local()

  arquivo_unico <- file.path(pasta_local, paste0(nome_modulo, "_validacao.rds"))
  arquivo_atual_antigo <- file.path(pasta_local, paste0(nome_modulo, "_validacao_atual.rds"))

  base_carregada <- NULL

  if (file.exists(arquivo_unico)) {
    base_carregada <- tryCatch(readRDS(arquivo_unico), error = function(e) NULL)
  }

  if ((is.null(base_carregada) || !is.data.frame(base_carregada)) && file.exists(arquivo_atual_antigo)) {
    base_carregada <- tryCatch(readRDS(arquivo_atual_antigo), error = function(e) NULL)
  }

  if (is.null(base_carregada) || !is.data.frame(base_carregada)) {
    arquivos_historicos <- if (dir.exists(pasta_local)) {
      list.files(
        pasta_local,
        pattern = paste0("^", nome_modulo, "_validacao_[0-9].*\\.rds$"),
        full.names = TRUE
      )
    } else {
      character(0)
    }

    if (length(arquivos_historicos) > 0) {
      arquivo_mais_recente <- arquivos_historicos[which.max(file.info(arquivos_historicos)$mtime)]
      base_carregada <- tryCatch(readRDS(arquivo_mais_recente), error = function(e) NULL)
    }
  }

  if (is.null(base_carregada) || !is.data.frame(base_carregada)) {
    base_carregada <- base_original
  }

  inicializar_marcas_validacao_modulo_local(base_carregada)
}

atualizar_base_com_falhas_modulo_local <- function(base_modulo, falhas_modulo) {
  base_modulo <- inicializar_marcas_validacao_modulo_local(base_modulo)

  if (is.null(base_modulo) || !is.data.frame(base_modulo) || nrow(base_modulo) == 0) {
    return(base_modulo)
  }

  if (is.null(falhas_modulo) || !is.data.frame(falhas_modulo) || nrow(falhas_modulo) == 0) {
    return(base_modulo)
  }

  if (!("id_registro" %in% names(falhas_modulo))) {
    return(base_modulo)
  }

  ids <- suppressWarnings(as.integer(falhas_modulo$id_registro))
  ok <- !is.na(ids) & ids >= 1 & ids <= nrow(base_modulo)

  if (!any(ok)) {
    return(base_modulo)
  }

  falhas_ok <- falhas_modulo[ok, , drop = FALSE]
  falhas_ok$.id_linha_base <- ids[ok]

  if ("id_regra" %in% names(falhas_ok)) {
    falhas_ok$.marca_regra <- as.character(falhas_ok$id_regra)
  } else if ("regra" %in% names(falhas_ok)) {
    falhas_ok$.marca_regra <- as.character(falhas_ok$regra)
  } else {
    falhas_ok$.marca_regra <- "FALHA_VALIDACAO"
  }

  falhas_ok$.marca_regra[is.na(falhas_ok$.marca_regra) | trimws(falhas_ok$.marca_regra) == ""] <- "FALHA_VALIDACAO"

  if (!("gravidade" %in% names(falhas_ok))) {
    falhas_ok$gravidade <- "Alta"
  }

  ordem_gravidade <- c(
    "Crítica" = 4L,
    "Alta" = 3L,
    "Média" = 2L,
    "Atenção" = 1L,
    "Alerta" = 1L
  )

  for (idx in sort(unique(falhas_ok$.id_linha_base))) {
    falhas_idx <- falhas_ok[falhas_ok$.id_linha_base == idx, , drop = FALSE]

    marcas_novas <- unique(trimws(as.character(falhas_idx$.marca_regra)))
    marcas_novas <- marcas_novas[!is.na(marcas_novas) & marcas_novas != ""]

    marcas_atuais <- strsplit(as.character(base_modulo$MARCA_VALIDACAO[idx]), ";", fixed = TRUE)[[1]]
    marcas_atuais <- trimws(marcas_atuais)
    marcas_atuais <- marcas_atuais[!is.na(marcas_atuais) & marcas_atuais != ""]

    marcas_adicionadas <- setdiff(marcas_novas, marcas_atuais)
    marcas_finais <- unique(c(marcas_atuais, marcas_novas))

    base_modulo$MARCA_VALIDACAO[idx] <- paste(marcas_finais, collapse = "; ")
    base_modulo$QTD_FALHAS_VALIDACAO[idx] <- length(marcas_finais)

    gravidades <- trimws(as.character(falhas_idx$gravidade))
    gravidades <- gravidades[!is.na(gravidades) & gravidades != ""]

    if (length(marcas_adicionadas) > 0) {
      falhas_adicionadas <- falhas_idx[falhas_idx$.marca_regra %in% marcas_adicionadas, , drop = FALSE]
      gravidades_adicionadas <- trimws(as.character(falhas_adicionadas$gravidade))
      gravidades_adicionadas <- gravidades_adicionadas[!is.na(gravidades_adicionadas) & gravidades_adicionadas != ""]

      base_modulo$QTD_FALHAS_CRITICAS_VALIDACAO[idx] <-
        suppressWarnings(as.integer(base_modulo$QTD_FALHAS_CRITICAS_VALIDACAO[idx])) +
        sum(gravidades_adicionadas == "Crítica", na.rm = TRUE)

      base_modulo$QTD_FALHAS_ALTAS_VALIDACAO[idx] <-
        suppressWarnings(as.integer(base_modulo$QTD_FALHAS_ALTAS_VALIDACAO[idx])) +
        sum(gravidades_adicionadas == "Alta", na.rm = TRUE)

      base_modulo$QTD_FALHAS_MEDIAS_VALIDACAO[idx] <-
        suppressWarnings(as.integer(base_modulo$QTD_FALHAS_MEDIAS_VALIDACAO[idx])) +
        sum(gravidades_adicionadas == "Média", na.rm = TRUE)

      base_modulo$QTD_FALHAS_ATENCAO_VALIDACAO[idx] <-
        suppressWarnings(as.integer(base_modulo$QTD_FALHAS_ATENCAO_VALIDACAO[idx])) +
        sum(gravidades_adicionadas %in% c("Atenção", "Alerta"), na.rm = TRUE)
    }

    if (any(gravidades == "Crítica") || identical(base_modulo$STATUS_VALIDACAO[idx], "CRITICO")) {
      base_modulo$STATUS_VALIDACAO[idx] <- "CRITICO"
      base_modulo$GRAVIDADE_MAXIMA_VALIDACAO[idx] <- "Crítica"
    } else if (length(marcas_finais) > 0) {
      base_modulo$STATUS_VALIDACAO[idx] <- "COM_FALHA"

      gravidades_validas <- gravidades[gravidades %in% names(ordem_gravidade)]
      if (length(gravidades_validas) > 0) {
        base_modulo$GRAVIDADE_MAXIMA_VALIDACAO[idx] <- gravidades_validas[
          which.max(ordem_gravidade[gravidades_validas])
        ]
      } else if (is.na(base_modulo$GRAVIDADE_MAXIMA_VALIDACAO[idx]) ||
                 trimws(as.character(base_modulo$GRAVIDADE_MAXIMA_VALIDACAO[idx])) == "") {
        base_modulo$GRAVIDADE_MAXIMA_VALIDACAO[idx] <- "Alta"
      }
    }
  }

  base_modulo
}

gravar_base_validacao_modulo_local <- function(base_modulo, nome_modulo) {
  if (is.null(base_modulo) || !is.data.frame(base_modulo)) {
    return(invisible(NULL))
  }

  pasta_local <- obter_pasta_bases_validacao_local()

  if (!dir.exists(pasta_local)) {
    dir.create(pasta_local, recursive = TRUE, showWarnings = FALSE)
  }

  base_modulo <- inicializar_marcas_validacao_modulo_local(base_modulo)

  arquivo_unico <- file.path(pasta_local, paste0(nome_modulo, "_validacao.rds"))
  saveRDS(base_modulo, arquivo_unico)

  if (!exists("bases") || !is.list(bases)) {
    bases <<- list()
  }

  bases[[nome_modulo]] <<- base_modulo
  assign(nome_modulo, base_modulo, envir = .GlobalEnv)

  invisible(arquivo_unico)
}


# Carregar base de validação de Indivíduo criada pelo script 05, se existir.
individuo <- carregar_base_validacao_modulo_local("individuo", individuo)

individuo_base_completa_antes_filtro_14 <- individuo

individuo <- filtrar_individuos_alojamentos_comuns_local(individuo)

registros_antes_filtro_inacol_14 <- attr(individuo, "registros_antes_filtro_inacol")
registros_depois_filtro_inacol_14 <- attr(individuo, "registros_depois_filtro_inacol")
registros_excluidos_inacol_1_14 <- attr(individuo, "registros_excluidos_inacol_1")
variaveis_inu_removidas_14 <- attr(individuo, "variaveis_inu_removidas")

if (!exists("bases") || !is.list(bases)) {
  bases <- list()
}

bases[["individuo"]] <- individuo


# ------------------------------------------------------------
# 3. Variáveis de blocos, caso ainda não estejam no ambiente
# ------------------------------------------------------------

if (!exists("vars_bloco_incapacidade")) {
  vars_bloco_incapacidade <- c(
    "IND0280", "IND0290", "IND0300", "IND0310",
    "IND0320", "IND0330", "IND0340"
  )
}

# As variáveis de rendimento IND0440 e IND0450 NÃO fazem parte do bloco de trabalho.
# Elas podem estar preenchidas para qualquer pessoa, independentemente da idade,
# da condição de ocupação e do fluxo do bloco de atividade econômica.
#
# IMPORTANTE:
# Estas listas são redefinidas de forma incondicional, e não com if (!exists()).
# Assim evitamos reaproveitar, no ambiente global do R, versões antigas das listas
# que ainda continham IND0440 e IND0450.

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

# Reforço de segurança: caso alguma lista tenha sido alterada antes da execução,
# remove explicitamente as variáveis de rendimento.
vars_bloco_atividade_economica <- setdiff(
  vars_bloco_atividade_economica,
  vars_rendimento_sem_restricao_idade
)

vars_detalhe_trabalho_15mais <- setdiff(
  vars_detalhe_trabalho_15mais,
  vars_rendimento_sem_restricao_idade
)

# Lista atualizada do bloco de fecundidade conforme XML vigente.
# Redefinida de forma incondicional para evitar reaproveitar listas antigas
# já existentes no ambiente global.
vars_bloco_fecundidade <- c(
  "IND0490", "IND0501", "IND0502",
  "IND0511", "IND0512",
  "IND0513", "IND0514", "IND0515",
  "IND0520", "IND0521", "IND052A", "IND052B", "IND052C",
  "IND0530", "IND0540"
)

if (!exists("vars_questionario_individual_completo")) {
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
}

# Reforço: acrescentar variáveis que podem existir no XML atual e que devem
# ser consideradas no controle de questionário individual completo fora do
# universo. Mantém a lógica anterior e apenas amplia a lista quando necessário.
vars_questionario_individual_completo <- unique(c(
  vars_questionario_individual_completo,
  "IND0161", "IND0162", "IND0164", "IND0165", "IND0167", "IND0168",
  "IND0241", "IND0242", "IND0271", "IND0521"
))

# Segurança adicional: as variáveis de rendimento também ficam fora do controle
# de questionário preenchido fora do universo individual, pois devem ser aceitas
# independentemente da idade e do bloco de trabalho.
if (exists("vars_questionario_individual_completo")) {
  vars_questionario_individual_completo <- setdiff(
    vars_questionario_individual_completo,
    vars_rendimento_sem_restricao_idade
  )
}

# As variáveis INU pertencem a pessoas em alojamentos coletivos.
# Elas não entram na validação do questionário individual de alojamentos comuns.
if (exists("vars_questionario_individual_completo")) {
  vars_questionario_individual_completo <- vars_questionario_individual_completo[
    !grepl("^INU", toupper(vars_questionario_individual_completo))
  ]
}


vars_bloco_educacao <- c(
  
  #   IND0180 deve ser retirada pois nao pertence ao bloco educação religiao independe de idade
  # "IND0160", "IND0163", "IND0166", "IND0170", "IND0180", "IND0190",
  
   "IND0190",
  
# "IND0200", "IND0201" "IND0210", "IND0211",devem ser retiradas pois devem ser perguntadas de 0 a 40 e nao pertencem ao blodco de educação
# "IND0200", "IND0201", "IND0210", "IND0211",  
  
  "IND0220", "IND0230", "IND0240", "IND0241", "IND0242",
  "IND0250", "IND0260", "IND0270", "IND0271"
)

vars_bloco_estado_civil <- c("IND0460", "IND0470")
vars_bloco_respondente <- c("RE01", "RE02")


# ------------------------------------------------------------
# 4. Criar base de falhas do módulo Indivíduo
# ------------------------------------------------------------

falhas_individuo <- data.frame(
  modulo = character(),
  id_registro = character(),
  COD_REGIAO = character(),
  COD_SETOR = character(),
  COD_DR = character(),
  COD_LOC = character(),
  EDA000 = character(),
  ALA000 = character(),
  AFA000 = character(),
  INA000 = character(),
  IND0010 = character(),
  variavel = character(),
  regra = character(),
  detalhe = character(),
  gravidade = character(),
  stringsAsFactors = FALSE
)

pegar_valor <- function(df, coluna, ids) {
  if (coluna %in% names(df)) {
    return(as.character(df[[coluna]][ids]))
  } else {
    return(rep("", length(ids)))
  }
}

adicionar_falha_individuo <- function(ids, variavel, regra, detalhe, gravidade = "Alta") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) {
    return(NULL)
  }
  
  novas <- data.frame(
    modulo = "individuo",
    id_registro = as.character(ids),
    COD_REGIAO = pegar_valor(individuo, "COD_REGIAO", ids),
    COD_SETOR = pegar_valor(individuo, "COD_SETOR", ids),
    COD_DR = pegar_valor(individuo, "COD_DR", ids),
    COD_LOC = pegar_valor(individuo, "COD_LOC", ids),
    EDA000 = pegar_valor(individuo, "EDA000", ids),
    ALA000 = pegar_valor(individuo, "ALA000", ids),
    AFA000 = pegar_valor(individuo, "AFA000", ids),
    INA000 = pegar_valor(individuo, "INA000", ids),
    IND0010 = pegar_valor(individuo, "IND0010", ids),
    variavel = variavel,
    regra = regra,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_individuo <<- bind_rows(falhas_individuo, novas)
}

converter_numero_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

linha_tem_algum_preenchimento <- function(df, vars) {
  
  vars_existentes <- vars[vars %in% names(df)]
  
  if (length(vars_existentes) == 0) {
    return(rep(FALSE, nrow(df)))
  }
  
  matriz <- do.call(
    cbind,
    lapply(vars_existentes, function(v) {
      !campo_vazio(df[[v]])
    })
  )
  
  if (is.null(dim(matriz))) {
    matriz <- matrix(matriz, ncol = 1)
  }
  
  resultado <- rowSums(matriz, na.rm = TRUE) > 0
  
  if (length(resultado) != nrow(df)) {
    stop("Erro interno em linha_tem_algum_preenchimento(): resultado com tamanho diferente do número de linhas da base.")
  }
  
  return(resultado)
}

alguma_variavel_codigo_local <- function(df, vars, codigo) {
  
  vars_existentes <- vars[vars %in% names(df)]
  
  if (length(vars_existentes) == 0) {
    return(rep(FALSE, nrow(df)))
  }
  
  matriz <- do.call(
    cbind,
    lapply(vars_existentes, function(v) {
      igual_codigo(df[[v]], codigo)
    })
  )
  
  if (is.null(dim(matriz))) {
    matriz <- matrix(matriz, ncol = 1)
  }
  
  resultado <- rowSums(matriz, na.rm = TRUE) > 0
  
  if (length(resultado) != nrow(df)) {
    stop("Erro interno em alguma_variavel_codigo_local(): resultado com tamanho diferente do número de linhas da base.")
  }
  
  return(resultado)
}


# ------------------------------------------------------------
# 5. Inicializar vetores auxiliares usados no relatório
# ------------------------------------------------------------

idade_servidor <- rep(NA_real_, nrow(individuo))
idade_menor_3 <- rep(FALSE, nrow(individuo))
idade_menor_5 <- rep(FALSE, nrow(individuo))
idade_5_14 <- rep(FALSE, nrow(individuo))
idade_12_mais <- rep(FALSE, nrow(individuo))
idade_15_mais <- rep(FALSE, nrow(individuo))
mulher_12_mais <- rep(FALSE, nrow(individuo))
mulher_12_49 <- rep(FALSE, nrow(individuo))
ocupado_15mais <- rep(FALSE, nrow(individuo))


# ------------------------------------------------------------
# 6. Se a tabela estiver vazia, registrar alerta e encerrar
# ------------------------------------------------------------

if (nrow(individuo) == 0) {
  
  falhas_individuo <- bind_rows(
    falhas_individuo,
    data.frame(
      modulo = "individuo",
      id_registro = "",
      COD_REGIAO = "",
      COD_SETOR = "",
      COD_DR = "",
      COD_LOC = "",
      EDA000 = "",
      ALA000 = "",
      AFA000 = "",
      INA000 = "",
      IND0010 = "",
      variavel = "individuo",
      regra = "Tabela vazia",
      detalhe = "A tabela individuo não possui registros na execução atual.",
      gravidade = "Alerta",
      stringsAsFactors = FALSE
    )
  )
  
} else {
  
  # ----------------------------------------------------------
  # 7. Preparar universos auxiliares
  # ----------------------------------------------------------
  
  idade_servidor <- if ("IDADE_INDIVIDUO_EM_ANOS_SERVIDOR" %in% names(individuo)) {
    converter_numero_local(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)
  } else if ("IDADE_INDIVIDUO_EM_ANOS" %in% names(individuo)) {
    converter_numero_local(individuo$IDADE_INDIVIDUO_EM_ANOS)
  } else {
    rep(NA_real_, nrow(individuo))
  }
  
  sexo <- if ("IND0030" %in% names(individuo)) {
    as.character(individuo$IND0030)
  } else {
    rep(NA_character_, nrow(individuo))
  }
  
  fora_universo_individuo <- if (all(c("IND0040", "IND0050") %in% names(individuo))) {
    igual_codigo(individuo$IND0040, 2) & igual_codigo(individuo$IND0050, 2)
  } else if ("LISTAGEM_FORA_UNIVERSO_INDIVIDUO_SERVIDOR" %in% names(individuo)) {
    individuo$LISTAGEM_FORA_UNIVERSO_INDIVIDUO_SERVIDOR == 1
  } else {
    rep(FALSE, nrow(individuo))
  }
  
  universo_individual <- !fora_universo_individuo
  
  idade_menor_3 <- !is.na(idade_servidor) & idade_servidor < 3
  idade_menor_5 <- !is.na(idade_servidor) & idade_servidor < 5
  idade_5_14 <- !is.na(idade_servidor) & idade_servidor >= 5 & idade_servidor <= 14
  idade_12_mais <- !is.na(idade_servidor) & idade_servidor >= 12
  idade_15_mais <- !is.na(idade_servidor) & idade_servidor >= 15
  mulher_12_mais <- igual_codigo(sexo, 2) & idade_12_mais
  mulher_12_49 <- igual_codigo(sexo, 2) & !is.na(idade_servidor) & idade_servidor >= 12 & idade_servidor <= 49
  
  
  # ----------------------------------------------------------
  # 7.1 Questionário individual vazio para pessoas fora do universo
  # ----------------------------------------------------------
  # Regra:
  # IND0040 = 2 e IND0050 = 2 deve encerrar o fluxo após a listagem.
  # Assim, nenhuma variável do questionário individual completo deveria
  # estar preenchida.
  
  vars_questionario_fora_universo <- vars_questionario_individual_completo[
    vars_questionario_individual_completo %in% names(individuo)
  ]
  
  vars_questionario_fora_universo <- vars_questionario_fora_universo[
    !grepl("_NUM$|_SERVIDOR$", vars_questionario_fora_universo)
  ]
  
  if (length(vars_questionario_fora_universo) > 0) {
    
    for (v in vars_questionario_fora_universo) {
      ids <- which(fora_universo_individuo & !campo_vazio(individuo[[v]]))
      
      adicionar_falha_individuo(
        ids,
        v,
        "Questionário individual preenchido fora do universo",
        paste0(
          "IND0040=2 e IND0050=2 indicam pessoa fora do universo do questionário individual completo; ",
          v,
          " deveria estar vazia."
        ),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 8. Verificação de domínios válidos pelo dicionário
  # ----------------------------------------------------------
  
  vars_listagem_basicas <- c(
    "INA000", "IND0010", "IND0020", "IND0021", "IND0022",
    "IND0030", "IND0040", "IND0050", "IND0060", "IND0060A",
    "VISITA", "NOME_INDIVIDUO", "SEXO_INDIVIDUO"
  )
  
  if (exists("lista_dominios")) {
    
    vars_individuo_com_dominio <- intersect(names(individuo), names(lista_dominios))
    vars_individuo_com_dominio <- setdiff(vars_individuo_com_dominio, vars_listagem_basicas)
    vars_individuo_com_dominio <- vars_individuo_com_dominio[
      !grepl("_NUM$|_SERVIDOR$", vars_individuo_com_dominio)
    ]
    
    for (v in vars_individuo_com_dominio) {
      
      valores_validos <- as.character(lista_dominios[[v]])

      # Ajustes pontuais de domínio conforme XML vigente do questionário individual:
      # - IND0240 não aceita 8.
      # - IND0241 e IND0242 aceitam 8, mesmo que o dicionário ainda não tenha sido atualizado.
      if (identical(v, "IND0240")) {
        valores_validos <- setdiff(valores_validos, "8")
      }

      if (v %in% c("IND0241", "IND0242")) {
        valores_validos <- unique(c(valores_validos, "8"))
      }
      
      ids <- which(
        !campo_vazio(individuo[[v]]) &
          !(trimws(as.character(individuo[[v]])) %in% valores_validos)
      )
      
      adicionar_falha_individuo(
        ids,
        v,
        "Valor fora do domínio",
        paste0("Valor observado em ", v, " não pertence ao domínio definido no dicionário SAR."),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 9. Idade e data de nascimento
  # ----------------------------------------------------------
  
  vars_idade_base <- c(
    "IND0071", "IND0072", "IND0073",
    "IND0081", "IND0082", "IDADE_INDIVIDUO_EM_ANOS"
  )
  
  vars_idade_existentes <- vars_idade_base[vars_idade_base %in% names(individuo)]
  
  if (length(vars_idade_existentes) > 0) {
    ids <- which(universo_individual & is.na(idade_servidor))
    adicionar_falha_individuo(
      ids,
      paste(vars_idade_existentes, collapse = "/"),
      "Idade não determinada",
      "Pessoa no universo do questionário individual não possui informação suficiente para determinar idade em anos.",
      "Crítica"
    )
  }
  
  if (exists("idade_maxima_erro")) {
    ids <- which(universo_individual & !is.na(idade_servidor) & idade_servidor > idade_maxima_erro)
    adicionar_falha_individuo(
      ids,
      "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR",
      "Idade acima do limite máximo absoluto",
      paste0("Idade calculada maior que ", idade_maxima_erro, " anos. O XML/servidor não deveria aceitar idade impossível."),
      "Crítica"
    )
  }
  
  ids <- which(universo_individual & !is.na(idade_servidor) & idade_servidor < 0)
  adicionar_falha_individuo(
    ids,
    "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR",
    "Idade negativa",
    "Idade calculada menor que zero.",
    "Crítica"
  )
  
  if ("IND0071" %in% names(individuo)) {
    dia <- converter_numero_local(individuo$IND0071)
    ids <- which(!campo_vazio(individuo$IND0071) & !is.na(dia) & (dia < 1 | dia > 31))
    adicionar_falha_individuo(
      ids,
      "IND0071",
      "Dia de nascimento inválido",
      "IND0071 deve estar entre 1 e 31.",
      "Crítica"
    )
  }
  
  if ("IND0072" %in% names(individuo)) {
    mes <- converter_numero_local(individuo$IND0072)
    ids <- which(!campo_vazio(individuo$IND0072) & !is.na(mes) & (mes < 1 | mes > 12))
    adicionar_falha_individuo(
      ids,
      "IND0072",
      "Mês de nascimento inválido",
      "IND0072 deve estar entre 1 e 12.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 9.1 Verificação da idade calculada pelo tablet/XML
  # ----------------------------------------------------------
  # Objetivo:
  # Comparar a idade calculada/enviada na base com a idade recalculada
  # no servidor a partir da data de nascimento, idade presumida ou idade em meses.
  
  if (all(c("IDADE_INDIVIDUO_EM_ANOS", "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR") %in% names(individuo))) {
    
    idade_xml <- converter_numero_local(individuo$IDADE_INDIVIDUO_EM_ANOS)
    idade_servidor_conf <- converter_numero_local(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)
    
    ids <- which(
      universo_individual &
        !is.na(idade_xml) &
        !is.na(idade_servidor_conf) &
        idade_xml != idade_servidor_conf
    )
    
    adicionar_falha_individuo(
      ids,
      "IDADE_INDIVIDUO_EM_ANOS",
      "Idade calculada diferente da idade recalculada no servidor",
      "IDADE_INDIVIDUO_EM_ANOS enviada pelo tablet/XML é diferente de IDADE_INDIVIDUO_EM_ANOS_SERVIDOR recalculada no servidor.",
      "Crítica"
    )
  }

  
  # ----------------------------------------------------------
  # 9.2 Idade presumida diferente da idade calculada quando não há data de nascimento
  # ----------------------------------------------------------
  
  if (all(c("IND0071", "IND0072", "IND0073", "IND0082", "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR") %in% names(individuo))) {
    
    idade_presumida <- converter_numero_local(individuo$IND0082)
    idade_servidor_conf <- converter_numero_local(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)
    
    sem_data_nascimento <- campo_vazio(individuo$IND0071) &
      campo_vazio(individuo$IND0072) &
      campo_vazio(individuo$IND0073)
    
    ids <- which(
      universo_individual &
        sem_data_nascimento &
        !is.na(idade_presumida) &
        !is.na(idade_servidor_conf) &
        idade_presumida != idade_servidor_conf
    )
    
    adicionar_falha_individuo(
      ids,
      "IND0082/IDADE_INDIVIDUO_EM_ANOS_SERVIDOR",
      "Idade presumida diferente da idade recalculada",
      "Quando não há data de nascimento, a idade em anos deveria corresponder à idade presumida informada em IND0082.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 9.3 Idade em meses incompatível com idade em anos
  # ----------------------------------------------------------
  
  if (all(c("IND0081", "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR") %in% names(individuo))) {
    
    idade_meses <- converter_numero_local(individuo$IND0081)
    idade_servidor_conf <- converter_numero_local(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)
    
    ids <- which(
      universo_individual &
        !is.na(idade_meses) &
        idade_meses >= 0 &
        idade_meses <= 11 &
        !is.na(idade_servidor_conf) &
        idade_servidor_conf != 0
    )
    
    adicionar_falha_individuo(
      ids,
      "IND0081/IDADE_INDIVIDUO_EM_ANOS_SERVIDOR",
      "Idade em meses incompatível com idade em anos",
      "Quando a idade é informada em meses entre 0 e 11, a idade em anos deveria ser igual a 0.",
      "Crítica"
    )
  }
  
  
  
  

  # ----------------------------------------------------------
  # 9.3 Documentos de identificação
  # ----------------------------------------------------------
  # Regras adicionais conforme XML vigente:
  # - Se IND0110, IND0111 ou IND0112 = 1, então IND0117 deve estar preenchida.
  # - Se nenhum desses três documentos = 1, IND0117 deve estar vazia.
  # - Se IND0117 = 1, então IND0117X deve estar preenchida.
  # - Se IND0117 != 1, então IND0117X deve estar vazia.

  if (all(c("IND0110", "IND0111", "IND0112", "IND0117") %in% names(individuo))) {
    possui_documento_principal <- universo_individual & (
      igual_codigo(individuo$IND0110, 1) |
        igual_codigo(individuo$IND0111, 1) |
        igual_codigo(individuo$IND0112, 1)
    )

    ids <- which(possui_documento_principal & campo_vazio(individuo$IND0117))
    adicionar_falha_individuo(
      ids,
      "IND0117",
      "IND0117 obrigatória quando há documento principal",
      "Quando IND0110, IND0111 ou IND0112 é igual a 1, IND0117 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(!possui_documento_principal & universo_individual & !campo_vazio(individuo$IND0117))
    adicionar_falha_individuo(
      ids,
      "IND0117",
      "IND0117 preenchida fora do fluxo de documentos",
      "Quando IND0110, IND0111 e IND0112 são diferentes de 1, IND0117 deveria estar vazia.",
      "Crítica"
    )
  }

  if (all(c("IND0117", "IND0117X") %in% names(individuo))) {
    ids <- which(universo_individual & igual_codigo(individuo$IND0117, 1) & campo_vazio(individuo$IND0117X))
    adicionar_falha_individuo(
      ids,
      "IND0117X",
      "IND0117X obrigatória para IND0117=1",
      "Quando IND0117 é igual a 1, o número do documento em IND0117X deve estar preenchido.",
      "Crítica"
    )

    ids <- which(universo_individual & !igual_codigo(individuo$IND0117, 1) & !campo_vazio(individuo$IND0117X))
    adicionar_falha_individuo(
      ids,
      "IND0117X",
      "IND0117X preenchida fora do fluxo",
      "Quando IND0117 é diferente de 1, IND0117X deveria estar vazia.",
      "Crítica"
    )
  }


  # ----------------------------------------------------------
  # 9.4 Residência e migração interna/internacional
  # ----------------------------------------------------------
  # Regras adicionais conforme XML vigente para IND0160 a IND0168.
  # Visitante: IND0040=2 e IND0050=1.
  # Fora do universo: IND0040=2 e IND0050=2, já tratado no início do script.

  visitante_individuo <- if (all(c("IND0040", "IND0050") %in% names(individuo))) {
    igual_codigo(individuo$IND0040, 2) & igual_codigo(individuo$IND0050, 1)
  } else {
    rep(FALSE, nrow(individuo))
  }

  nao_visitante_individuo <- universo_individual & !visitante_individuo
  idade_1_mais <- !is.na(idade_servidor) & idade_servidor >= 1
  idade_menor_1 <- !is.na(idade_servidor) & idade_servidor < 1

  
  # ----------------------------------------------------------
  # IN-22: Residência há um ano
  # ----------------------------------------------------------
  # Regra corrigida:
  # IND0160 só deve estar preenchida se:
  # - pessoa está no universo do questionário individual;
  # - idade calculada no servidor é maior que 1 ano;
  # - IND0150 = 1.
  #
  # Se a pessoa estiver fora desse universo, IND0160, IND0161 e IND0162
  # devem permanecer vazias.
  
  idade_maior_1 <- !is.na(idade_servidor) & idade_servidor > 1
  idade_maior_1[is.na(idade_maior_1)] <- FALSE
  
  ind0150_igual_1 <- if ("IND0150" %in% names(individuo)) {
    igual_codigo(individuo$IND0150, 1)
  } else {
    rep(FALSE, nrow(individuo))
  }
  ind0150_igual_1[is.na(ind0150_igual_1)] <- FALSE
  
  universo_ind0160 <- universo_individual & idade_maior_1 & ind0150_igual_1
  fora_universo_ind0160 <- universo_individual & !universo_ind0160
  
  if ("IND0160" %in% names(individuo)) {
    
    ids <- which(universo_ind0160 & campo_vazio(individuo$IND0160))
    adicionar_falha_individuo(
      ids,
      "IND0160",
      "Residência há um ano não preenchida dentro do universo",
      "IND0160 deve estar preenchida somente para pessoas com idade maior que 1 ano e IND0150=1.",
      "Crítica"
    )
    
    ids <- which(fora_universo_ind0160 & !campo_vazio(individuo$IND0160))
    adicionar_falha_individuo(
      ids,
      "IND0160",
      "Residência há um ano preenchida fora do universo",
      "IND0160 só deve estar preenchida quando a idade é maior que 1 ano e IND0150=1.",
      "Crítica"
    )
  }
  
  if (all(c("IND0160", "IND0161", "IND0162") %in% names(individuo))) {
    
    ids <- which(fora_universo_ind0160 & (
      !campo_vazio(individuo$IND0161) |
        !campo_vazio(individuo$IND0162)
    ))
    adicionar_falha_individuo(
      ids,
      "IND0161/IND0162",
      "Detalhe de residência há um ano preenchido fora do universo",
      "IND0161 e IND0162 só devem estar preenchidas quando a pessoa está no universo de IND0160.",
      "Crítica"
    )
    
    ids <- which(universo_ind0160 & igual_codigo(individuo$IND0160, 1) & campo_vazio(individuo$IND0161))
    adicionar_falha_individuo(
      ids,
      "IND0161",
      "Setor há um ano obrigatório para IND0160=1",
      "Quando IND0160=1, IND0161 deve estar preenchida.",
      "Crítica"
    )
    
    ids <- which(universo_ind0160 & igual_codigo(individuo$IND0160, 1) & !campo_vazio(individuo$IND0162))
    adicionar_falha_individuo(
      ids,
      "IND0162",
      "País há um ano preenchido fora do fluxo",
      "Quando IND0160=1, IND0162 deveria estar vazia.",
      "Crítica"
    )
    
    ids <- which(universo_ind0160 & igual_codigo(individuo$IND0160, 2) & campo_vazio(individuo$IND0162))
    adicionar_falha_individuo(
      ids,
      "IND0162",
      "País há um ano obrigatório para IND0160=2",
      "Quando IND0160=2, IND0162 deve estar preenchida.",
      "Crítica"
    )
    
    ids <- which(universo_ind0160 & igual_codigo(individuo$IND0160, 2) & !campo_vazio(individuo$IND0161))
    adicionar_falha_individuo(
      ids,
      "IND0161",
      "Setor há um ano preenchido fora do fluxo",
      "Quando IND0160=2, IND0161 deveria estar vazia.",
      "Crítica"
    )
    
    ids <- which(universo_ind0160 & igual_codigo(individuo$IND0160, 3) & (
      !campo_vazio(individuo$IND0161) |
        !campo_vazio(individuo$IND0162)
    ))
    adicionar_falha_individuo(
      ids,
      "IND0161/IND0162",
      "Detalhe de residência há um ano preenchido fora do fluxo",
      "Quando IND0160=3, IND0161 e IND0162 deveriam estar vazias.",
      "Crítica"
    )
  }
  
  # # IN-22: residência há um ano atrás, apenas para pessoas de 1 ano ou mais.
  # if ("IND0160" %in% names(individuo)) {
  #   ids <- which(universo_individual & idade_1_mais & campo_vazio(individuo$IND0160))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0160",
  #     "Residência há um ano não preenchida para pessoa de 1 ano ou mais",
  #     "Pessoas de 1 ano ou mais deveriam ter IND0160 preenchida.",
  #     "Crítica"
  #   )
  # 
  #   ids <- which(universo_individual & idade_menor_1 & !campo_vazio(individuo$IND0160))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0160",
  #     "Residência há um ano preenchida para menor de 1 ano",
  #     "Pessoas menores de 1 ano não deveriam responder IND0160.",
  #     "Crítica"
  #   )
  # }
  # 
  # if (all(c("IND0160", "IND0161", "IND0162") %in% names(individuo))) {
  #   ids <- which(universo_individual & idade_menor_1 & (!campo_vazio(individuo$IND0161) | !campo_vazio(individuo$IND0162)))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0161/IND0162",
  #     "Detalhe de residência há um ano preenchido para menor de 1 ano",
  #     "IND0161 e IND0162 deveriam estar vazias para pessoas menores de 1 ano.",
  #     "Crítica"
  #   )
  # 
  #   ids <- which(universo_individual & idade_1_mais & igual_codigo(individuo$IND0160, 1) & campo_vazio(individuo$IND0161))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0161",
  #     "Setor há um ano obrigatório para IND0160=1",
  #     "Quando IND0160=1, IND0161 deve estar preenchida.",
  #     "Crítica"
  #   )
  # 
  #   ids <- which(universo_individual & idade_1_mais & igual_codigo(individuo$IND0160, 1) & !campo_vazio(individuo$IND0162))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0162",
  #     "País há um ano preenchido fora do fluxo",
  #     "Quando IND0160=1, IND0162 deveria estar vazia.",
  #     "Crítica"
  #   )
  # 
  #   ids <- which(universo_individual & idade_1_mais & igual_codigo(individuo$IND0160, 2) & campo_vazio(individuo$IND0162))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0162",
  #     "País há um ano obrigatório para IND0160=2",
  #     "Quando IND0160=2, IND0162 deve estar preenchida.",
  #     "Crítica"
  #   )
  # 
  #   ids <- which(universo_individual & idade_1_mais & igual_codigo(individuo$IND0160, 2) & !campo_vazio(individuo$IND0161))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0161",
  #     "Setor há um ano preenchido fora do fluxo",
  #     "Quando IND0160=2, IND0161 deveria estar vazia.",
  #     "Crítica"
  #   )
  # 
  #   ids <- which(universo_individual & idade_1_mais & igual_codigo(individuo$IND0160, 3) & (!campo_vazio(individuo$IND0161) | !campo_vazio(individuo$IND0162)))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0161/IND0162",
  #     "Detalhe de residência há um ano preenchido fora do fluxo",
  #     "Quando IND0160=3, IND0161 e IND0162 deveriam estar vazias.",
  #     "Crítica"
  #   )
  # }

  # IN-23: residência atual, somente para visitantes.
  if ("IND0163" %in% names(individuo)) {
    ids <- which(visitante_individuo & campo_vazio(individuo$IND0163))
    adicionar_falha_individuo(
      ids,
      "IND0163",
      "Residência atual do visitante não preenchida",
      "Visitantes deveriam ter IND0163 preenchida.",
      "Crítica"
    )
  }

  for (v in c("IND0163", "IND0164", "IND0165")) {
    if (v %in% names(individuo)) {
      ids <- which(universo_individual & !visitante_individuo & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Residência atual de visitante preenchida fora do universo",
        paste0(v, " só deveria estar preenchida para visitantes."),
        "Crítica"
      )
    }
  }

  if (all(c("IND0163", "IND0164", "IND0165") %in% names(individuo))) {
    ids <- which(visitante_individuo & igual_codigo(individuo$IND0163, 1) & campo_vazio(individuo$IND0164))
    adicionar_falha_individuo(
      ids,
      "IND0164",
      "Setor atual obrigatório para visitante com IND0163=1",
      "Quando visitante tem IND0163=1, IND0164 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(visitante_individuo & igual_codigo(individuo$IND0163, 1) & !campo_vazio(individuo$IND0165))
    adicionar_falha_individuo(
      ids,
      "IND0165",
      "País atual preenchido fora do fluxo do visitante",
      "Quando visitante tem IND0163=1, IND0165 deveria estar vazia.",
      "Crítica"
    )

    ids <- which(visitante_individuo & igual_codigo(individuo$IND0163, 2) & campo_vazio(individuo$IND0165))
    adicionar_falha_individuo(
      ids,
      "IND0165",
      "País atual obrigatório para visitante com IND0163=2",
      "Quando visitante tem IND0163=2, IND0165 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(visitante_individuo & igual_codigo(individuo$IND0163, 2) & !campo_vazio(individuo$IND0164))
    adicionar_falha_individuo(
      ids,
      "IND0164",
      "Setor atual preenchido fora do fluxo do visitante",
      "Quando visitante tem IND0163=2, IND0164 deveria estar vazia.",
      "Crítica"
    )

    ids <- which(visitante_individuo & igual_codigo(individuo$IND0163, 3) & (!campo_vazio(individuo$IND0164) | !campo_vazio(individuo$IND0165)))
    adicionar_falha_individuo(
      ids,
      "IND0164/IND0165",
      "Detalhe de residência atual preenchido fora do fluxo do visitante",
      "Quando visitante tem IND0163=3, IND0164 e IND0165 deveriam estar vazias.",
      "Crítica"
    )
  }

  # IN-24: residência anterior. Visitantes não chegam a esta pergunta.
  for (v in c("IND0166", "IND0167", "IND0168")) {
    if (v %in% names(individuo)) {
      ids <- which(visitante_individuo & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Residência anterior preenchida para visitante",
        paste0(v, " deveria estar vazia para visitantes, que seguem para o fim do questionário individual."),
        "Crítica"
      )
    }
  }

  if (all(c("IND0166", "IND0167", "IND0168") %in% names(individuo))) {
    # Não obrigamos IND0166 para todos os não visitantes, pois o fluxo exato também
    # depende de IND0150/IND0151/IND0152. Aqui validamos as condicionais internas
    # quando IND0166 está preenchida.
    ids <- which(nao_visitante_individuo & igual_codigo(individuo$IND0166, 1) & campo_vazio(individuo$IND0167))
    adicionar_falha_individuo(
      ids,
      "IND0167",
      "Setor anterior obrigatório para IND0166=1",
      "Quando IND0166=1, IND0167 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(nao_visitante_individuo & igual_codigo(individuo$IND0166, 1) & !campo_vazio(individuo$IND0168))
    adicionar_falha_individuo(
      ids,
      "IND0168",
      "País anterior preenchido fora do fluxo",
      "Quando IND0166=1, IND0168 deveria estar vazia.",
      "Crítica"
    )

    ids <- which(nao_visitante_individuo & igual_codigo(individuo$IND0166, 2) & campo_vazio(individuo$IND0168))
    adicionar_falha_individuo(
      ids,
      "IND0168",
      "País anterior obrigatório para IND0166=2",
      "Quando IND0166=2, IND0168 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(nao_visitante_individuo & igual_codigo(individuo$IND0166, 2) & !campo_vazio(individuo$IND0167))
    adicionar_falha_individuo(
      ids,
      "IND0167",
      "Setor anterior preenchido fora do fluxo",
      "Quando IND0166=2, IND0167 deveria estar vazia.",
      "Crítica"
    )

    ids <- which(nao_visitante_individuo & igual_codigo(individuo$IND0166, 3) & (!campo_vazio(individuo$IND0167) | !campo_vazio(individuo$IND0168)))
    adicionar_falha_individuo(
      ids,
      "IND0167/IND0168",
      "Detalhe de residência anterior preenchido fora do fluxo",
      "Quando IND0166=3, IND0167 e IND0168 deveriam estar vazias.",
      "Crítica"
    )
  }


  # ----------------------------------------------------------
  # 10. Educação e alfabetização
  # ----------------------------------------------------------
  
  vars_educ_existentes <- vars_bloco_educacao[vars_bloco_educacao %in% names(individuo)]
  
  if (length(vars_educ_existentes) > 0) {
    for (v in vars_educ_existentes) {
      ids <- which(universo_individual & idade_menor_3 & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Educação preenchida para menor de 3 anos",
        paste0("Pessoa com idade menor que 3 anos não deveria responder ", v, "."),
        "Crítica"
      )
    }
  }
  
  

  # ----------------------------------------------------------
  # 10.1 Área de formação: especificação de outra área
  # ----------------------------------------------------------

  if (all(c("IND0270", "IND0271") %in% names(individuo))) {
    ids <- which(universo_individual & igual_codigo(individuo$IND0270, 9) & campo_vazio(individuo$IND0271))
    adicionar_falha_individuo(
      ids,
      "IND0271",
      "Área de formação outra sem especificação",
      "Quando IND0270=9, IND0271 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(universo_individual & !igual_codigo(individuo$IND0270, 9) & !campo_vazio(individuo$IND0271))
    adicionar_falha_individuo(
      ids,
      "IND0271",
      "Especificação de área de formação preenchida fora do fluxo",
      "Quando IND0270 é diferente de 9, IND0271 deveria estar vazia.",
      "Crítica"
    )
  }


  # ----------------------------------------------------------
  # 11. Incapacidade
  # ----------------------------------------------------------
  
  vars_incap_existentes <- vars_bloco_incapacidade[vars_bloco_incapacidade %in% names(individuo)]
  
  if (length(vars_incap_existentes) > 0) {
    for (v in vars_incap_existentes) {
      ids <- which(universo_individual & idade_menor_5 & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Incapacidade preenchida para menor de 5 anos",
        paste0("Pessoa com idade menor que 5 anos não deveria responder ", v, "."),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 12. Atividade econômica e trabalho infantil
  # ----------------------------------------------------------
  
  vars_atividade_existentes <- vars_bloco_atividade_economica[
    vars_bloco_atividade_economica %in% names(individuo)
  ]
  
  vars_detalhe_trabalho_existentes <- vars_detalhe_trabalho_15mais[
    vars_detalhe_trabalho_15mais %in% names(individuo)
  ]

  # Segurança adicional: IND0440 e IND0450 são rendimento, não trabalho.
  # Portanto não podem entrar nas regras por idade do bloco de atividade econômica.
  vars_atividade_existentes <- setdiff(vars_atividade_existentes, vars_rendimento_sem_restricao_idade)
  vars_detalhe_trabalho_existentes <- setdiff(vars_detalhe_trabalho_existentes, vars_rendimento_sem_restricao_idade)
  
  if (length(vars_atividade_existentes) > 0) {
    for (v in vars_atividade_existentes) {
      ids <- which(universo_individual & idade_menor_5 & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Atividade econômica preenchida para menor de 5 anos",
        paste0("Pessoa com idade menor que 5 anos não deveria responder ", v, "."),
        "Crítica"
      )
    }
  }
  
  if (length(vars_detalhe_trabalho_existentes) > 0) {
    for (v in vars_detalhe_trabalho_existentes) {
      ids <- which(universo_individual & idade_5_14 & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Detalhamento do trabalho preenchido para 5 a 14 anos",
        paste0(
          "Para 5 a 14 anos, o questionário identifica trabalho infantil, mas não deve detalhar ",
          v,
          "."
        ),
        "Crítica"
      )
    }
  }
  
  vars_cobertura_0361_0368 <- c(
    "IND0361", "IND0362", "IND0363", "IND0364",
    "IND0365", "IND0366", "IND0367", "IND0368"
  )
  
  cobertura_0361_0368 <- alguma_variavel_codigo_local(
    individuo,
    vars_cobertura_0361_0368,
    1
  )
  
  ind0350 <- if ("IND0350" %in% names(individuo)) as.character(individuo$IND0350) else rep(NA_character_, nrow(individuo))
  ind0369 <- if ("IND0369" %in% names(individuo)) as.character(individuo$IND0369) else rep(NA_character_, nrow(individuo))
  ind0370 <- if ("IND0370" %in% names(individuo)) as.character(individuo$IND0370) else rep(NA_character_, nrow(individuo))
  ind0380 <- if ("IND0380" %in% names(individuo)) as.character(individuo$IND0380) else rep(NA_character_, nrow(individuo))
  ind0381 <- if ("IND0381" %in% names(individuo)) as.character(individuo$IND0381) else rep(NA_character_, nrow(individuo))
  ind0390 <- if ("IND0390" %in% names(individuo)) as.character(individuo$IND0390) else rep(NA_character_, nrow(individuo))
  
  ocupado_15mais <- universo_individual & idade_15_mais &
    (
      igual_codigo(ind0350, 1) |
        cobertura_0361_0368 |
        igual_codigo(ind0369, 1) |
        em_codigos(ind0370, 1:8)
    )
  
  nao_ocupado_15mais <- universo_individual & idade_15_mais & !ocupado_15mais
  

    #deve ser incluida tambem a IND0430
    # for (v in c("IND0400", "IND0410", "IND0420")) {
 
   for (v in c("IND0400", "IND0410", "IND0420", "IND0430")) { 
   if (v %in% names(individuo)) {
      ids <- which(ocupado_15mais & campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Ocupado sem detalhamento obrigatório do trabalho",
        paste0("Pessoa ocupada de 15 anos ou mais deveria ter ", v, " preenchida."),
        "Crítica"
      )
    }
  }
  
# Regra ajustada:
# IND0440 e IND0450 são variáveis de rendimento, não fazem parte do bloco de trabalho
# e podem estar preenchidas para qualquer pessoa, independentemente da idade ou
# da condição de ocupação.
# Por isso, não entram na regra de detalhamento de trabalho preenchido para não ocupado.


# for (v in c("IND0400", "IND0410", "IND0420", "IND0430", "IND0440", "IND0450")) { 
  
  for (v in c("IND0400", "IND0410", "IND0420", "IND0430")) {
    if (v %in% names(individuo)) {
      ids <- which(nao_ocupado_15mais & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Detalhamento de trabalho preenchido para não ocupado",
        paste0("Pessoa não ocupada de 15 anos ou mais não deveria ter ", v, " preenchida."),
        "Crítica"
      )
    }
  }
  
  if (all(c("IND0380", "IND0381", "IND0390") %in% names(individuo))) {
    
    cond_ir_ind0460 <- (
      (igual_codigo(individuo$IND0380, 1) & igual_codigo(individuo$IND0381, 1)) |
        (igual_codigo(individuo$IND0380, 1) & igual_codigo(individuo$IND0381, 2)) |
        (igual_codigo(individuo$IND0380, 2) & igual_codigo(individuo$IND0381, 1))
    )
    
    ids <- which(universo_individual & idade_15_mais & cond_ir_ind0460 & !campo_vazio(individuo$IND0390))
    adicionar_falha_individuo(
      ids,
      "IND0390",
      "IND0390 preenchida apesar de salto para IND0460",
      "Pelas combinações de IND0380 e IND0381, o fluxo deveria seguir para IND0460; IND0390 deveria estar vazia.",
      "Crítica"
    )
  }
  
  # if (all(c("IND0420", "IND0430") %in% names(individuo))) {
  #   
  #   ids <- which(ocupado_15mais & igual_codigo(individuo$IND0420, 3) & campo_vazio(individuo$IND0430))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0430",
  #     "IND0430 obrigatória para IND0420=3",
  #     "Quando IND0420=3, IND0430 deveria estar preenchida.",
  #     "Crítica"
  #   )
  #   
  #   ids <- which(
  #     ocupado_15mais &
  #       igual_codigo(individuo$IND0420, 3) &
  #       !campo_vazio(individuo$IND0430) &
  #       !em_codigos(individuo$IND0430, c(3, 4))
  #   )
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0430",
  #     "Combinação inválida IND0420=3 x IND0430",
  #     "Quando IND0420=3, IND0430 só pode assumir as categorias 3 ou 4.",
  #     "Crítica"
  #   )
  #   
  #   ids <- which(ocupado_15mais & em_codigos(individuo$IND0420, c(6, 7)) & campo_vazio(individuo$IND0430))
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0430",
  #     "IND0430 obrigatória para IND0420=6 ou 7",
  #     "Quando IND0420=6 ou 7, IND0430 deveria estar preenchida.",
  #     "Crítica"
  #   )
  #   
  #   ids <- which(
  #     ocupado_15mais &
  #       em_codigos(individuo$IND0420, c(6, 7)) &
  #       !campo_vazio(individuo$IND0430) &
  #       !em_codigos(individuo$IND0430, c(1, 2, 3))
  #   )
  #   adicionar_falha_individuo(
  #     ids,
  #     "IND0430",
  #     "Combinação inválida IND0420=6/7 x IND0430",
  #     "Quando IND0420=6 ou 7, IND0430 só pode assumir as categorias 1, 2 ou 3.",
  #     "Crítica"
  #   )
    # ------------------------------------------------------
    # REGRA DESATIVADA A PEDIDO
    # ------------------------------------------------------
    # Regra comentada para não ser executada:
    # "IND0430 preenchida indevidamente para IND0420 menor que 5"
    #
    # Justificativa operacional:
    # Esta verificação foi mantida no script apenas como referência,
    # mas não deve gerar falha na execução atual.
    #
    # ind0420_num <- converter_numero_local(individuo$IND0420)
    # 
    # ids <- which(
    #   ocupado_15mais &
    #     !is.na(ind0420_num) &
    #     ind0420_num < 5 &
    #     !igual_codigo(individuo$IND0420, 3) &
    #     !campo_vazio(individuo$IND0430)
    # )
    # 
    # adicionar_falha_individuo(
    #   ids,
    #   "IND0430",
    #   "IND0430 preenchida indevidamente para IND0420 menor que 5",
    #   "Para IND0420 menor que 5, exceto IND0420=3, o fluxo deveria seguir para IND0440; IND0430 deveria estar vazia.",
    #   "Crítica"
    # )
  }
  
  # ----------------------------------------------------------
  # 12.1 Validação do fluxo das perguntas de trabalho
  # ----------------------------------------------------------
  # Objetivo:
  # Verificar se o XML/CAPI respeitou os saltos internos do bloco de trabalho.
  #
  # Universo desta regra:
  # - Pessoas no universo do questionário individual completo;
  # - Pessoas com 15 anos ou mais.
  #
  # Observação importante:
  # Para pessoas de 5 a 14 anos, o questionário pode identificar trabalho
  # infantil, mas não deve abrir ocupação, atividade econômica, posição
  # ou setor institucional. Essa regra já é tratada em outro ponto do script.
  #
  # IND0440 e IND0450 são variáveis de rendimento e não fazem parte do bloco
  # de trabalho; podem estar preenchidas para qualquer pessoa, independentemente
  # da idade e da condição de ocupação.
  #
  # Regras de salto verificadas nesta seção:
  # 1) IND0350 = 1  -> deve saltar diretamente para IND0400.
  # 2) IND0361 = 1  -> deve saltar diretamente para IND0400.
  # 3) IND0362 = 1  -> deve saltar diretamente para IND0400.
  # 4) IND0363 = 1  -> deve saltar diretamente para IND0400.
  # 5) IND0364 = 1  -> deve saltar diretamente para IND0400.
  # 6) IND0365 = 1  -> deve saltar diretamente para IND0400.
  # 7) IND0366 = 1  -> deve saltar diretamente para IND0400.
  # 8) IND0367 = 1  -> deve saltar diretamente para IND0400.
  # 9) IND0368 = 1  -> deve saltar diretamente para IND0400.
  # 10) IND0369 = 1 -> deve saltar diretamente para IND0400.
  # 11) IND0370 em 1:8 -> deve saltar diretamente para IND0400.
  #
  # Esta seção deve ser inserida no script 14 depois da criação dos objetos:
  #   vars_cobertura_0361_0368
  #   ind0350
  #   ind0369
  #   ind0370
  #   ind0380
  #   ind0381
  #   ind0390
  #
  # E antes da regra geral:
  #   ocupado_15mais <- ...
  
  # Universo da validação do fluxo completo de trabalho
  universo_trabalho_15mais <- universo_individual & idade_15_mais
  
  # ----------------------------------------------------------
  # 12.1.1 Função auxiliar: registrar perguntas preenchidas fora do fluxo
  # ----------------------------------------------------------
  
  registrar_preenchidas_fora_fluxo_trabalho <- function(condicao, vars_que_deveriam_estar_vazias, origem_salto) {
    
    vars_existentes <- vars_que_deveriam_estar_vazias[
      vars_que_deveriam_estar_vazias %in% names(individuo)
    ]
    
    if (length(vars_existentes) == 0) {
      return(NULL)
    }
    
    for (v in vars_existentes) {
      ids <- which(condicao & !campo_vazio(individuo[[v]]))
      
      adicionar_falha_individuo(
        ids,
        v,
        "Pergunta de trabalho preenchida apesar de salto para ocupação",
        paste0(
          origem_salto,
          " deveria saltar diretamente para IND0400. A variável ",
          v,
          " deveria estar vazia."
        ),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 12.1.2 Função auxiliar: verificar se o fluxo chegou à ocupação
  # ----------------------------------------------------------
  
  registrar_ocupacao_nao_aberta_apos_salto <- function(condicao, origem_salto) {
    
    if (!("IND0400" %in% names(individuo))) {
      return(NULL)
    }
    
    ids <- which(condicao & campo_vazio(individuo$IND0400))
    
    adicionar_falha_individuo(
      ids,
      "IND0400",
      "Fluxo de trabalho não chegou à ocupação",
      paste0(
        origem_salto,
        " classifica a pessoa como ocupada e deveria abrir IND0400, mas IND0400 está vazia."
      ),
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12.1.3 IND0350 = 1 deve saltar diretamente para IND0400
  # ----------------------------------------------------------
  # Se a pessoa respondeu que trabalhou, as perguntas de cobertura,
  # afastamento, situação sem trabalho e procura de trabalho não devem ser abertas.
  
  if ("IND0350" %in% names(individuo)) {
    
    cond_ind0350_sim <- universo_trabalho_15mais & igual_codigo(individuo$IND0350, 1)
    
    vars_vazias_apos_ind0350_sim <- c(
      "IND0361", "IND0362", "IND0363", "IND0364",
      "IND0365", "IND0366", "IND0367", "IND0368",
      "IND0369", "IND0370", "IND0380", "IND0381", "IND0390"
    )
    
    registrar_preenchidas_fora_fluxo_trabalho(
      condicao = cond_ind0350_sim,
      vars_que_deveriam_estar_vazias = vars_vazias_apos_ind0350_sim,
      origem_salto = "IND0350=1"
    )
    
    registrar_ocupacao_nao_aberta_apos_salto(
      condicao = cond_ind0350_sim,
      origem_salto = "IND0350=1"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12.1.4 IND0361 a IND0368 = 1 devem saltar diretamente para IND0400
  # ----------------------------------------------------------
  # As perguntas IND0361 a IND0368 são perguntas de cobertura do trabalho.
  # Quando qualquer uma delas é respondida com SIM, a pessoa deve ser tratada
  # como ocupada e deve saltar diretamente para IND0400.
  #
  # Exemplo:
  # - Se IND0361=1, então IND0362 a IND0390 devem estar vazias.
  # - Se IND0362=1, então IND0363 a IND0390 devem estar vazias.
  # - E assim sucessivamente.
  
  vars_cobertura_0361_0368 <- c(
    "IND0361", "IND0362", "IND0363", "IND0364",
    "IND0365", "IND0366", "IND0367", "IND0368"
  )
  
  for (i in seq_along(vars_cobertura_0361_0368)) {
    
    v_atual <- vars_cobertura_0361_0368[i]
    
    if (v_atual %in% names(individuo)) {
      
      cond_cobertura_sim <- universo_trabalho_15mais & igual_codigo(individuo[[v_atual]], 1)
      
      vars_cobertura_posteriores <- character(0)
      
      if (i < length(vars_cobertura_0361_0368)) {
        vars_cobertura_posteriores <- vars_cobertura_0361_0368[(i + 1):length(vars_cobertura_0361_0368)]
      }
      
      vars_vazias_apos_cobertura_sim <- c(
        vars_cobertura_posteriores,
        "IND0369", "IND0370", "IND0380", "IND0381", "IND0390"
      )
      
      registrar_preenchidas_fora_fluxo_trabalho(
        condicao = cond_cobertura_sim,
        vars_que_deveriam_estar_vazias = vars_vazias_apos_cobertura_sim,
        origem_salto = paste0(v_atual, "=1")
      )
      
      registrar_ocupacao_nao_aberta_apos_salto(
        condicao = cond_cobertura_sim,
        origem_salto = paste0(v_atual, "=1")
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 12.1.5 IND0369 = 1 deve saltar diretamente para IND0400
  # ----------------------------------------------------------
  # Se a pessoa estava temporariamente afastada do trabalho, deve ser
  # classificada como ocupada e seguir para ocupação.
  
  if ("IND0369" %in% names(individuo)) {
    
    cond_ind0369_sim <- universo_trabalho_15mais & igual_codigo(individuo$IND0369, 1)
    
    vars_vazias_apos_ind0369_sim <- c(
      "IND0370", "IND0380", "IND0381", "IND0390"
    )
    
    registrar_preenchidas_fora_fluxo_trabalho(
      condicao = cond_ind0369_sim,
      vars_que_deveriam_estar_vazias = vars_vazias_apos_ind0369_sim,
      origem_salto = "IND0369=1"
    )
    
    registrar_ocupacao_nao_aberta_apos_salto(
      condicao = cond_ind0369_sim,
      origem_salto = "IND0369=1"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12.1.6 IND0370 em 1:8 deve saltar diretamente para IND0400
  # ----------------------------------------------------------
  # As categorias 1 a 8 de IND0370 também classificam a pessoa como ocupada.
  # Nesses casos, perguntas de procura/disponibilidade não devem ser abertas.
  
  if ("IND0370" %in% names(individuo)) {
    
    cond_ind0370_ocupado <- universo_trabalho_15mais & em_codigos(individuo$IND0370, 1:8)
    
    vars_vazias_apos_ind0370_ocupado <- c(
      "IND0380", "IND0381", "IND0390"
    )
    
    registrar_preenchidas_fora_fluxo_trabalho(
      condicao = cond_ind0370_ocupado,
      vars_que_deveriam_estar_vazias = vars_vazias_apos_ind0370_ocupado,
      origem_salto = "IND0370 em 1:8"
    )
    
    registrar_ocupacao_nao_aberta_apos_salto(
      condicao = cond_ind0370_ocupado,
      origem_salto = "IND0370 em 1:8"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12.1.7 IND0350 = 2 deve continuar para a primeira pergunta de cobertura
  # ----------------------------------------------------------
  # Se a pessoa respondeu que não trabalhou, a primeira pergunta de cobertura
  # deve ser aberta, desde que esteja no universo de 15 anos ou mais.
  
  if (all(c("IND0350", "IND0361") %in% names(individuo))) {
    
    cond_ind0350_nao <- universo_trabalho_15mais & igual_codigo(individuo$IND0350, 2)
    
    ids <- which(cond_ind0350_nao & campo_vazio(individuo$IND0361))
    
    adicionar_falha_individuo(
      ids,
      "IND0361",
      "Fluxo de trabalho não continuou após IND0350=2",
      "IND0350=2 deveria abrir IND0361, mas IND0361 está vazia.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12.1.8 Todas as coberturas IND0361 a IND0368 = 2 devem abrir IND0369
  # ----------------------------------------------------------
  # Se a pessoa respondeu NÃO a todas as perguntas de cobertura do trabalho,
  # o fluxo deve seguir para IND0369.
  
  vars_cobertura_existentes <- vars_cobertura_0361_0368[
    vars_cobertura_0361_0368 %in% names(individuo)
  ]
  
  if (length(vars_cobertura_existentes) == length(vars_cobertura_0361_0368) && "IND0369" %in% names(individuo)) {
    
    matriz_cobertura_nao <- do.call(
      cbind,
      lapply(vars_cobertura_existentes, function(v) {
        igual_codigo(individuo[[v]], 2)
      })
    )
    
    cond_todas_coberturas_nao <- universo_trabalho_15mais &
      rowSums(matriz_cobertura_nao, na.rm = TRUE) == length(vars_cobertura_0361_0368)
    
    ids <- which(cond_todas_coberturas_nao & campo_vazio(individuo$IND0369))
    
    adicionar_falha_individuo(
      ids,
      "IND0369",
      "Fluxo de trabalho não continuou após perguntas de cobertura",
      "Quando IND0361 a IND0368 são todas iguais a 2, o fluxo deveria abrir IND0369, mas IND0369 está vazia.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12.1.9 IND0369 = 2 deve abrir IND0370
  # ----------------------------------------------------------
  
  if (all(c("IND0369", "IND0370") %in% names(individuo))) {
    
    cond_ind0369_nao <- universo_trabalho_15mais & igual_codigo(individuo$IND0369, 2)
    
    ids <- which(cond_ind0369_nao & campo_vazio(individuo$IND0370))
    
    adicionar_falha_individuo(
      ids,
      "IND0370",
      "Fluxo de trabalho não continuou após IND0369=2",
      "IND0369=2 deveria abrir IND0370, mas IND0370 está vazia.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12.1.10 IND0370 fora de 1:8 deve abrir IND0380
  # ----------------------------------------------------------
  # Quando IND0370 não classifica a pessoa como ocupada, o fluxo deve seguir
  # para as perguntas de procura/disponibilidade de trabalho.
  #
  # Observação: esta regra considera como não ocupadas as categorias de IND0370
  # diferentes de 1 a 8, quando preenchidas.
  
  if (all(c("IND0370", "IND0380") %in% names(individuo))) {
    
    cond_ind0370_nao_ocupado <- universo_trabalho_15mais &
      !campo_vazio(individuo$IND0370) &
      !em_codigos(individuo$IND0370, 1:8)
    
    ids <- which(cond_ind0370_nao_ocupado & campo_vazio(individuo$IND0380))
    
    adicionar_falha_individuo(
      ids,
      "IND0380",
      "Fluxo de trabalho não continuou após IND0370 não ocupado",
      "IND0370 preenchida com categoria que não classifica ocupado deveria abrir IND0380, mas IND0380 está vazia.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 13. Estado civil
  # ----------------------------------------------------------
  
  if ("IND0460" %in% names(individuo)) {
    ids <- which(universo_individual & !is.na(idade_servidor) & idade_servidor < 12 & !campo_vazio(individuo$IND0460))
    adicionar_falha_individuo(
      ids,
      "IND0460",
      "Estado civil preenchido para menor de 12 anos",
      "Pessoas menores de 12 anos não deveriam responder estado civil.",
      "Crítica"
    )
    
    ids <- which(universo_individual & idade_12_mais & campo_vazio(individuo$IND0460))
    adicionar_falha_individuo(
      ids,
      "IND0460",
      "Estado civil não preenchido para 12 anos ou mais",
      "Pessoas de 12 anos ou mais deveriam ter IND0460 preenchida.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 14. Fecundidade
  # ----------------------------------------------------------
  # Regras conforme XML vigente e revisão metodológica:
  # - Variáveis gerais de fecundidade: mulheres de 12 anos ou mais.
  # - Nascimentos nos últimos 12 meses: mulheres de 12 a 49 anos.
  # - IND0511 + IND0512 representa filhos vivos, não IND0511 + IND0513.

  vars_fec_mulher_12mais <- c(
    "IND0490", "IND0501", "IND0502",
    "IND0511", "IND0512",
    "IND0520", "IND0521", "IND052A", "IND052B", "IND052C",
    "IND0530", "IND0540"
  )

  vars_fec_mulher_12_49 <- c(
    "IND0513", "IND0514", "IND0515"
  )

  vars_fec_existentes <- vars_bloco_fecundidade[
    vars_bloco_fecundidade %in% names(individuo)
  ]

  # Qualquer variável de fecundidade preenchida por homem ou por mulher menor de 12 anos é falha.
  if (length(vars_fec_existentes) > 0) {
    for (v in vars_fec_existentes) {
      ids <- which(
        universo_individual &
          (!igual_codigo(sexo, 2) | (!is.na(idade_servidor) & idade_servidor < 12)) &
          !campo_vazio(individuo[[v]])
      )

      adicionar_falha_individuo(
        ids,
        v,
        "Fecundidade preenchida fora do universo",
        paste0(
          "O bloco de fecundidade só deveria ser respondido por mulheres de 12 anos ou mais; ",
          v,
          " deveria estar vazia."
        ),
        "Crítica"
      )
    }
  }

  # Variáveis gerais de fecundidade para mulheres de 12+.
  for (v in vars_fec_mulher_12mais[vars_fec_mulher_12mais %in% names(individuo)]) {
    ids <- which(
      universo_individual &
        igual_codigo(sexo, 2) &
        !is.na(idade_servidor) &
        idade_servidor >= 12 &
        campo_vazio(individuo[[v]]) &
        !(v %in% c("IND0521", "IND052A", "IND052B", "IND052C", "IND0540"))
    )

    # IND0521/IND052A/IND052B/IND052C e IND0540 possuem regras condicionais específicas abaixo.
    adicionar_falha_individuo(
      ids,
      v,
      "Fecundidade não preenchida para mulher de 12 anos ou mais",
      paste0("Mulheres de 12 anos ou mais deveriam ter ", v, " preenchida quando o fluxo exige."),
      "Crítica"
    )
  }

  # Variáveis de nascimentos nos últimos 12 meses para mulheres de 12 a 49 anos.
  if ("IND0513" %in% names(individuo)) {
    ids <- which(
      universo_individual &
        igual_codigo(sexo, 2) &
        !is.na(idade_servidor) &
        idade_servidor >= 12 & idade_servidor <= 49 &
        campo_vazio(individuo$IND0513)
    )

    adicionar_falha_individuo(
      ids,
      "IND0513",
      "Nascimentos nos últimos 12 meses não informado",
      "Mulheres de 12 a 49 anos deveriam ter IND0513 preenchida.",
      "Crítica"
    )

    ids <- which(
      universo_individual &
        igual_codigo(sexo, 2) &
        !is.na(idade_servidor) &
        (idade_servidor < 12 | idade_servidor > 49) &
        !campo_vazio(individuo$IND0513)
    )

    adicionar_falha_individuo(
      ids,
      "IND0513",
      "Nascimentos nos últimos 12 meses preenchido fora do universo 12-49",
      "IND0513 só deveria estar preenchida para mulheres de 12 a 49 anos.",
      "Crítica"
    )
  }

  for (v in c("IND0514", "IND0515")) {
    if (v %in% names(individuo)) {
      ids <- which(
        universo_individual &
          igual_codigo(sexo, 2) &
          !is.na(idade_servidor) &
          (idade_servidor < 12 | idade_servidor > 49) &
          !campo_vazio(individuo[[v]])
      )

      adicionar_falha_individuo(
        ids,
        v,
        "Quantidade de nascimentos recentes preenchida fora do universo 12-49",
        paste0(v, " só deveria estar preenchida para mulheres de 12 a 49 anos, conforme IND0513."),
        "Crítica"
      )
    }
  }

  # Consistência dos filhos vivos.
  if (all(c("IND0501", "IND0511") %in% names(individuo))) {
    filhos_homens_nascidos <- converter_numero_local(individuo$IND0501)
    filhos_homens_vivos <- converter_numero_local(individuo$IND0511)

    ids <- which(
      universo_individual & mulher_12_mais &
        !is.na(filhos_homens_nascidos) &
        !is.na(filhos_homens_vivos) &
        filhos_homens_vivos > filhos_homens_nascidos
    )

    adicionar_falha_individuo(
      ids,
      "IND0511",
      "Filhos homens vivos maior que filhos homens nascidos vivos",
      "IND0511 não pode ser maior que IND0501.",
      "Crítica"
    )
  }

  if (all(c("IND0502", "IND0512") %in% names(individuo))) {
    filhas_mulheres_nascidas <- converter_numero_local(individuo$IND0502)
    filhas_mulheres_vivas <- converter_numero_local(individuo$IND0512)

    ids <- which(
      universo_individual & mulher_12_mais &
        !is.na(filhas_mulheres_nascidas) &
        !is.na(filhas_mulheres_vivas) &
        filhas_mulheres_vivas > filhas_mulheres_nascidas
    )

    adicionar_falha_individuo(
      ids,
      "IND0512",
      "Filhas mulheres vivas maior que filhas mulheres nascidas vivas",
      "IND0512 não pode ser maior que IND0502.",
      "Crítica"
    )
  }

  if (all(c("IND0490", "IND0511", "IND0512") %in% names(individuo))) {
    total_filhos_nascidos <- converter_numero_local(individuo$IND0490)
    total_filhos_vivos <- converter_numero_local(individuo$IND0511) + converter_numero_local(individuo$IND0512)

    ids <- which(
      universo_individual & mulher_12_mais &
        !is.na(total_filhos_nascidos) &
        !is.na(total_filhos_vivos) &
        total_filhos_vivos > total_filhos_nascidos
    )

    adicionar_falha_individuo(
      ids,
      "IND0490/IND0511/IND0512",
      "Filhos vivos maior que total de filhos nascidos vivos",
      "IND0511 + IND0512 não pode ser maior que IND0490.",
      "Crítica"
    )
  }

  # Nascimentos nos últimos 12 meses: IND0513 controla IND0514 e IND0515.
  if (all(c("IND0513", "IND0514", "IND0515") %in% names(individuo))) {
    ids <- which(universo_individual & mulher_12_49 & igual_codigo(individuo$IND0513, 1) & campo_vazio(individuo$IND0514))
    adicionar_falha_individuo(
      ids,
      "IND0514",
      "Nascimentos masculinos recentes não preenchidos para IND0513=1",
      "Quando IND0513=1, IND0514 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(universo_individual & mulher_12_49 & igual_codigo(individuo$IND0513, 1) & campo_vazio(individuo$IND0515))
    adicionar_falha_individuo(
      ids,
      "IND0515",
      "Nascimentos femininos recentes não preenchidos para IND0513=1",
      "Quando IND0513=1, IND0515 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(universo_individual & mulher_12_49 & igual_codigo(individuo$IND0513, 2) & (!campo_vazio(individuo$IND0514) | !campo_vazio(individuo$IND0515)))
    adicionar_falha_individuo(
      ids,
      "IND0514/IND0515",
      "Nascimentos recentes preenchidos para IND0513=2",
      "Quando IND0513=2, IND0514 e IND0515 deveriam estar vazias.",
      "Crítica"
    )

    nascimentos_12m <- converter_numero_local(individuo$IND0514) + converter_numero_local(individuo$IND0515)

    ids <- which(universo_individual & mulher_12_49 & !is.na(nascimentos_12m) & nascimentos_12m < 0)
    adicionar_falha_individuo(
      ids,
      "IND0514/IND0515",
      "Nascimentos nos últimos 12 meses negativo",
      "O total de nascimentos nos últimos 12 meses não pode ser negativo.",
      "Crítica"
    )

    if ("IND0501" %in% names(individuo)) {
      ids <- which(universo_individual & mulher_12_49 & !is.na(converter_numero_local(individuo$IND0514)) & !is.na(converter_numero_local(individuo$IND0501)) & converter_numero_local(individuo$IND0514) > converter_numero_local(individuo$IND0501))
      adicionar_falha_individuo(
        ids,
        "IND0514",
        "Nascimentos masculinos recentes maior que filhos homens nascidos vivos",
        "IND0514 não pode ser maior que IND0501.",
        "Crítica"
      )
    }

    if ("IND0502" %in% names(individuo)) {
      ids <- which(universo_individual & mulher_12_49 & !is.na(converter_numero_local(individuo$IND0515)) & !is.na(converter_numero_local(individuo$IND0502)) & converter_numero_local(individuo$IND0515) > converter_numero_local(individuo$IND0502))
      adicionar_falha_individuo(
        ids,
        "IND0515",
        "Nascimentos femininos recentes maior que filhas mulheres nascidas vivas",
        "IND0515 não pode ser maior que IND0502.",
        "Crítica"
      )
    }

    if ("IND0490" %in% names(individuo)) {
      ids <- which(universo_individual & mulher_12_49 & !is.na(nascimentos_12m) & !is.na(converter_numero_local(individuo$IND0490)) & nascimentos_12m > converter_numero_local(individuo$IND0490))
      adicionar_falha_individuo(
        ids,
        "IND0490/IND0514/IND0515",
        "Nascimentos recentes maior que total de filhos nascidos vivos",
        "IND0514 + IND0515 não pode ser maior que IND0490.",
        "Crítica"
      )
    }
  }

  # Data de nascimento do último filho: IND0520 controla IND0521 e componentes da data.
  if (all(c("IND0520", "IND0521") %in% names(individuo))) {
    ids <- which(universo_individual & mulher_12_mais & igual_codigo(individuo$IND0520, 1) & campo_vazio(individuo$IND0521))
    adicionar_falha_individuo(
      ids,
      "IND0521",
      "Data do último filho obrigatória para IND0520=1",
      "Quando IND0520=1, IND0521 deve estar preenchida.",
      "Crítica"
    )

    vars_data_ultimo_filho <- c("IND0521", "IND052A", "IND052B", "IND052C")
    vars_data_ultimo_filho <- vars_data_ultimo_filho[vars_data_ultimo_filho %in% names(individuo)]

    for (v in vars_data_ultimo_filho) {
      ids <- which(universo_individual & mulher_12_mais & igual_codigo(individuo$IND0520, 2) & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Data do último filho preenchida para IND0520=2",
        paste0("Quando IND0520=2, ", v, " deveria estar vazia."),
        "Crítica"
      )
    }
  }

  if ("IND052A" %in% names(individuo)) {
    dia_ultimo <- converter_numero_local(individuo$IND052A)
    ids <- which(!campo_vazio(individuo$IND052A) & !is.na(dia_ultimo) & (dia_ultimo < 1 | dia_ultimo > 31))
    adicionar_falha_individuo(
      ids,
      "IND052A",
      "Dia do último filho inválido",
      "IND052A deve estar entre 1 e 31.",
      "Crítica"
    )
  }

  if ("IND052B" %in% names(individuo)) {
    mes_ultimo <- converter_numero_local(individuo$IND052B)
    ids <- which(!campo_vazio(individuo$IND052B) & !is.na(mes_ultimo) & (mes_ultimo < 1 | mes_ultimo > 12))
    adicionar_falha_individuo(
      ids,
      "IND052B",
      "Mês do último filho inválido",
      "IND052B deve estar entre 1 e 12.",
      "Crítica"
    )
  }

  # IND0530 controla IND0540.
  if (all(c("IND0530", "IND0540") %in% names(individuo))) {
    ids <- which(universo_individual & mulher_12_mais & igual_codigo(individuo$IND0530, 1) & campo_vazio(individuo$IND0540))
    adicionar_falha_individuo(
      ids,
      "IND0540",
      "IND0540 obrigatória para IND0530=1",
      "Quando IND0530=1, IND0540 deve estar preenchida.",
      "Crítica"
    )

    ids <- which(universo_individual & mulher_12_mais & !igual_codigo(individuo$IND0530, 1) & !campo_vazio(individuo$IND0540))
    adicionar_falha_individuo(
      ids,
      "IND0540",
      "IND0540 preenchida fora do fluxo",
      "Quando IND0530 é diferente de 1, IND0540 deveria estar vazia.",
      "Crítica"
    )
  }


  # ----------------------------------------------------------
  # 15. Respondente
  # ----------------------------------------------------------
  
  for (v in vars_bloco_respondente) {
    if (v %in% names(individuo)) {
      ids <- which(fora_universo_individuo & !campo_vazio(individuo[[v]]))
      adicionar_falha_individuo(
        ids,
        v,
        "Respondente preenchido fora do universo individual",
        paste0(v, " deveria estar vazia para pessoa fora do universo do questionário individual."),
        "Crítica"
      )
    }
  }
  
  if (exists("bases")) {
    bases$individuo <- individuo
  }
# }


# ------------------------------------------------------------
# 16. Resumo das falhas do indivíduo
# ------------------------------------------------------------



# Remapear id_registro para a linha da base original antes da padronização e gravação.
# As regras foram avaliadas somente nos alojamentos comuns, mas a marcação da base
# deve usar os índices originais da tabela individuo completa.
falhas_individuo <- remapear_id_registro_para_base_original_local(
  falhas_individuo,
  individuo
)

individuo_analise_questionario_14 <- individuo

# ------------------------------------------------------------
# Padronizar falhas com dicionário de regras de validação
# ------------------------------------------------------------
# A partir deste ponto, cada falha recebe um identificador único de regra
# e a coluna regra passa a exibir: CODIGO - descrição da regra.
# A coluna variavel passa a exibir: VARIAVEL (descrição da variável),
# quando a descrição existir no dicionário SAR.

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_individuo <- padronizar_falhas_com_dicionario_regras(
    falhas_individuo,
    "individuo",
    "14_validar_questionario_individuo.R"
  )
}
resumo_falhas_individuo <- falhas_individuo %>%
  group_by(variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), variavel)

if (nrow(resumo_falhas_individuo) == 0) {
  resumo_falhas_individuo <- data.frame(
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

falhas_por_gravidade <- falhas_individuo %>%
  group_by(gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias))

if (nrow(falhas_por_gravidade) == 0) {
  falhas_por_gravidade <- data.frame(
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 17. Salvar resultados em CSV
# ------------------------------------------------------------

arquivo_falhas_individuo <- file.path(
  pasta_falhas,
  paste0("falhas_questionario_individuo.csv")
)

arquivo_resumo_individuo <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_questionario_individuo.csv")
)

arquivo_html_individuo <- file.path(
  pasta_relatorios,
  paste0("relatorio_falhas_questionario_individuo.html")
)

# write_csv(falhas_individuo, arquivo_falhas_individuo)
# write_csv(resumo_falhas_individuo, arquivo_resumo_individuo)

write_csv2(falhas_individuo, arquivo_falhas_individuo)
write_csv2(resumo_falhas_individuo, arquivo_resumo_individuo)

# Atualizar e persistir a base de validação do módulo.
# A gravação é feita sobre a base original completa, para não remover registros
# de alojamentos coletivos do RDS de validação. As falhas já foram remapeadas
# para os índices originais.
base_individuo_para_gravar_14 <- individuo_base_completa_antes_filtro_14

if ("LINHA_ORIGINAL_VALIDACAO" %in% names(base_individuo_para_gravar_14)) {
  base_individuo_para_gravar_14$LINHA_ORIGINAL_VALIDACAO <- NULL
}

individuo_validacao <- atualizar_base_com_falhas_modulo_local(
  base_individuo_para_gravar_14,
  falhas_individuo
)

individuo <- individuo_validacao
bases[["individuo"]] <- individuo
gravar_base_validacao_modulo_local(individuo, "individuo")
# ------------------------------------------------------------
# 18. Gerar relatório HTML
# ------------------------------------------------------------

escapar_html <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
}

gerar_linhas_tabela <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  if (nrow(df) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }
  
  linhas <- apply(df[, colunas, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}

limite_linhas_html <- 500
falhas_individuo_html <- head(falhas_individuo, limite_linhas_html)

base_relatorio_questionario_14 <- if (exists("individuo_analise_questionario_14")) individuo_analise_questionario_14 else individuo

total_registros_individuo <- nrow(base_relatorio_questionario_14)
total_falhas_individuo <- nrow(falhas_individuo)
total_tipos_falha <- nrow(resumo_falhas_individuo)
total_falhas_criticas <- sum(falhas_individuo$gravidade == "Crítica", na.rm = TRUE)

total_15mais <- sum(idade_15_mais, na.rm = TRUE)
total_5_14 <- sum(idade_5_14, na.rm = TRUE)
total_mulher_12mais <- sum(mulher_12_mais, na.rm = TRUE)
total_ocupado_15mais <- sum(ocupado_15mais, na.rm = TRUE)

html_individuo <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Falhas - Questionário Individual</title>
<style>
  body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background-color: #f5f7fb; color: #222; }
  h1 { color: #12355b; margin-bottom: 4px; }
  h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d8e2ef; padding-bottom: 6px; }
  .subtitulo { color: #555; margin-top: 0; margin-bottom: 22px; }
  .cards { display: flex; gap: 14px; flex-wrap: wrap; margin-bottom: 20px; }
  .card { background: white; border-radius: 10px; padding: 16px 18px; box-shadow: 0 2px 8px rgba(0,0,0,0.08); min-width: 180px; border-left: 6px solid #2f5f98; }
  .card.problema { border-left-color: #b00020; }
  .card.alerta { border-left-color: #b8860b; }
  .card .numero { font-size: 28px; font-weight: bold; color: #12355b; }
  .card .rotulo { font-size: 13px; color: #666; margin-top: 4px; }
  table { border-collapse: collapse; width: 100%; background: white; box-shadow: 0 2px 8px rgba(0,0,0,0.06); border-radius: 8px; overflow: hidden; margin-bottom: 24px; }
  th { background: #12355b; color: white; text-align: left; padding: 9px; font-size: 13px; }
  td { border-bottom: 1px solid #e6e9ef; padding: 8px; font-size: 12px; vertical-align: top; }
  tr:nth-child(even) td { background: #f9fbfe; }
  .sem-registros { text-align: center; padding: 18px; color: #237a35; font-weight: bold; }
  .nota { background: #fff8e5; border-left: 6px solid #d49b00; padding: 12px 14px; border-radius: 8px; margin-bottom: 20px; font-size: 13px; }
  .rodape { color: #666; font-size: 12px; margin-top: 30px; }
</style>
</head>
<body>

<h1>Relatório de Falhas - Questionário Individual</h1>
<p class='subtitulo'>Validação diária RGPH4 | Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_registros_individuo, "</div><div class='rotulo'>Registros em individuo.csv</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_individuo, "</div><div class='rotulo'>Falhas encontradas</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_criticas, "</div><div class='rotulo'>Falhas críticas</div></div>
  <div class='card alerta'><div class='numero'>", total_tipos_falha, "</div><div class='rotulo'>Tipos de falha</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_5_14), "</div><div class='rotulo'>Pessoas de 5 a 14 anos</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_15mais), "</div><div class='rotulo'>Pessoas de 15 anos ou mais</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_ocupado_15mais), "</div><div class='rotulo'>Ocupados 15+ calculados</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_mulher_12mais), "</div><div class='rotulo'>Mulheres de 12 anos ou mais</div></div>
</div>

<div class='nota'>
Este relatório valida apenas falhas que não deveriam passar pelo XML/CAPI: universos de idade e sexo, domínios, saltos, detalhamento indevido, atividade econômica, estado civil e fecundidade. Pessoas com IND0040=2 e IND0050=2 devem ter todo o questionário individual completo vazio.
</div>

<h2>Resumo por gravidade</h2>
<table>
  <tr><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(falhas_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha por gravidade."), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Variável</th><th>Regra</th><th>Detalhe</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_individuo, c("variavel", "regra", "detalhe", "gravidade", "ocorrencias"), "Nenhuma falha encontrada para este módulo."), "
</table>

<h2>Falhas detalhadas</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_linhas_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>ID</th>
    <th>Região</th>
    <th>Setor</th>
    <th>DR</th>
    <th>Alojamento</th>
    <th>Agregado</th>
    <th>Indivíduo</th>
    <th>Ordem</th>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    falhas_individuo_html,
    c("id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "ALA000", "AFA000", "INA000", "IND0010", "variavel", "regra", "detalhe", "gravidade"),
    "Nenhuma falha detalhada encontrada."
  ), "
</table>

<p class='rodape'>
CSV detalhado: ", escapar_html(arquivo_falhas_individuo), "<br>
CSV resumo: ", escapar_html(arquivo_resumo_individuo), "<br>
HTML: ", escapar_html(arquivo_html_individuo), "
</p>

</body>
</html>"
)

writeLines(html_individuo, arquivo_html_individuo, useBytes = TRUE)


# ------------------------------------------------------------
# 19. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Validação do questionário individual concluída\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Total de falhas registradas:", nrow(falhas_individuo), "\n")
  cat("Falhas detalhadas:", arquivo_falhas_individuo, "\n")
  cat("Resumo CSV:", arquivo_resumo_individuo, "\n")
  cat("Relatório HTML:", arquivo_html_individuo, "\n")
  cat("============================================================\n")
}
