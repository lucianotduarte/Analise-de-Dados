# ============================================================
# 12_validar_agregado.R
# RGPH4 - Validação diária do módulo Agregado Familiar
# ============================================================
# Este script valida regras estruturais, domínios e controles de
# integridade do questionário de agregado familiar.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#   03_ler_dados_brutos.R
#   04_auditar_estrutura_tabelas.R
#   05_preparar_bases_derivadas.R
#   10_validar_edificio.R
#   11_validar_alojamento.R
#
# Princípios:
# - Não alterar os dados originais.
# - Não transformar vazios em NA.
# - Usar campo_vazio() apenas no momento da regra.
# - Registrar somente falhas que não deveriam passar pelo XML/CAPI.
#
# Regra de saída:
# - As pastas são fixas: resumos, falhas e relatorios.
# - O identificador da execução, id_execucao, entra no nome dos
#   arquivos para evitar sobrescrever resultados anteriores.
# - O script gera saída em CSV e também relatório HTML.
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

if (!exists("agregado")) {
  stop("Objeto 'agregado' não existe. Execute antes o script 03_ler_dados_brutos.R.")
}

if (!exists("alojamento")) {
  alojamento <- data.frame()
}

if (!exists("individuo")) {
  individuo <- data.frame()
}

if (!exists("agregado_emigracao")) {
  agregado_emigracao <- data.frame()
}

if (!exists("agregado_mortalidade")) {
  agregado_mortalidade <- data.frame()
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


# Carregar base de validação do módulo Agregado criada pelo script 05, se existir.
agregado <- carregar_base_validacao_modulo_local("agregado", agregado)

if (!exists("bases") || !is.list(bases)) {
  bases <- list()
}

bases[["agregado"]] <- agregado


# ------------------------------------------------------------
# 3. Criar base de falhas do módulo Agregado
# ------------------------------------------------------------

falhas_agregado <- data.frame(
  modulo = character(),
  id_registro = character(),
  COD_REGIAO = character(),
  COD_SETOR = character(),
  COD_DR = character(),
  COD_LOC = character(),
  EDA000 = character(),
  ALA000 = character(),
  AFA000 = character(),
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

adicionar_falha_agregado <- function(ids, variavel, regra, detalhe, gravidade = "Alta") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) {
    return(NULL)
  }
  
  novas <- data.frame(
    modulo = "agregado",
    id_registro = as.character(ids),
    COD_REGIAO = pegar_valor(agregado, "COD_REGIAO", ids),
    COD_SETOR = pegar_valor(agregado, "COD_SETOR", ids),
    COD_DR = pegar_valor(agregado, "COD_DR", ids),
    COD_LOC = pegar_valor(agregado, "COD_LOC", ids),
    EDA000 = pegar_valor(agregado, "EDA000", ids),
    ALA000 = pegar_valor(agregado, "ALA000", ids),
    AFA000 = pegar_valor(agregado, "AFA000", ids),
    variavel = variavel,
    regra = regra,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_agregado <<- bind_rows(falhas_agregado, novas)
}

converter_numero_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}


# ------------------------------------------------------------
# 4. Funções auxiliares de contagem hierárquica
# ------------------------------------------------------------

contar_por_chave <- function(pai_df, filho_df, chave, nome_contagem) {
  
  if (nrow(pai_df) == 0) {
    return(rep(0L, 0))
  }
  
  if (nrow(filho_df) == 0) {
    return(rep(0L, nrow(pai_df)))
  }
  
  if (!(chave %in% names(pai_df)) || !(chave %in% names(filho_df))) {
    return(rep(NA_integer_, nrow(pai_df)))
  }
  
  contagem <- filho_df %>%
    filter(!campo_vazio(.data[[chave]])) %>%
    count(.data[[chave]], name = nome_contagem)
  
  names(contagem)[1] <- chave
  
  temp <- data.frame(
    indice_linha = seq_len(nrow(pai_df)),
    chave_valor = as.character(pai_df[[chave]]),
    stringsAsFactors = FALSE
  )
  
  names(temp)[2] <- chave
  
  temp <- temp %>%
    left_join(contagem, by = chave) %>%
    mutate(
      !!nome_contagem := ifelse(is.na(.data[[nome_contagem]]), 0L, .data[[nome_contagem]])
    ) %>%
    arrange(indice_linha)
  
  return(as.integer(temp[[nome_contagem]]))
}


# ------------------------------------------------------------
# 5. Se a tabela estiver vazia, registrar alerta e encerrar
# ------------------------------------------------------------

if (nrow(agregado) == 0) {
  
  falhas_agregado <- bind_rows(
    falhas_agregado,
    data.frame(
      modulo = "agregado",
      id_registro = "",
      COD_REGIAO = "",
      COD_SETOR = "",
      COD_DR = "",
      COD_LOC = "",
      EDA000 = "",
      ALA000 = "",
      AFA000 = "",
      variavel = "agregado",
      regra = "Tabela vazia",
      detalhe = "A tabela agregado não possui registros na execução atual.",
      gravidade = "Alerta",
      stringsAsFactors = FALSE
    )
  )
  
} else {
  
  # ----------------------------------------------------------
  # 6. Verificação de domínios válidos pelo dicionário
  # ----------------------------------------------------------
  # Aplica domínios do SAR quando lista_dominios estiver disponível.
  # Esta regra identifica categorias inexistentes que o CAPI deveria bloquear.
  
  if (exists("lista_dominios")) {
    
    vars_agregado_com_dominio <- intersect(names(agregado), names(lista_dominios))
    
    # Evita validar variáveis técnicas eventualmente presentes na base.
    vars_agregado_com_dominio <- vars_agregado_com_dominio[!grepl("_NUM$|_SERVIDOR$", vars_agregado_com_dominio)]
    
    for (v in vars_agregado_com_dominio) {
      
      valores_validos <- as.character(lista_dominios[[v]])
      
      ids <- which(
        !campo_vazio(agregado[[v]]) &
          !(trimws(as.character(agregado[[v]])) %in% valores_validos)
      )
      
      adicionar_falha_agregado(
        ids,
        v,
        "Valor fora do domínio",
        paste0("Valor observado em ", v, " não pertence ao domínio definido no dicionário SAR."),
        "Crítica"
      )
    }
  }
  
  # ----------------------------------------------------------
  # 7. Identificadores obrigatórios
  # ----------------------------------------------------------
  
  vars_id_obrigatorias <- c("EDA000", "ALA000", "AFA000", "COD_DR")
  
  for (v in vars_id_obrigatorias) {
    if (v %in% names(agregado)) {
      ids <- which(campo_vazio(agregado[[v]]))
      adicionar_falha_agregado(
        ids,
        v,
        "Identificador obrigatório vazio",
        paste0(v, " está vazio no registro de agregado."),
        "Crítica"
      )
    }
  }
  
  if ("AFA000" %in% names(agregado)) {
    ids <- which(!campo_vazio(agregado$AFA000) & duplicated(agregado$AFA000))
    adicionar_falha_agregado(
      ids,
      "AFA000",
      "Duplicidade de identificador de agregado",
      "AFA000 aparece mais de uma vez na tabela de agregado.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 8. Integridade com alojamento pai
  # ----------------------------------------------------------
  # Todo agregado deve estar associado a um alojamento existente.
  
  if (all(c("ALA000") %in% names(agregado)) && "ALA000" %in% names(alojamento)) {
    ids <- which(
      !campo_vazio(agregado$ALA000) &
        !(as.character(agregado$ALA000) %in% as.character(alojamento$ALA000))
    )
    
    adicionar_falha_agregado(
      ids,
      "ALA000",
      "Agregado sem alojamento pai",
      "ALA000 do agregado não foi encontrado na tabela de alojamento.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 9. Número de pessoas do agregado x linhas em individuo.csv
  # ----------------------------------------------------------
  # A listagem e o questionário individual estão unidos em individuo.csv.
  # Portanto, AFH001 deve ser comparado ao número de linhas de individuo
  # associadas ao AFA000.
  
  qtd_individuos_servidor <- contar_por_chave(
    pai_df = agregado,
    filho_df = individuo,
    chave = "AFA000",
    nome_contagem = "qtd_individuos_servidor"
  )
  
  agregado$QTD_INDIVIDUOS_SERVIDOR <- qtd_individuos_servidor
  
  if ("AFH001" %in% names(agregado)) {
    
    afh001_num <- converter_numero_local(agregado$AFH001)
    
    ids <- which(campo_vazio(agregado$AFH001))
    adicionar_falha_agregado(
      ids,
      "AFH001",
      "Número de pessoas do agregado não preenchido",
      "AFH001 está vazio. O número de pessoas do agregado deveria estar preenchido.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado$AFH001) & !is.na(afh001_num) & afh001_num <= 0)
    adicionar_falha_agregado(
      ids,
      "AFH001",
      "Número de pessoas do agregado inválido",
      "AFH001 deve ser maior que zero.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado$AFH001) & !is.na(afh001_num) & !is.na(qtd_individuos_servidor) & afh001_num != qtd_individuos_servidor)
    adicionar_falha_agregado(
      ids,
      "AFH001",
      "Número de pessoas diferente da listagem de indivíduos",
      "AFH001 deve ser igual ao número de linhas de individuo.csv associadas ao agregado.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 10. Indicador de listagem completa AFI001, se existir
  # ----------------------------------------------------------
  # Como a listagem está mergeada em individuo.csv, AFI001=2 em base final
  # deve ser monitorado como alerta/alta severidade.
  
  if ("AFI001" %in% names(agregado)) {
    ids <- which(!campo_vazio(agregado$AFI001) & !em_codigos(agregado$AFI001, c(1, 2)))
    adicionar_falha_agregado(
      ids,
      "AFI001",
      "Categoria inválida",
      "AFI001 deve assumir apenas as categorias previstas no XML/dicionário.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado$AFI001, 2))
    adicionar_falha_agregado(
      ids,
      "AFI001",
      "Listagem de indivíduos indicada como incompleta",
      "AFI001=2 indica listagem não concluída. Em base transmitida/finalizada, este caso deve ser verificado.",
      "Alta"
    )
  }
  
  # ----------------------------------------------------------
  # 11. Emigração internacional: AFF001 / AFF002 x agregado_emigracao
  # ----------------------------------------------------------
  
  qtd_emigrantes_servidor <- contar_por_chave(
    pai_df = agregado,
    filho_df = agregado_emigracao,
    chave = "AFA000",
    nome_contagem = "qtd_emigrantes_servidor"
  )
  
  agregado$QTD_EMIGRANTES_SERVIDOR <- qtd_emigrantes_servidor
  
  if ("AFF001" %in% names(agregado)) {
    
    ids <- which(campo_vazio(agregado$AFF001))
    adicionar_falha_agregado(
      ids,
      "AFF001",
      "Informação sobre emigração não preenchida",
      "AFF001 está vazio. O agregado deveria informar se houve emigrantes internacionais.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado$AFF001) & !em_codigos(agregado$AFF001, c(1, 2)))
    adicionar_falha_agregado(
      ids,
      "AFF001",
      "Categoria inválida",
      "AFF001 deve assumir apenas 1=Sim ou 2=Não.",
      "Crítica"
    )
  }
  
  if (all(c("AFF001", "AFF002") %in% names(agregado))) {
    
    aff002_num <- converter_numero_local(agregado$AFF002)
    
    ids <- which(igual_codigo(agregado$AFF001, 1) & campo_vazio(agregado$AFF002))
    adicionar_falha_agregado(
      ids,
      "AFF002",
      "Número de emigrantes não preenchido",
      "AFF001=1 exige preenchimento de AFF002.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado$AFF001, 1) & !campo_vazio(agregado$AFF002) & !is.na(aff002_num) & aff002_num <= 0)
    adicionar_falha_agregado(
      ids,
      "AFF002",
      "Número de emigrantes inválido",
      "AFF001=1 exige AFF002 maior que zero.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado$AFF001, 2) & !campo_vazio(agregado$AFF002))
    adicionar_falha_agregado(
      ids,
      "AFF002",
      "Número de emigrantes preenchido indevidamente",
      "AFF001=2 indica que não houve emigrantes; AFF002 deveria estar vazio.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado$AFF001, 1) & !campo_vazio(agregado$AFF002) & !is.na(aff002_num) & !is.na(qtd_emigrantes_servidor) & aff002_num != qtd_emigrantes_servidor)
    adicionar_falha_agregado(
      ids,
      "AFF002/agregado_emigracao",
      "Número declarado de emigrantes diferente dos registros detalhados",
      "AFF002 deve ser igual ao número de registros em agregado_emigracao associados ao agregado.",
      "Crítica"
    )
  }
  
  if ("AFF001" %in% names(agregado)) {
    ids <- which(igual_codigo(agregado$AFF001, 2) & !is.na(qtd_emigrantes_servidor) & qtd_emigrantes_servidor > 0)
    adicionar_falha_agregado(
      ids,
      "AFF001/agregado_emigracao",
      "Registros de emigração criados apesar de AFF001=Não",
      "AFF001=2 indica ausência de emigrantes, mas há registros em agregado_emigracao associados ao agregado.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 12. Mortalidade: AFG001 / AFG002 x agregado_mortalidade
  # ----------------------------------------------------------
  
  qtd_mortalidade_servidor <- contar_por_chave(
    pai_df = agregado,
    filho_df = agregado_mortalidade,
    chave = "AFA000",
    nome_contagem = "qtd_mortalidade_servidor"
  )
  
  agregado$QTD_MORTALIDADE_SERVIDOR <- qtd_mortalidade_servidor
  
  if ("AFG001" %in% names(agregado)) {
    
    ids <- which(campo_vazio(agregado$AFG001))
    adicionar_falha_agregado(
      ids,
      "AFG001",
      "Informação sobre mortalidade não preenchida",
      "AFG001 está vazio. O agregado deveria informar se houve óbitos no período de referência.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado$AFG001) & !em_codigos(agregado$AFG001, c(1, 2)))
    adicionar_falha_agregado(
      ids,
      "AFG001",
      "Categoria inválida",
      "AFG001 deve assumir apenas 1=Sim ou 2=Não.",
      "Crítica"
    )
  }
  
  if (all(c("AFG001", "AFG002") %in% names(agregado))) {
    
    afg002_num <- converter_numero_local(agregado$AFG002)
    
    ids <- which(igual_codigo(agregado$AFG001, 1) & campo_vazio(agregado$AFG002))
    adicionar_falha_agregado(
      ids,
      "AFG002",
      "Número de óbitos não preenchido",
      "AFG001=1 exige preenchimento de AFG002.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado$AFG001, 1) & !campo_vazio(agregado$AFG002) & !is.na(afg002_num) & afg002_num <= 0)
    adicionar_falha_agregado(
      ids,
      "AFG002",
      "Número de óbitos inválido",
      "AFG001=1 exige AFG002 maior que zero.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado$AFG001, 2) & !campo_vazio(agregado$AFG002))
    adicionar_falha_agregado(
      ids,
      "AFG002",
      "Número de óbitos preenchido indevidamente",
      "AFG001=2 indica que não houve óbitos; AFG002 deveria estar vazio.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado$AFG001, 1) & !campo_vazio(agregado$AFG002) & !is.na(afg002_num) & !is.na(qtd_mortalidade_servidor) & afg002_num != qtd_mortalidade_servidor)
    adicionar_falha_agregado(
      ids,
      "AFG002/agregado_mortalidade",
      "Número declarado de óbitos diferente dos registros detalhados",
      "AFG002 deve ser igual ao número de registros em agregado_mortalidade associados ao agregado.",
      "Crítica"
    )
  }
  
  if ("AFG001" %in% names(agregado)) {
    ids <- which(igual_codigo(agregado$AFG001, 2) & !is.na(qtd_mortalidade_servidor) & qtd_mortalidade_servidor > 0)
    adicionar_falha_agregado(
      ids,
      "AFG001/agregado_mortalidade",
      "Registros de mortalidade criados apesar de AFG001=Não",
      "AFG001=2 indica ausência de óbitos, mas há registros em agregado_mortalidade associados ao agregado.",
      "Crítica"
    )
  }
  
  # Atualizar objeto na lista de bases com contagens auxiliares.
  bases$agregado <- agregado
}


# ------------------------------------------------------------
# 13. Resumo das falhas do agregado
# ------------------------------------------------------------


# ------------------------------------------------------------
# Padronizar falhas com dicionário de regras de validação
# ------------------------------------------------------------
# A partir deste ponto, cada falha recebe um identificador único de regra
# e a coluna regra passa a exibir: CODIGO - descrição da regra.
# A coluna variavel passa a exibir: VARIAVEL (descrição da variável),
# quando a descrição existir no dicionário SAR.

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_agregado <- padronizar_falhas_com_dicionario_regras(
    falhas_agregado,
    "agregado",
    "12_validar_agregado.R"
  )
}
resumo_falhas_agregado <- falhas_agregado %>%
  group_by(variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), variavel)

if (nrow(resumo_falhas_agregado) == 0) {
  resumo_falhas_agregado <- data.frame(
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

falhas_por_gravidade <- falhas_agregado %>%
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
# 14. Salvar resultados em CSV
# ------------------------------------------------------------

arquivo_falhas_agregado <- file.path(
  pasta_falhas,
  paste0("falhas_agregado.csv")
)

arquivo_resumo_agregado <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_agregado.csv")
)

arquivo_html_agregado <- file.path(
  pasta_relatorios,
  paste0("relatorio_falhas_agregado.html")
)

write_csv2(falhas_agregado, arquivo_falhas_agregado)
write_csv2(resumo_falhas_agregado, arquivo_resumo_agregado)

# Atualizar e persistir a base de validação do módulo.
# Esta rotina usa a base de validação carregada do RDS, preserva as variáveis
# derivadas criadas pelo script 05 e grava somente:
# output_validacao_rgph4/bases_validacao/agregado_validacao.rds
agregado_validacao <- atualizar_base_com_falhas_modulo_local(agregado, falhas_agregado)
agregado <- agregado_validacao
bases[["agregado"]] <- agregado
gravar_base_validacao_modulo_local(agregado, "agregado")


# ------------------------------------------------------------
# 15. Gerar relatório HTML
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
falhas_agregado_html <- head(falhas_agregado, limite_linhas_html)

total_registros_agregado <- nrow(agregado)
total_falhas_agregado <- nrow(falhas_agregado)
total_tipos_falha <- nrow(resumo_falhas_agregado)
total_falhas_criticas <- sum(falhas_agregado$gravidade == "Crítica", na.rm = TRUE)

total_individuos_listados <- ifelse(nrow(agregado) > 0 && "QTD_INDIVIDUOS_SERVIDOR" %in% names(agregado), sum(agregado$QTD_INDIVIDUOS_SERVIDOR, na.rm = TRUE), NA)
total_emigrantes_detalhados <- ifelse(nrow(agregado) > 0 && "QTD_EMIGRANTES_SERVIDOR" %in% names(agregado), sum(agregado$QTD_EMIGRANTES_SERVIDOR, na.rm = TRUE), NA)
total_obitos_detalhados <- ifelse(nrow(agregado) > 0 && "QTD_MORTALIDADE_SERVIDOR" %in% names(agregado), sum(agregado$QTD_MORTALIDADE_SERVIDOR, na.rm = TRUE), NA)

html_agregado <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Falhas - Agregado Familiar</title>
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

<h1>Relatório de Falhas - Módulo Agregado Familiar</h1>
<p class='subtitulo'>Validação diária RGPH4 | Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_registros_agregado, "</div><div class='rotulo'>Agregados analisados</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_agregado, "</div><div class='rotulo'>Falhas encontradas</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_criticas, "</div><div class='rotulo'>Falhas críticas</div></div>
  <div class='card alerta'><div class='numero'>", total_tipos_falha, "</div><div class='rotulo'>Tipos de falha</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_individuos_listados), "</div><div class='rotulo'>Indivíduos listados</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_emigrantes_detalhados), "</div><div class='rotulo'>Emigrantes detalhados</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_obitos_detalhados), "</div><div class='rotulo'>Óbitos detalhados</div></div>
</div>

<div class='nota'>
Este relatório verifica regras do módulo agregado familiar, incluindo identificadores, integridade com alojamento, número de pessoas listadas, emigração internacional e mortalidade. A listagem de indivíduos está mergeada em individuo.csv.
</div>

<h2>Resumo por gravidade</h2>
<table>
  <tr><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(falhas_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha por gravidade."), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Variável</th><th>Regra</th><th>Detalhe</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_agregado, c("variavel", "regra", "detalhe", "gravidade", "ocorrencias"), "Nenhuma falha encontrada para este módulo."), "
</table>

<h2>Falhas detalhadas</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_linhas_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>ID</th>
    <th>Região</th>
    <th>Setor</th>
    <th>DR</th>
    <th>Edifício</th>
    <th>Alojamento</th>
    <th>Agregado</th>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    falhas_agregado_html,
    c("id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "EDA000", "ALA000", "AFA000", "variavel", "regra", "detalhe", "gravidade"),
    "Nenhuma falha detalhada encontrada."
  ), "
</table>

<p class='rodape'>
CSV detalhado: ", escapar_html(arquivo_falhas_agregado), "<br>
CSV resumo: ", escapar_html(arquivo_resumo_agregado), "<br>
HTML: ", escapar_html(arquivo_html_agregado), "
</p>

</body>
</html>"
)

writeLines(html_agregado, arquivo_html_agregado, useBytes = TRUE)


# ------------------------------------------------------------
# 16. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Validação do módulo Agregado concluída\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Total de falhas registradas:", nrow(falhas_agregado), "\n")
  cat("Falhas detalhadas:", arquivo_falhas_agregado, "\n")
  cat("Resumo CSV:", arquivo_resumo_agregado, "\n")
  cat("Relatório HTML:", arquivo_html_agregado, "\n")
  cat("============================================================\n")
}
