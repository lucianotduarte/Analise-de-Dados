# ============================================================
# 11_validar_alojamento.R
# RGPH4 - Validação diária do módulo Alojamento
# ============================================================
# Este script valida regras estruturais, domínios e saltos do
# questionário de alojamento.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#   03_ler_dados_brutos.R
#   04_auditar_estrutura_tabelas.R
#   05_preparar_bases_derivadas.R
#   10_validar_edificio.R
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

if (!exists("alojamento")) {
  stop("Objeto 'alojamento' não existe. Execute antes o script 03_ler_dados_brutos.R.")
}

if (!exists("agregado")) {
  agregado <- data.frame()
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


# Carregar base de validação do módulo Alojamento criada pelo script 05, se existir.
alojamento <- carregar_base_validacao_modulo_local("alojamento", alojamento)

if (!exists("bases") || !is.list(bases)) {
  bases <- list()
}

bases[["alojamento"]] <- alojamento


# ------------------------------------------------------------
# 3. Criar base de falhas do módulo Alojamento
# ------------------------------------------------------------

falhas_alojamento <- data.frame(
  modulo = character(),
  id_registro = character(),
  COD_REGIAO = character(),
  COD_SETOR = character(),
  COD_DR = character(),
  COD_LOC = character(),
  EDA000 = character(),
  ALA000 = character(),
  ALAQRCODE = character(),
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

adicionar_falha_alojamento <- function(ids, variavel, regra, detalhe, gravidade = "Alta") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) {
    return(NULL)
  }
  
  novas <- data.frame(
    modulo = "alojamento",
    id_registro = as.character(ids),
    COD_REGIAO = pegar_valor(alojamento, "COD_REGIAO", ids),
    COD_SETOR = pegar_valor(alojamento, "COD_SETOR", ids),
    COD_DR = pegar_valor(alojamento, "COD_DR", ids),
    COD_LOC = pegar_valor(alojamento, "COD_LOC", ids),
    EDA000 = pegar_valor(alojamento, "EDA000", ids),
    ALA000 = pegar_valor(alojamento, "ALA000", ids),
    ALAQRCODE = pegar_valor(alojamento, "ALAQRCODE", ids),
    variavel = variavel,
    regra = regra,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_alojamento <<- bind_rows(falhas_alojamento, novas)
}


# ------------------------------------------------------------
# 4. Função auxiliar para contar agregados por alojamento
# ------------------------------------------------------------

contar_agregados_por_alojamento <- function(alojamento_df, agregado_df) {
  
  if (nrow(alojamento_df) == 0 || nrow(agregado_df) == 0) {
    return(rep(0L, nrow(alojamento_df)))
  }
  
  if (!("ALA000" %in% names(alojamento_df)) || !("ALA000" %in% names(agregado_df))) {
    return(rep(NA_integer_, nrow(alojamento_df)))
  }
  
  contagem <- agregado_df %>%
    filter(!campo_vazio(ALA000)) %>%
    count(ALA000, name = "qtd_agregados_servidor")
  
  temp <- data.frame(
    indice_linha = seq_len(nrow(alojamento_df)),
    ALA000 = as.character(alojamento_df$ALA000),
    stringsAsFactors = FALSE
  ) %>%
    left_join(contagem, by = "ALA000") %>%
    mutate(qtd_agregados_servidor = ifelse(is.na(qtd_agregados_servidor), 0L, qtd_agregados_servidor)) %>%
    arrange(indice_linha)
  
  return(as.integer(temp$qtd_agregados_servidor))
}


# ------------------------------------------------------------
# 5. Se a tabela estiver vazia, registrar alerta e encerrar
# ------------------------------------------------------------

if (nrow(alojamento) == 0) {
  
  falhas_alojamento <- bind_rows(
    falhas_alojamento,
    data.frame(
      modulo = "alojamento",
      id_registro = "",
      COD_REGIAO = "",
      COD_SETOR = "",
      COD_DR = "",
      COD_LOC = "",
      EDA000 = "",
      ALA000 = "",
      ALAQRCODE = "",
      variavel = "alojamento",
      regra = "Tabela vazia",
      detalhe = "A tabela alojamento não possui registros na execução atual.",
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
  
  vars_dominios_alojamento <- c(
    "ALA001", "ALA002", "ALA003", "ALA004", "ALA005", "ALA006",
    "ALB002", "ALB003", "ALB004", "ALB005", "ALB008", "ALB009", "ALB010", "ALB012"
  )
  
  if (exists("lista_dominios")) {
    
    for (v in vars_dominios_alojamento) {
      
      if (v %in% names(alojamento) && v %in% names(lista_dominios)) {
        
        valores_validos <- as.character(lista_dominios[[v]])
        
        ids <- which(
          !campo_vazio(alojamento[[v]]) &
            !(trimws(as.character(alojamento[[v]])) %in% valores_validos)
        )
        
        adicionar_falha_alojamento(
          ids,
          v,
          "Valor fora do domínio",
          paste0("Valor observado em ", v, " não pertence ao domínio definido no dicionário SAR."),
          "Crítica"
        )
      }
    }
  }
  
  # ----------------------------------------------------------
  # 7. Identificadores e QR Code
  # ----------------------------------------------------------
  
  vars_id_obrigatorias <- c("EDA000", "ALA000", "COD_DR")
  
  for (v in vars_id_obrigatorias) {
    if (v %in% names(alojamento)) {
      ids <- which(campo_vazio(alojamento[[v]]))
      adicionar_falha_alojamento(
        ids,
        v,
        "Identificador obrigatório vazio",
        paste0(v, " está vazio no registro de alojamento."),
        "Crítica"
      )
    }
  }
  
  # QR Code vazio: a versão do XML pode permitir confirmação, portanto registrar como Alta.
  if ("ALAQRCODE" %in% names(alojamento)) {
    ids <- which(campo_vazio(alojamento$ALAQRCODE))
    adicionar_falha_alojamento(
      ids,
      "ALAQRCODE",
      "QR Code vazio",
      "ALAQRCODE está vazio. O XML permite confirmação, mas este caso deve ser acompanhado operacionalmente.",
      "Alta"
    )
    
    ids <- which(
      !campo_vazio(alojamento$ALAQRCODE) &
        !grepl("^[0-9]{5}-[0-9]{5}-[0-9]{2}$", trimws(as.character(alojamento$ALAQRCODE)))
    )
    adicionar_falha_alojamento(
      ids,
      "ALAQRCODE",
      "Formato de QR Code inválido",
      "ALAQRCODE deve estar no formato 99999-99999-99.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(alojamento$ALAQRCODE) & duplicated(alojamento$ALAQRCODE))
    adicionar_falha_alojamento(
      ids,
      "ALAQRCODE",
      "Duplicidade de QR Code",
      "ALAQRCODE aparece mais de uma vez na tabela de alojamento.",
      "Crítica"
    )
  }
  
  if ("ALA000" %in% names(alojamento)) {
    ids <- which(!campo_vazio(alojamento$ALA000) & duplicated(alojamento$ALA000))
    adicionar_falha_alojamento(
      ids,
      "ALA000",
      "Duplicidade de identificador de alojamento",
      "ALA000 aparece mais de uma vez na tabela de alojamento.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 8. AL-01 - Tipo de unidade ALA001
  # ----------------------------------------------------------
  # ALA001 = 1 Habitação
  # ALA001 = 2 Infraestrutura ordinária
  # ALA001 = 3 Infraestrutura coletiva
  
  if ("ALA001" %in% names(alojamento)) {
    ids <- which(campo_vazio(alojamento$ALA001))
    adicionar_falha_alojamento(
      ids,
      "ALA001",
      "Tipo de unidade não preenchido",
      "ALA001 está vazia. O XML deveria exigir esta informação no AL-01.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(alojamento$ALA001) & !em_codigos(alojamento$ALA001, c(1, 2, 3)))
    adicionar_falha_alojamento(
      ids,
      "ALA001",
      "Categoria inválida",
      "ALA001 deve assumir apenas 1=Habitação, 2=Infraestrutura ordinária ou 3=Infraestrutura coletiva.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 9. Infraestrutura ordinária não deve ter dados de habitação/agregado/coletivo
  # ----------------------------------------------------------
  
  vars_nao_aplica_ala001_2 <- c(
    "ALA002", "ALA003", "ALA004",
    "ALB001", "ALB002", "ALB002A", "ALB003", "ALB003A", "ALB004", "ALB004A",
    "ALB005", "ALB005A", "ALB008", "ALB008A", "ALB009", "ALB010", "ALB010A",
    "ALB012", "ALB012A", "ALC001",
    "ALA005", "ALA006", "ALA007", "ALI001"
  )
  
  if ("ALA001" %in% names(alojamento)) {
    for (v in vars_nao_aplica_ala001_2) {
      if (v %in% names(alojamento)) {
        ids <- which(igual_codigo(alojamento$ALA001, 2) & !campo_vazio(alojamento[[v]]))
        adicionar_falha_alojamento(
          ids,
          v,
          "Variável preenchida para infraestrutura ordinária",
          paste0("ALA001=2 indica infraestrutura ordinária; ", v, " deveria estar vazia."),
          "Crítica"
        )
      }
    }
  }
  
  # ----------------------------------------------------------
  # 10. Alojamento familiar: ALA001 = 1
  # ----------------------------------------------------------
  # Fluxo esperado:
  # ALA001=1 -> ALA002 -> ALA003 -> ALA004 -> características -> ALC001
  
  if (all(c("ALA001", "ALA002") %in% names(alojamento))) {
    ids <- which(igual_codigo(alojamento$ALA001, 1) & campo_vazio(alojamento$ALA002))
    adicionar_falha_alojamento(
      ids,
      "ALA002",
      "Tipo de construção não preenchido",
      "ALA001=1 indica habitação; ALA002 deveria estar preenchida.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(alojamento$ALA001, 1) & !campo_vazio(alojamento$ALA002) & !em_codigos(alojamento$ALA002, c(1, 2)))
    adicionar_falha_alojamento(
      ids,
      "ALA002",
      "Categoria inválida",
      "ALA002 deve assumir apenas 1=Construção definitiva ou 2=Construção precária.",
      "Crítica"
    )
  }
  
  if (all(c("ALA001", "ALA003") %in% names(alojamento))) {
    ids <- which(igual_codigo(alojamento$ALA001, 1) & campo_vazio(alojamento$ALA003))
    adicionar_falha_alojamento(
      ids,
      "ALA003",
      "Condição de ocupação não preenchida",
      "ALA001=1 indica habitação; ALA003 deveria estar preenchida.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(alojamento$ALA001, 1) & !campo_vazio(alojamento$ALA003) & !em_codigos(alojamento$ALA003, c(1, 2)))
    adicionar_falha_alojamento(
      ids,
      "ALA003",
      "Categoria inválida",
      "ALA003 deve assumir apenas 1=Ocupado ou 2=Não ocupado.",
      "Crítica"
    )
  }
  
  if (all(c("ALA001", "ALA003", "ALA004") %in% names(alojamento))) {
    ids <- which(igual_codigo(alojamento$ALA001, 1) & igual_codigo(alojamento$ALA003, 1) & campo_vazio(alojamento$ALA004))
    adicionar_falha_alojamento(
      ids,
      "ALA004",
      "Consentimento não preenchido",
      "ALA001=1 e ALA003=1 indicam habitação ocupada; ALA004 deveria estar preenchida.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(alojamento$ALA001, 1) & !campo_vazio(alojamento$ALA004) & !em_codigos(alojamento$ALA004, c(1, 2, 3)))
    adicionar_falha_alojamento(
      ids,
      "ALA004",
      "Categoria inválida",
      "ALA004 deve assumir apenas 1=Aceitar, 2=Ausente ou 3=Recusa.",
      "Crítica"
    )
  }
  
  # Se habitação não ocupada ou ausente/recusa, não deve haver características/agregados.
  vars_pos_consentimento <- c(
    "ALB001", "ALB002", "ALB002A", "ALB003", "ALB003A", "ALB004", "ALB004A",
    "ALB005", "ALB005A", "ALB008", "ALB008A", "ALB009", "ALB010", "ALB010A",
    "ALB012", "ALB012A", "ALC001"
  )
  
  if (all(c("ALA001", "ALA003") %in% names(alojamento))) {
    for (v in vars_pos_consentimento) {
      if (v %in% names(alojamento)) {
        ids <- which(igual_codigo(alojamento$ALA001, 1) & igual_codigo(alojamento$ALA003, 2) & !campo_vazio(alojamento[[v]]))
        adicionar_falha_alojamento(
          ids,
          v,
          "Variável preenchida para habitação não ocupada",
          paste0("ALA001=1 e ALA003=2 indicam habitação não ocupada; ", v, " deveria estar vazia."),
          "Crítica"
        )
      }
    }
  }
  
  if (all(c("ALA001", "ALA004") %in% names(alojamento))) {
    for (v in vars_pos_consentimento) {
      if (v %in% names(alojamento)) {
        ids <- which(igual_codigo(alojamento$ALA001, 1) & em_codigos(alojamento$ALA004, c(2, 3)) & !campo_vazio(alojamento[[v]]))
        adicionar_falha_alojamento(
          ids,
          v,
          "Variável preenchida com ausente ou recusa",
          paste0("ALA004=2 ou 3 indica ausente/recusa; ", v, " deveria estar vazia."),
          "Crítica"
        )
      }
    }
  }
  
  # ----------------------------------------------------------
  # 11. Características físicas obrigatórias quando há habitação ocupada e aceita
  # ----------------------------------------------------------
  
  universo_habitacao_aceita <- rep(FALSE, nrow(alojamento))
  
  if (all(c("ALA001", "ALA003", "ALA004") %in% names(alojamento))) {
    universo_habitacao_aceita <- igual_codigo(alojamento$ALA001, 1) &
      igual_codigo(alojamento$ALA003, 1) &
      igual_codigo(alojamento$ALA004, 1)
  }
  
  vars_obrigatorias_habitacao_aceita <- c(
    "ALB001", "ALB002", "ALB003", "ALB004", "ALB005", "ALB008", "ALB010", "ALB012", "ALC001"
  )
  
  for (v in vars_obrigatorias_habitacao_aceita) {
    if (v %in% names(alojamento)) {
      ids <- which(universo_habitacao_aceita & campo_vazio(alojamento[[v]]))
      adicionar_falha_alojamento(
        ids,
        v,
        "Variável obrigatória vazia para habitação ocupada e aceite",
        paste0("ALA001=1, ALA003=1 e ALA004=1 exigem preenchimento de ", v, "."),
        "Crítica"
      )
    }
  }
  
  if (all(c("ALB001") %in% names(alojamento))) {
    ids <- which(universo_habitacao_aceita & !campo_vazio(alojamento$ALB001) & suppressWarnings(as.numeric(gsub(",", ".", alojamento$ALB001))) <= 0)
    adicionar_falha_alojamento(
      ids,
      "ALB001",
      "Número de divisões inválido",
      "ALB001 deve ser maior que zero para habitação ocupada e aceite.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 12. Campos 'Outro' exigem especificação
  # ----------------------------------------------------------
  
  regras_outro <- data.frame(
    variavel = c("ALB002", "ALB003", "ALB004", "ALB005", "ALB008", "ALB010", "ALB012"),
    codigo_outro = c("5", "8", "14", "8", "96", "8", "96"),
    variavel_texto = c("ALB002A", "ALB003A", "ALB004A", "ALB005A", "ALB008A", "ALB010A", "ALB012A"),
    stringsAsFactors = FALSE
  )
  
  for (i in seq_len(nrow(regras_outro))) {
    v <- regras_outro$variavel[i]
    cod <- regras_outro$codigo_outro[i]
    vt <- regras_outro$variavel_texto[i]
    
    if (all(c(v, vt) %in% names(alojamento))) {
      ids <- which(igual_codigo(alojamento[[v]], cod) & campo_vazio(alojamento[[vt]]))
      adicionar_falha_alojamento(
        ids,
        vt,
        "Categoria Outro sem especificação",
        paste0(v, "=", cod, " exige preenchimento de ", vt, "."),
        "Crítica"
      )
      
      ids <- which(!igual_codigo(alojamento[[v]], cod) & !campo_vazio(alojamento[[vt]]))
      adicionar_falha_alojamento(
        ids,
        vt,
        "Especificação de Outro preenchida indevidamente",
        paste0(vt, " está preenchida, mas ", v, " não indica categoria Outro."),
        "Média"
      )
    }
  }
  
  # ----------------------------------------------------------
  # 13. Instalação sanitária: ALB008 x ALB009
  # ----------------------------------------------------------
  # Se ALB008 = 10, ALB009 deve estar vazia.
  # Se ALB008 != 10 em habitação ocupada e aceite, ALB009 deve estar preenchida.
  
  if (all(c("ALB008", "ALB009") %in% names(alojamento))) {
    ids <- which(igual_codigo(alojamento$ALB008, 10) & !campo_vazio(alojamento$ALB009))
    adicionar_falha_alojamento(
      ids,
      "ALB009",
      "Uso de instalação sanitária preenchido indevidamente",
      "ALB008=10 salta ALB009; ALB009 deveria estar vazia.",
      "Crítica"
    )
    
    ids <- which(universo_habitacao_aceita & !igual_codigo(alojamento$ALB008, 10) & !campo_vazio(alojamento$ALB008) & campo_vazio(alojamento$ALB009))
    adicionar_falha_alojamento(
      ids,
      "ALB009",
      "Uso de instalação sanitária não preenchido",
      "Para habitação ocupada e aceite com ALB008 diferente de 10, ALB009 deveria estar preenchida.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 14. Número de agregados familiares ALC001
  # ----------------------------------------------------------
  # ALC001 define quantos agregados familiares devem existir dentro do alojamento.
  
  qtd_agregados_servidor <- contar_agregados_por_alojamento(alojamento, agregado)
  alojamento$QTD_AGREGADOS_SERVIDOR <- qtd_agregados_servidor
  
  if ("ALC001" %in% names(alojamento)) {
    alc001_num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(alojamento$ALC001))))
    
    ids <- which(universo_habitacao_aceita & !campo_vazio(alojamento$ALC001) & alc001_num <= 0)
    adicionar_falha_alojamento(
      ids,
      "ALC001",
      "Número de agregados inválido",
      "ALC001 deve ser maior que zero para habitação ocupada e aceite.",
      "Crítica"
    )
    
    ids <- which(universo_habitacao_aceita & !campo_vazio(alojamento$ALC001) & !is.na(qtd_agregados_servidor) & alc001_num != qtd_agregados_servidor)
    adicionar_falha_alojamento(
      ids,
      "ALC001",
      "Número declarado de agregados diferente dos agregados criados",
      "ALC001 deve ser igual ao número de registros da tabela agregado associados ao alojamento.",
      "Crítica"
    )
    
    ids <- which(!universo_habitacao_aceita & !is.na(qtd_agregados_servidor) & qtd_agregados_servidor > 0)
    adicionar_falha_alojamento(
      ids,
      "ALC001/agregado",
      "Agregado criado fora do universo de habitação aceita",
      "Há agregado associado a alojamento que não está no fluxo ALA001=1, ALA003=1 e ALA004=1.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 15. Alojamento coletivo: ALA001 = 3
  # ----------------------------------------------------------
  
  if (all(c("ALA001", "ALA005") %in% names(alojamento))) {
    ids <- which(igual_codigo(alojamento$ALA001, 3) & campo_vazio(alojamento$ALA005))
    adicionar_falha_alojamento(
      ids,
      "ALA005",
      "Condição de ocupação do coletivo não preenchida",
      "ALA001=3 indica infraestrutura coletiva; ALA005 deveria estar preenchida.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(alojamento$ALA001, 3) & !campo_vazio(alojamento$ALA005) & !em_codigos(alojamento$ALA005, c(1, 2)))
    adicionar_falha_alojamento(
      ids,
      "ALA005",
      "Categoria inválida",
      "ALA005 deve assumir apenas 1=Ocupado ou 2=Não ocupado.",
      "Crítica"
    )
  }
  
  # Se ALA001=3 e ALA005=2, as variáveis seguintes do coletivo devem estar vazias.
  vars_pos_coletivo_ocupado <- c("ALA006", "ALA007", "ALI001")
  
  if (all(c("ALA001", "ALA005") %in% names(alojamento))) {
    for (v in vars_pos_coletivo_ocupado) {
      if (v %in% names(alojamento)) {
        ids <- which(igual_codigo(alojamento$ALA001, 3) & igual_codigo(alojamento$ALA005, 2) & !campo_vazio(alojamento[[v]]))
        adicionar_falha_alojamento(
          ids,
          v,
          "Variável preenchida para coletivo não ocupado",
          paste0("ALA001=3 e ALA005=2 indicam coletivo não ocupado; ", v, " deveria estar vazia."),
          "Crítica"
        )
      }
    }
  }
  
  if (all(c("ALA001", "ALA005", "ALA006") %in% names(alojamento))) {
    ids <- which(igual_codigo(alojamento$ALA001, 3) & igual_codigo(alojamento$ALA005, 1) & campo_vazio(alojamento$ALA006))
    adicionar_falha_alojamento(
      ids,
      "ALA006",
      "Tipo do alojamento coletivo não preenchido",
      "ALA001=3 e ALA005=1 exigem preenchimento de ALA006.",
      "Crítica"
    )
  }
  
  if (all(c("ALA001", "ALA005", "ALA007") %in% names(alojamento))) {
    ids <- which(igual_codigo(alojamento$ALA001, 3) & igual_codigo(alojamento$ALA005, 1) & campo_vazio(alojamento$ALA007))
    adicionar_falha_alojamento(
      ids,
      "ALA007",
      "Nome do alojamento coletivo não preenchido",
      "ALA001=3 e ALA005=1 exigem preenchimento de ALA007.",
      "Crítica"
    )
  }
  
  if (all(c("ALA001", "ALA005", "ALI001") %in% names(alojamento))) {
    ali001_num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(alojamento$ALI001))))
    
    ids <- which(igual_codigo(alojamento$ALA001, 3) & igual_codigo(alojamento$ALA005, 1) & campo_vazio(alojamento$ALI001))
    adicionar_falha_alojamento(
      ids,
      "ALI001",
      "Total de pessoas no coletivo não preenchido",
      "ALA001=3 e ALA005=1 exigem preenchimento de ALI001.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(alojamento$ALA001, 3) & igual_codigo(alojamento$ALA005, 1) & !campo_vazio(alojamento$ALI001) & ali001_num <= 0)
    adicionar_falha_alojamento(
      ids,
      "ALI001",
      "Total de pessoas no coletivo inválido",
      "ALI001 deve ser maior que zero quando o alojamento coletivo está ocupado.",
      "Crítica"
    )
  }
  
  # Para habitação familiar, variáveis de coletivo devem estar vazias.
  if ("ALA001" %in% names(alojamento)) {
    for (v in c("ALA005", "ALA006", "ALA007", "ALI001")) {
      if (v %in% names(alojamento)) {
        ids <- which(igual_codigo(alojamento$ALA001, 1) & !campo_vazio(alojamento[[v]]))
        adicionar_falha_alojamento(
          ids,
          v,
          "Variável de coletivo preenchida em habitação familiar",
          paste0("ALA001=1 indica habitação familiar; ", v, " deveria estar vazia."),
          "Crítica"
        )
      }
    }
  }
  
  # Atualizar objeto na lista de bases com a contagem auxiliar.
  bases$alojamento <- alojamento
}


# ------------------------------------------------------------
# 16. Resumo das falhas do alojamento
# ------------------------------------------------------------


# ------------------------------------------------------------
# Padronizar falhas com dicionário de regras de validação
# ------------------------------------------------------------
# A partir deste ponto, cada falha recebe um identificador único de regra
# e a coluna regra passa a exibir: CODIGO - descrição da regra.
# A coluna variavel passa a exibir: VARIAVEL (descrição da variável),
# quando a descrição existir no dicionário SAR.

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_alojamento <- padronizar_falhas_com_dicionario_regras(
    falhas_alojamento,
    "alojamento",
    "11_validar_alojamento.R"
  )
}
resumo_falhas_alojamento <- falhas_alojamento %>%
  group_by(variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), variavel)

if (nrow(resumo_falhas_alojamento) == 0) {
  resumo_falhas_alojamento <- data.frame(
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

falhas_por_gravidade <- falhas_alojamento %>%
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

arquivo_falhas_alojamento <- file.path(
  pasta_falhas,
  paste0("falhas_alojamento.csv")
)

arquivo_resumo_alojamento <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_alojamento.csv")
)

arquivo_html_alojamento <- file.path(
  pasta_relatorios,
  paste0("relatorio_falhas_alojamento.html")
)

write_csv2(falhas_alojamento, arquivo_falhas_alojamento)
write_csv2(resumo_falhas_alojamento, arquivo_resumo_alojamento)

# Atualizar e persistir a base de validação do módulo.
# Esta rotina usa a base de validação carregada do RDS, preserva as variáveis
# derivadas criadas pelo script 05 e grava somente:
# output_validacao_rgph4/bases_validacao/alojamento_validacao.rds
alojamento_validacao <- atualizar_base_com_falhas_modulo_local(alojamento, falhas_alojamento)
alojamento <- alojamento_validacao
bases[["alojamento"]] <- alojamento
gravar_base_validacao_modulo_local(alojamento, "alojamento")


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
falhas_alojamento_html <- head(falhas_alojamento, limite_linhas_html)

total_registros_alojamento <- nrow(alojamento)
total_falhas_alojamento <- nrow(falhas_alojamento)
total_tipos_falha <- nrow(resumo_falhas_alojamento)
total_falhas_criticas <- sum(falhas_alojamento$gravidade == "Crítica", na.rm = TRUE)

total_habitacoes <- ifelse("ALA001" %in% names(alojamento), sum(igual_codigo(alojamento$ALA001, 1), na.rm = TRUE), NA)
total_infra_ord <- ifelse("ALA001" %in% names(alojamento), sum(igual_codigo(alojamento$ALA001, 2), na.rm = TRUE), NA)
total_coletivos <- ifelse("ALA001" %in% names(alojamento), sum(igual_codigo(alojamento$ALA001, 3), na.rm = TRUE), NA)

html_alojamento <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Falhas - Alojamento</title>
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

<h1>Relatório de Falhas - Módulo Alojamento</h1>
<p class='subtitulo'>Validação diária RGPH4 | Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_registros_alojamento, "</div><div class='rotulo'>Registros analisados</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_alojamento, "</div><div class='rotulo'>Falhas encontradas</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_criticas, "</div><div class='rotulo'>Falhas críticas</div></div>
  <div class='card alerta'><div class='numero'>", total_tipos_falha, "</div><div class='rotulo'>Tipos de falha</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_habitacoes), "</div><div class='rotulo'>Habitações familiares</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_infra_ord), "</div><div class='rotulo'>Infraestruturas ordinárias</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_coletivos), "</div><div class='rotulo'>Alojamentos coletivos</div></div>
</div>

<div class='nota'>
Este relatório verifica regras do XML do alojamento, incluindo tipo de unidade, ocupação, consentimento, características físicas, campos “Outro”, instalação sanitária, número de agregados e fluxo de alojamento coletivo.
</div>

<h2>Resumo por gravidade</h2>
<table>
  <tr><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(falhas_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha por gravidade."), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Variável</th><th>Regra</th><th>Detalhe</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_alojamento, c("variavel", "regra", "detalhe", "gravidade", "ocorrencias"), "Nenhuma falha encontrada para este módulo."), "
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
    <th>QR Code</th>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    falhas_alojamento_html,
    c("id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "EDA000", "ALA000", "ALAQRCODE", "variavel", "regra", "detalhe", "gravidade"),
    "Nenhuma falha detalhada encontrada."
  ), "
</table>

<p class='rodape'>
CSV detalhado: ", escapar_html(arquivo_falhas_alojamento), "<br>
CSV resumo: ", escapar_html(arquivo_resumo_alojamento), "<br>
HTML: ", escapar_html(arquivo_html_alojamento), "
</p>

</body>
</html>"
)

writeLines(html_alojamento, arquivo_html_alojamento, useBytes = TRUE)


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
  cat("Validação do módulo Alojamento concluída\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Total de falhas registradas:", nrow(falhas_alojamento), "\n")
  cat("Falhas detalhadas:", arquivo_falhas_alojamento, "\n")
  cat("Resumo CSV:", arquivo_resumo_alojamento, "\n")
  cat("Relatório HTML:", arquivo_html_alojamento, "\n")
  cat("============================================================\n")
}
