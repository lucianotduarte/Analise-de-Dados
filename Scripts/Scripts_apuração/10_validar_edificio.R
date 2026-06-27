# ============================================================
# 10_validar_edificio.R
# RGPH4 - Validação diária do módulo Edifício
# ============================================================
# Este script valida apenas regras estruturais, domínios e saltos
# do questionário de edifício/ponto de coordenada.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#   03_ler_dados_brutos.R
#   04_auditar_estrutura_tabelas.R
#   05_preparar_bases_derivadas.R
#
# Princípio:
# - Não alterar os dados originais.
# - Não transformar vazios em NA.
# - Usar campo_vazio() apenas no momento da regra.
# - Registrar somente falhas que não deveriam passar pelo XML/CAPI.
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

if (!exists("edificio")) {
  stop("Objeto 'edificio' não existe. Execute antes o script 03_ler_dados_brutos.R.")
}

if (!exists("pasta_falhas")) {
  stop("Objeto 'pasta_falhas' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_resumos")) {
  stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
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


# ------------------------------------------------------------
# 2.1 Carregar bases de validação atuais com variáveis derivadas
# ------------------------------------------------------------
# Os scripts de validação devem trabalhar sobre as bases de validação geradas
# pelo script 05, e não sobre as bases brutas. Isso preserva variáveis
# derivadas como IDADE_INDIVIDUO_EM_ANOS_SERVIDOR, DATA_NASCIMENTO_SERVIDOR,
# STATUS_VALIDACAO e MARCA_VALIDACAO.

carregar_base_validacao_atual_local <- function(nome_modulo, objeto_atual) {
  if (!exists("pasta_bases_validacao")) {
    return(objeto_atual)
  }

  arquivo_atual <- file.path(
    pasta_bases_validacao,
    paste0(nome_modulo, "_validacao_atual.rds")
  )

  if (file.exists(arquivo_atual)) {
    base_lida <- tryCatch(readRDS(arquivo_atual), error = function(e) NULL)
    if (!is.null(base_lida) && is.data.frame(base_lida)) {
      return(base_lida)
    }
  }

  objeto_atual
}

atualizar_lista_bases_validacao_local <- function(nome_modulo, base_modulo) {
  if (!exists("pasta_bases_validacao") || is.null(base_modulo) || !is.data.frame(base_modulo)) {
    return(invisible(NULL))
  }

  if (!dir.exists(pasta_bases_validacao)) {
    dir.create(pasta_bases_validacao, recursive = TRUE, showWarnings = FALSE)
  }

  arquivo_bases_atual <- file.path(pasta_bases_validacao, "bases_validacao_atual.rds")
  arquivo_bases_execucao <- file.path(pasta_bases_validacao, paste0("bases_validacao_", id_execucao, ".rds"))

  bases_local <- NULL

  if (file.exists(arquivo_bases_atual)) {
    bases_local <- tryCatch(readRDS(arquivo_bases_atual), error = function(e) NULL)
  }

  if (is.null(bases_local) || !is.list(bases_local)) {
    if (exists("bases") && is.list(bases)) {
      bases_local <- bases
    } else {
      bases_local <- list()
    }
  }

  bases_local[[nome_modulo]] <- base_modulo

  saveRDS(bases_local, arquivo_bases_atual)
  saveRDS(bases_local, arquivo_bases_execucao)

  assign("bases", bases_local, envir = .GlobalEnv)
  assign(nome_modulo, base_modulo, envir = .GlobalEnv)

  invisible(NULL)
}

inicializar_marcas_validacao_local <- function(base_modulo) {
  if (is.null(base_modulo) || !is.data.frame(base_modulo)) return(base_modulo)

  if (!("STATUS_VALIDACAO" %in% names(base_modulo))) base_modulo$STATUS_VALIDACAO <- "VALIDO"
  if (!("MARCA_VALIDACAO" %in% names(base_modulo))) base_modulo$MARCA_VALIDACAO <- ""
  if (!("QTD_FALHAS_VALIDACAO" %in% names(base_modulo))) base_modulo$QTD_FALHAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_CRITICAS_VALIDACAO" %in% names(base_modulo))) base_modulo$QTD_FALHAS_CRITICAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_ALTAS_VALIDACAO" %in% names(base_modulo))) base_modulo$QTD_FALHAS_ALTAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_MEDIAS_VALIDACAO" %in% names(base_modulo))) base_modulo$QTD_FALHAS_MEDIAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_ATENCAO_VALIDACAO" %in% names(base_modulo))) base_modulo$QTD_FALHAS_ATENCAO_VALIDACAO <- 0L
  if (!("GRAVIDADE_MAXIMA_VALIDACAO" %in% names(base_modulo))) base_modulo$GRAVIDADE_MAXIMA_VALIDACAO <- ""

  base_modulo
}

atualizar_base_com_falhas_edificio_local <- function(base_modulo, falhas_modulo) {
  base_modulo <- inicializar_marcas_validacao_local(base_modulo)

  if (is.null(base_modulo) || !is.data.frame(base_modulo) || nrow(base_modulo) == 0) return(base_modulo)
  if (is.null(falhas_modulo) || !is.data.frame(falhas_modulo) || nrow(falhas_modulo) == 0) return(base_modulo)
  if (!("id_registro" %in% names(falhas_modulo))) return(base_modulo)

  ids <- suppressWarnings(as.integer(falhas_modulo$id_registro))
  ok <- !is.na(ids) & ids >= 1 & ids <= nrow(base_modulo)
  if (!any(ok)) return(base_modulo)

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
  if (!("gravidade" %in% names(falhas_ok))) falhas_ok$gravidade <- "Alta"

  ordem_gravidade <- c("Crítica" = 4L, "Alta" = 3L, "Média" = 2L, "Atenção" = 1L, "Alerta" = 1L)

  for (idx in sort(unique(falhas_ok$.id_linha_base))) {
    falhas_idx <- falhas_ok[falhas_ok$.id_linha_base == idx, , drop = FALSE]

    marcas_novas <- unique(trimws(as.character(falhas_idx$.marca_regra)))
    marcas_novas <- marcas_novas[!is.na(marcas_novas) & marcas_novas != ""]

    marcas_atuais <- strsplit(as.character(base_modulo$MARCA_VALIDACAO[idx]), ";", fixed = TRUE)[[1]]
    marcas_atuais <- trimws(marcas_atuais)
    marcas_atuais <- marcas_atuais[!is.na(marcas_atuais) & marcas_atuais != ""]

    marcas_finais <- unique(c(marcas_atuais, marcas_novas))
    base_modulo$MARCA_VALIDACAO[idx] <- paste(marcas_finais, collapse = "; ")

    gravidades <- trimws(as.character(falhas_idx$gravidade))
    gravidades <- gravidades[!is.na(gravidades) & gravidades != ""]

    base_modulo$QTD_FALHAS_VALIDACAO[idx] <- length(marcas_finais)
    base_modulo$QTD_FALHAS_CRITICAS_VALIDACAO[idx] <- sum(gravidades == "Crítica", na.rm = TRUE)
    base_modulo$QTD_FALHAS_ALTAS_VALIDACAO[idx] <- sum(gravidades == "Alta", na.rm = TRUE)
    base_modulo$QTD_FALHAS_MEDIAS_VALIDACAO[idx] <- sum(gravidades == "Média", na.rm = TRUE)
    base_modulo$QTD_FALHAS_ATENCAO_VALIDACAO[idx] <- sum(gravidades %in% c("Atenção", "Alerta"), na.rm = TRUE)

    if (any(gravidades == "Crítica")) {
      base_modulo$STATUS_VALIDACAO[idx] <- "CRITICO"
      base_modulo$GRAVIDADE_MAXIMA_VALIDACAO[idx] <- "Crítica"
    } else if (length(gravidades) > 0 && base_modulo$STATUS_VALIDACAO[idx] != "CRITICO") {
      base_modulo$STATUS_VALIDACAO[idx] <- "COM_FALHA"
      valores_gravidade <- ordem_gravidade[gravidades]
      valores_gravidade[is.na(valores_gravidade)] <- 0L
      base_modulo$GRAVIDADE_MAXIMA_VALIDACAO[idx] <- gravidades[which.max(valores_gravidade)]
    }
  }

  base_modulo
}

gravar_base_validacao_local <- function(base_modulo, nome_modulo) {
  if (is.null(base_modulo) || !is.data.frame(base_modulo)) return(invisible(NULL))

  if (!exists("pasta_bases_validacao")) {
    if (exists("pasta_output")) {
      pasta_bases_validacao <<- file.path(pasta_output, "bases_validacao")
    } else if (exists("pasta_saida")) {
      pasta_bases_validacao <<- file.path(pasta_saida, "bases_validacao")
    } else {
      pasta_bases_validacao <<- file.path(getwd(), "output_validacao_rgph4", "bases_validacao")
    }
  }

  if (!dir.exists(pasta_bases_validacao)) {
    dir.create(pasta_bases_validacao, recursive = TRUE, showWarnings = FALSE)
  }

  base_modulo <- inicializar_marcas_validacao_local(base_modulo)

  arquivo_atual <- file.path(pasta_bases_validacao, paste0(nome_modulo, "_validacao_atual.rds"))
  saveRDS(base_modulo, arquivo_atual)

  if (exists("id_execucao")) {
    arquivo_execucao <- file.path(pasta_bases_validacao, paste0(nome_modulo, "_validacao_", id_execucao, ".rds"))
    saveRDS(base_modulo, arquivo_execucao)
  }

  atualizar_lista_bases_validacao_local(nome_modulo, base_modulo)
  assign(nome_modulo, base_modulo, envir = .GlobalEnv)

  invisible(NULL)
}

edificio <- carregar_base_validacao_atual_local("edificio", edificio)
if (exists("bases") && is.list(bases)) bases$edificio <- edificio

# ------------------------------------------------------------
# 3. Criar base de falhas do módulo Edifício
# ------------------------------------------------------------

falhas_edificio <- data.frame(
  modulo = character(),
  id_registro = character(),
  COD_REGIAO = character(),
  COD_SETOR = character(),
  COD_DR = character(),
  COD_LOC = character(),
  EDA000 = character(),
  COD_ESTRUTURA = character(),
  ED_COD_GEO_FIXO = character(),
  variavel = character(),
  regra = character(),
  detalhe = character(),
  gravidade = character(),
  stringsAsFactors = FALSE
)

# Função para obter valor de uma coluna, se existir.
pegar_valor <- function(df, coluna, ids) {
  if (coluna %in% names(df)) {
    return(as.character(df[[coluna]][ids]))
  } else {
    return(rep("", length(ids)))
  }
}

# Função para registrar falhas do edifício.
adicionar_falha_edificio <- function(ids, variavel, regra, detalhe, gravidade = "Alta") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) {
    return(NULL)
  }
  
  novas <- data.frame(
    modulo = "edificio",
    id_registro = as.character(ids),
    COD_REGIAO = pegar_valor(edificio, "COD_REGIAO", ids),
    COD_SETOR = pegar_valor(edificio, "COD_SETOR", ids),
    COD_DR = pegar_valor(edificio, "COD_DR", ids),
    COD_LOC = pegar_valor(edificio, "COD_LOC", ids),
    EDA000 = pegar_valor(edificio, "EDA000", ids),
    COD_ESTRUTURA = pegar_valor(edificio, "COD_ESTRUTURA", ids),
    ED_COD_GEO_FIXO = pegar_valor(edificio, "ED_COD_GEO_FIXO", ids),
    variavel = variavel,
    regra = regra,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_edificio <<- bind_rows(falhas_edificio, novas)
}

# ------------------------------------------------------------
# 4. Se a tabela estiver vazia, registrar alerta e encerrar
# ------------------------------------------------------------

if (nrow(edificio) == 0) {
  
  falhas_edificio <- bind_rows(
    falhas_edificio,
    data.frame(
      modulo = "edificio",
      id_registro = "",
      COD_REGIAO = "",
      COD_SETOR = "",
      COD_DR = "",
      COD_LOC = "",
      EDA000 = "",
      COD_ESTRUTURA = "",
      ED_COD_GEO_FIXO = "",
      variavel = "edificio",
      regra = "Tabela vazia",
      detalhe = "A tabela edificio não possui registros na execução atual.",
      gravidade = "Alerta",
      stringsAsFactors = FALSE
    )
  )
  
} else {
  
  # ----------------------------------------------------------
  # 5. Verificação de domínios válidos pelo dicionário
  # ----------------------------------------------------------
  # Aplica domínios do SAR quando lista_dominios estiver disponível.
  # Esta regra identifica categorias inexistentes que o CAPI deveria bloquear.
  
  vars_dominios_edificio <- c("EDA002", "EDA001", "EDA003", "EDA004", "EDA005")
  
  if (exists("lista_dominios")) {
    
    for (v in vars_dominios_edificio) {
      
      if (v %in% names(edificio) && v %in% names(lista_dominios)) {
        
        valores_validos <- as.character(lista_dominios[[v]])
        
        ids <- which(
          !campo_vazio(edificio[[v]]) &
            !(trimws(as.character(edificio[[v]])) %in% valores_validos)
        )
        
        adicionar_falha_edificio(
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
  # 6. ED-01 - Localidade
  # ----------------------------------------------------------
  # Regra: EDA002 deve estar preenchida.
  # Se EDA002 = 1, EDA002A deve estar preenchida.
  # Se EDA002 = 2, EDA002B deve estar preenchida.
  
  if ("EDA002" %in% names(edificio)) {
    ids <- which(campo_vazio(edificio$EDA002))
    adicionar_falha_edificio(
      ids,
      "EDA002",
      "Localidade não preenchida",
      "EDA002 está vazia. A localidade deveria ter sido informada no ED-01.",
      "Crítica"
    )
  }
  
  if (all(c("EDA002", "EDA002A") %in% names(edificio))) {
    ids <- which(igual_codigo(edificio$EDA002, 1) & campo_vazio(edificio$EDA002A))
    adicionar_falha_edificio(
      ids,
      "EDA002A",
      "Localidade selecionada não informada",
      "EDA002=1 indica nome da localidade, mas EDA002A está vazia.",
      "Crítica"
    )
  }
  
  if (all(c("EDA002", "EDA002B") %in% names(edificio))) {
    ids <- which(igual_codigo(edificio$EDA002, 2) & campo_vazio(edificio$EDA002B))
    adicionar_falha_edificio(
      ids,
      "EDA002B",
      "Outro nome de localidade não especificado",
      "EDA002=2 indica outro nome de localidade, mas EDA002B está vazia.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 7. ED-02 - Número de edifícios / tipo de ponto
  # ----------------------------------------------------------
  # Regra: EDA001 deve estar preenchida.
  # Valores esperados: 1, 2, 3, 4.
  # EDA001 = 3 ou 4 encerra o fluxo do edifício e não deve ter perguntas posteriores.
  
  if ("EDA001" %in% names(edificio)) {
    ids <- which(campo_vazio(edificio$EDA001))
    adicionar_falha_edificio(
      ids,
      "EDA001",
      "Número de edifícios na estrutura não preenchido",
      "EDA001 está vazia. O XML deveria exigir esta informação no ED-02.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(edificio$EDA001) & !em_codigos(edificio$EDA001, c(1, 2, 3, 4)))
    adicionar_falha_edificio(
      ids,
      "EDA001",
      "Categoria inválida",
      "EDA001 deve assumir apenas as categorias 1, 2, 3 ou 4.",
      "Crítica"
    )
  }
  
  # Se EDA001 = 3 ou 4, ED-03, ED-04 e ED-05 não deveriam estar preenchidos.
  vars_pos_eda001_3_4 <- c("EDA003", "EDA003A", "EDA003B", "EDA004", "EDA004A", "EDA005")
  
  if ("EDA001" %in% names(edificio)) {
    for (v in vars_pos_eda001_3_4) {
      if (v %in% names(edificio)) {
        ids <- which(em_codigos(edificio$EDA001, c(3, 4)) & !campo_vazio(edificio[[v]]))
        adicionar_falha_edificio(
          ids,
          v,
          "Pergunta preenchida fora do fluxo",
          paste0("EDA001=3 ou 4 encerra o fluxo do edifício; ", v, " deveria estar vazia."),
          "Crítica"
        )
      }
    }
  }
  
  # ----------------------------------------------------------
  # 8. ED-03 - Estrutura simples ou múltipla
  # ----------------------------------------------------------
  # Regra:
  # EDA001 = 1 -> EDA003, EDA003A e EDA003B devem estar vazios.
  # EDA001 = 2 -> EDA003 deve estar preenchida.
  # EDA003 = 1 -> EDA003A obrigatória.
  # EDA003 = 2 -> EDA003B obrigatória.
  
  if (all(c("EDA001", "EDA003") %in% names(edificio))) {
    
    ids <- which(igual_codigo(edificio$EDA001, 1) & !campo_vazio(edificio$EDA003))
    adicionar_falha_edificio(
      ids,
      "EDA003",
      "ED-03 preenchida indevidamente",
      "EDA001=1 indica estrutura simples; EDA003 deveria estar vazia.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(edificio$EDA001, 2) & campo_vazio(edificio$EDA003))
    adicionar_falha_edificio(
      ids,
      "EDA003",
      "ED-03 não preenchida",
      "EDA001=2 indica estrutura múltipla; EDA003 deveria estar preenchida.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(edificio$EDA003) & !em_codigos(edificio$EDA003, c(1, 2)))
    adicionar_falha_edificio(
      ids,
      "EDA003",
      "Categoria inválida",
      "EDA003 deve assumir apenas 1=Edifício principal ou 2=Edifício anexo.",
      "Crítica"
    )
  }
  
  if (all(c("EDA001", "EDA003A") %in% names(edificio))) {
    ids <- which(igual_codigo(edificio$EDA001, 1) & !campo_vazio(edificio$EDA003A))
    adicionar_falha_edificio(
      ids,
      "EDA003A",
      "Descrição de estrutura múltipla indevida",
      "EDA001=1 indica estrutura simples; EDA003A deveria estar vazia.",
      "Crítica"
    )
  }
  
  if (all(c("EDA001", "EDA003B") %in% names(edificio))) {
    ids <- which(igual_codigo(edificio$EDA001, 1) & !campo_vazio(edificio$EDA003B))
    adicionar_falha_edificio(
      ids,
      "EDA003B",
      "Descrição de anexo indevida",
      "EDA001=1 indica estrutura simples; EDA003B deveria estar vazia.",
      "Crítica"
    )
  }
  
  if (all(c("EDA003", "EDA003A") %in% names(edificio))) {
    ids <- which(igual_codigo(edificio$EDA003, 1) & campo_vazio(edificio$EDA003A))
    adicionar_falha_edificio(
      ids,
      "EDA003A",
      "Edifício principal sem especificação",
      "EDA003=1 exige preenchimento de EDA003A.",
      "Crítica"
    )
  }
  
  if (all(c("EDA003", "EDA003B") %in% names(edificio))) {
    ids <- which(igual_codigo(edificio$EDA003, 2) & campo_vazio(edificio$EDA003B))
    adicionar_falha_edificio(
      ids,
      "EDA003B",
      "Edifício anexo sem especificação",
      "EDA003=2 exige preenchimento de EDA003B.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 9. ED-04 - Tipo da estrutura
  # ----------------------------------------------------------
  # Regra:
  # Se EDA001 = 1 ou 2, EDA004 deve estar preenchida.
  # Se EDA001 = 1, EDA004 não pode ser 7, pois a opção Concessão
  # fica oculta para estrutura simples.
  # Se EDA004 = 99, EDA004A deve estar preenchida.
  
  if (all(c("EDA001", "EDA004") %in% names(edificio))) {
    
    ids <- which(em_codigos(edificio$EDA001, c(1, 2)) & campo_vazio(edificio$EDA004))
    adicionar_falha_edificio(
      ids,
      "EDA004",
      "Tipo da estrutura não preenchido",
      "EDA001=1 ou 2 exige preenchimento de EDA004 no ED-04.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(edificio$EDA001, 1) & igual_codigo(edificio$EDA004, 7))
    adicionar_falha_edificio(
      ids,
      "EDA004",
      "Categoria incompatível com estrutura simples",
      "EDA001=1 indica estrutura simples; EDA004=7 Concessão não deveria estar disponível.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(edificio$EDA004) & !em_codigos(edificio$EDA004, c(1,2,3,4,5,6,7,8,9,99)))
    adicionar_falha_edificio(
      ids,
      "EDA004",
      "Categoria inválida",
      "EDA004 possui categoria fora do domínio esperado.",
      "Crítica"
    )
  }
  
  if (all(c("EDA004", "EDA004A") %in% names(edificio))) {
    
    ids <- which(igual_codigo(edificio$EDA004, 99) & campo_vazio(edificio$EDA004A))
    adicionar_falha_edificio(
      ids,
      "EDA004A",
      "Outro tipo de estrutura não especificado",
      "EDA004=99 exige preenchimento de EDA004A.",
      "Crítica"
    )
    
    ids <- which(!igual_codigo(edificio$EDA004, 99) & !campo_vazio(edificio$EDA004A))
    adicionar_falha_edificio(
      ids,
      "EDA004A",
      "Especificação de outro preenchida indevidamente",
      "EDA004A está preenchida, mas EDA004 não é 99=Outro.",
      "Média"
    )
  }
  
  # ----------------------------------------------------------
  # 10. ED-05 - Estado de construção
  # ----------------------------------------------------------
  # Regra:
  # Se EDA004 = 8, EDA005 deve estar vazia.
  # Se EDA001 = 1 ou 2 e EDA004 != 8, EDA005 deve estar preenchida.
  # Se EDA001 = 3 ou 4, EDA005 deve estar vazia.
  
  if (all(c("EDA004", "EDA005") %in% names(edificio))) {
    ids <- which(igual_codigo(edificio$EDA004, 8) & !campo_vazio(edificio$EDA005))
    adicionar_falha_edificio(
      ids,
      "EDA005",
      "Estado de construção preenchido indevidamente",
      "EDA004=8 encerra o fluxo antes de ED-05; EDA005 deveria estar vazia.",
      "Crítica"
    )
  }
  
  if (all(c("EDA001", "EDA004", "EDA005") %in% names(edificio))) {
    ids <- which(
      em_codigos(edificio$EDA001, c(1, 2)) &
        !igual_codigo(edificio$EDA004, 8) &
        !campo_vazio(edificio$EDA004) &
        campo_vazio(edificio$EDA005)
    )
    
    adicionar_falha_edificio(
      ids,
      "EDA005",
      "Estado de construção não preenchido",
      "Para EDA001=1 ou 2 e EDA004 diferente de 8, EDA005 deveria estar preenchida.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(edificio$EDA005) & !em_codigos(edificio$EDA005, c(1,2,3)))
    adicionar_falha_edificio(
      ids,
      "EDA005",
      "Categoria inválida",
      "EDA005 deve assumir apenas 1=Concluído, 2=Em construção ou 3=Em ruínas.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 11. Coordenadas e identificação geográfica
  # ----------------------------------------------------------
  # O edifício corresponde a um ponto de coordenada.
  # Por isso, quando as colunas existem, coordenadas vazias são críticas.
  
  vars_coord <- c("EDXPT", "EDYPT")
  
  for (v in vars_coord) {
    if (v %in% names(edificio)) {
      ids <- which(campo_vazio(edificio[[v]]))
      adicionar_falha_edificio(
        ids,
        v,
        "Coordenada ausente",
        paste0(v, " está vazia. Cada edifício deve corresponder a um ponto de coordenada."),
        "Crítica"
      )
    }
  }
  
  # Código da estrutura / identificadores básicos
  vars_id_obrigatorias <- c("EDA000", "COD_ESTRUTURA", "COD_DR")
  
  for (v in vars_id_obrigatorias) {
    if (v %in% names(edificio)) {
      ids <- which(campo_vazio(edificio[[v]]))
      adicionar_falha_edificio(
        ids,
        v,
        "Identificador obrigatório vazio",
        paste0(v, " está vazio no registro de edifício."),
        "Crítica"
      )
    }
  }
  
  # ----------------------------------------------------------
  # 12. Duplicidades de identificadores
  # ----------------------------------------------------------
  # Duplicidade de EDA000 ou COD_ESTRUTURA pode indicar retransmissão
  # duplicada, problema de chave ou falha de processamento.
  
  if ("EDA000" %in% names(edificio)) {
    ids <- which(!campo_vazio(edificio$EDA000) & duplicated(edificio$EDA000))
    adicionar_falha_edificio(
      ids,
      "EDA000",
      "Duplicidade de identificador de edifício",
      "EDA000 aparece mais de uma vez na tabela de edifício.",
      "Crítica"
    )
  }
  
  if ("COD_ESTRUTURA" %in% names(edificio)) {
    ids <- which(!campo_vazio(edificio$COD_ESTRUTURA) & duplicated(edificio$COD_ESTRUTURA))
    adicionar_falha_edificio(
      ids,
      "COD_ESTRUTURA",
      "Duplicidade de código de estrutura",
      "COD_ESTRUTURA aparece mais de uma vez na tabela de edifício.",
      "Crítica"
    )
  }
}

# ------------------------------------------------------------
# 13. Resumo das falhas do edifício
# ------------------------------------------------------------


# ------------------------------------------------------------
# Padronizar falhas com dicionário de regras de validação
# ------------------------------------------------------------
# A partir deste ponto, cada falha recebe um identificador único de regra
# e a coluna regra passa a exibir: CODIGO - descrição da regra.
# A coluna variavel passa a exibir: VARIAVEL (descrição da variável),
# quando a descrição existir no dicionário SAR.

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_edificio <- padronizar_falhas_com_dicionario_regras(
    falhas_edificio,
    "edificio",
    "10_validar_edificio.R"
  )
}
resumo_falhas_edificio <- falhas_edificio %>%
  group_by(variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), variavel)

if (nrow(resumo_falhas_edificio) == 0) {
  resumo_falhas_edificio <- data.frame(
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------
# 14. Salvar resultados em CSV e HTML
# ------------------------------------------------------------
# O CSV continua sendo salvo para uso técnico e consolidação posterior.
# O HTML será usado para acompanhamento visual diário pela equipe.

arquivo_falhas_edificio <- file.path(pasta_falhas, paste0("falhas_edificio.csv"))
arquivo_resumo_edificio <- file.path(pasta_resumos, paste0("resumo_falhas_edificio.csv"))
arquivo_html_edificio <- file.path(pasta_relatorios, paste0("relatorio_falhas_edificio.html"))

# arquivo_falhas_edificio <- file.path(pasta_falhas, paste0("falhas_edificio_", id_execucao, ".csv"))
# arquivo_resumo_edificio <- file.path(pasta_resumos, paste0("resumo_falhas_edificio_", id_execucao, ".csv"))
# arquivo_html_edificio <- file.path(pasta_relatorios, paste0("relatorio_falhas_edificio_", id_execucao, ".html"))

write_csv2(falhas_edificio, arquivo_falhas_edificio)
write_csv2(resumo_falhas_edificio, arquivo_resumo_edificio)

# Atualizar e persistir a base de validação do módulo.
# A atualização é feita por função local para evitar recursão entre funções
# auxiliares e para preservar todas as variáveis derivadas já existentes na
# base de validação criada pelo script 05.
edificio_validacao <- atualizar_base_com_falhas_edificio_local(edificio, falhas_edificio)

if (exists("bases") && is.list(bases)) {
  bases$edificio <- edificio_validacao
}

gravar_base_validacao_local(edificio_validacao, "edificio")

# ------------------------------------------------------------
# 14.1 Funções simples para gerar HTML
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

gerar_linhas_tabela <- function(df, colunas) {
  if (nrow(df) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-falhas'>",
      "Nenhuma falha encontrada para este módulo.",
      "</td></tr>"
    ))
  }
  
  linhas <- apply(df[, colunas, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "
")
}

# ------------------------------------------------------------
# 14.2 Preparar indicadores para o relatório HTML
# ------------------------------------------------------------

total_registros_edificio <- nrow(edificio)
total_falhas_edificio <- nrow(falhas_edificio)
total_regras_com_falha <- nrow(resumo_falhas_edificio)

falhas_por_gravidade <- falhas_edificio %>%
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

# Limitar tabela detalhada para não gerar HTML excessivamente grande.
# O CSV completo continua disponível com todas as linhas.
limite_linhas_html <- 500
falhas_edificio_html <- falhas_edificio %>%
  head(limite_linhas_html)

# ------------------------------------------------------------
# 14.3 Montar HTML
# ------------------------------------------------------------

html_edificio <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Falhas - Edifício</title>
<style>
  body {
    font-family: Arial, Helvetica, sans-serif;
    margin: 28px;
    background-color: #f5f7fb;
    color: #222;
  }
  h1 {
    color: #12355b;
    margin-bottom: 4px;
  }
  h2 {
    color: #12355b;
    margin-top: 28px;
    border-bottom: 2px solid #d8e2ef;
    padding-bottom: 6px;
  }
  .subtitulo {
    color: #555;
    margin-top: 0;
    margin-bottom: 22px;
  }
  .cards {
    display: flex;
    gap: 14px;
    flex-wrap: wrap;
    margin-bottom: 20px;
  }
  .card {
    background: white;
    border-radius: 10px;
    padding: 16px 18px;
    box-shadow: 0 2px 8px rgba(0,0,0,0.08);
    min-width: 180px;
    border-left: 6px solid #2f5f98;
  }
  .card .numero {
    font-size: 28px;
    font-weight: bold;
    color: #12355b;
  }
  .card .rotulo {
    font-size: 13px;
    color: #666;
    margin-top: 4px;
  }
  .card.critica { border-left-color: #b00020; }
  .card.alta { border-left-color: #d46b08; }
  .card.alerta { border-left-color: #b8860b; }
  table {
    border-collapse: collapse;
    width: 100%;
    background: white;
    box-shadow: 0 2px 8px rgba(0,0,0,0.06);
    border-radius: 8px;
    overflow: hidden;
    margin-bottom: 24px;
  }
  th {
    background: #12355b;
    color: white;
    text-align: left;
    padding: 9px;
    font-size: 13px;
  }
  td {
    border-bottom: 1px solid #e6e9ef;
    padding: 8px;
    font-size: 12px;
    vertical-align: top;
  }
  tr:nth-child(even) td {
    background: #f9fbfe;
  }
  .sem-falhas {
    text-align: center;
    padding: 18px;
    color: #237a35;
    font-weight: bold;
  }
  .nota {
    background: #fff8e5;
    border-left: 6px solid #d49b00;
    padding: 12px 14px;
    border-radius: 8px;
    margin-bottom: 20px;
    font-size: 13px;
  }
  .rodape {
    color: #666;
    font-size: 12px;
    margin-top: 30px;
  }
</style>
</head>
<body>

<h1>Relatório de Falhas - Módulo Edifício</h1>
<p class='subtitulo'>Validação diária RGPH4 | Execução: ", escapar_html(as.character(data_hora_execucao)), "</p>

<div class='cards'>
  <div class='card'>
    <div class='numero'>", total_registros_edificio, "</div>
    <div class='rotulo'>Registros analisados</div>
  </div>
  <div class='card critica'>
    <div class='numero'>", total_falhas_edificio, "</div>
    <div class='rotulo'>Falhas encontradas</div>
  </div>
  <div class='card alta'>
    <div class='numero'>", total_regras_com_falha, "</div>
    <div class='rotulo'>Tipos de falha</div>
  </div>
</div>

<div class='nota'>
Este relatório HTML é destinado ao acompanhamento visual pela sala de veille. 
O arquivo CSV detalhado continua sendo gerado para consolidação, filtros avançados e processamento automático.
</div>

<h2>Resumo por gravidade</h2>
<table>
  <tr>
    <th>Gravidade</th>
    <th>Ocorrências</th>
  </tr>
  ", gerar_linhas_tabela(falhas_por_gravidade, c("gravidade", "ocorrencias")), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
    <th>Ocorrências</th>
  </tr>
  ", gerar_linhas_tabela(resumo_falhas_edificio, c("variavel", "regra", "detalhe", "gravidade", "ocorrencias")), "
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
    <th>Estrutura</th>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    falhas_edificio_html,
    c("id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "EDA000", "COD_ESTRUTURA", "variavel", "regra", "detalhe", "gravidade")
  ), "
</table>

<p class='rodape'>
Arquivos gerados:<br>
CSV detalhado: ", escapar_html(arquivo_falhas_edificio), "<br>
CSV resumo: ", escapar_html(arquivo_resumo_edificio), "<br>
HTML: ", escapar_html(arquivo_html_edificio), "
</p>

</body>
</html>"
)

writeLines(html_edificio, arquivo_html_edificio, useBytes = TRUE)

# ------------------------------------------------------------
# 15. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Validação do módulo Edifício concluída\n")
  cat("Total de falhas registradas:", nrow(falhas_edificio), "\n")
  cat("Falhas detalhadas:", arquivo_falhas_edificio, "\n")
  cat("Resumo CSV:", arquivo_resumo_edificio, "
")
  cat("Relatório HTML:", arquivo_html_edificio, "
")
  cat("============================================================\n")
}
