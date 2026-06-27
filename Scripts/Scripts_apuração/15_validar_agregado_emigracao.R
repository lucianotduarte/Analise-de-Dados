# ============================================================
# 15_validar_agregado_emigracao.R
# RGPH4 - Validação diária do módulo Emigração Internacional
# ============================================================
# Este script valida regras estruturais, domínios e coerências
# obrigatórias da tabela agregado_emigracao.csv.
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
#   14_validar_questionario_individuo.R
#
# Princípios:
# - Não alterar os dados originais.
# - Não transformar vazios em NA nas variáveis originais.
# - Usar campo_vazio() apenas no momento da regra.
# - Registrar somente falhas que não deveriam passar pelo XML/CAPI.
# - Valores improváveis, mas válidos, não são tratados neste script.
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

if (!exists("agregado_emigracao")) {
  stop("Objeto 'agregado_emigracao' não existe. Execute antes o script 03_ler_dados_brutos.R.")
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

if (!exists("data_referencia_idade")) {
  data_referencia_idade <- as.Date("2026-06-01")
}

if (!exists("idade_maxima_erro")) {
  idade_maxima_erro <- 140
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


# Carregar base de validação de Emigração criada pelo script 05, se existir.
agregado_emigracao <- carregar_base_validacao_modulo_local("agregado_emigracao", agregado_emigracao)

if (!exists("bases") || !is.list(bases)) {
  bases <- list()
}

bases[["agregado_emigracao"]] <- agregado_emigracao


# ------------------------------------------------------------
# 3. Criar base de falhas do módulo Emigração Internacional
# ------------------------------------------------------------

falhas_emigracao <- data.frame(
  modulo = character(),
  id_registro = character(),
  COD_REGIAO = character(),
  COD_SETOR = character(),
  COD_DR = character(),
  COD_LOC = character(),
  EDA000 = character(),
  ALA000 = character(),
  AFA000 = character(),
  EMA000 = character(),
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

adicionar_falha_emigracao <- function(ids, variavel, regra, detalhe, gravidade = "Alta") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) {
    return(NULL)
  }
  
  novas <- data.frame(
    modulo = "agregado_emigracao",
    id_registro = as.character(ids),
    COD_REGIAO = pegar_valor(agregado_emigracao, "COD_REGIAO", ids),
    COD_SETOR = pegar_valor(agregado_emigracao, "COD_SETOR", ids),
    COD_DR = pegar_valor(agregado_emigracao, "COD_DR", ids),
    COD_LOC = pegar_valor(agregado_emigracao, "COD_LOC", ids),
    EDA000 = pegar_valor(agregado_emigracao, "EDA000", ids),
    ALA000 = pegar_valor(agregado_emigracao, "ALA000", ids),
    AFA000 = pegar_valor(agregado_emigracao, "AFA000", ids),
    EMA000 = pegar_valor(agregado_emigracao, "EMA000", ids),
    variavel = variavel,
    regra = regra,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_emigracao <<- bind_rows(falhas_emigracao, novas)
}

converter_numero_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

converter_inteiro_local <- function(x) {
  suppressWarnings(as.integer(converter_numero_local(x)))
}


# ------------------------------------------------------------
# 4. Função auxiliar para contagem por agregado
# ------------------------------------------------------------

contar_emigrantes_por_agregado <- function(agregado_df, emigracao_df) {
  
  if (nrow(agregado_df) == 0) {
    return(data.frame(AFA000 = character(), qtd_emigrantes_servidor = integer(), stringsAsFactors = FALSE))
  }
  
  if (nrow(emigracao_df) == 0 || !("AFA000" %in% names(emigracao_df))) {
    return(data.frame(AFA000 = unique(as.character(agregado_df$AFA000)), qtd_emigrantes_servidor = 0L, stringsAsFactors = FALSE))
  }
  
  emigracao_df %>%
    filter(!campo_vazio(AFA000)) %>%
    count(AFA000, name = "qtd_emigrantes_servidor")
}


# ------------------------------------------------------------
# 5. Se a tabela estiver vazia, registrar alerta e encerrar
# ------------------------------------------------------------

if (nrow(agregado_emigracao) == 0) {
  
  falhas_emigracao <- bind_rows(
    falhas_emigracao,
    data.frame(
      modulo = "agregado_emigracao",
      id_registro = "",
      COD_REGIAO = "",
      COD_SETOR = "",
      COD_DR = "",
      COD_LOC = "",
      EDA000 = "",
      ALA000 = "",
      AFA000 = "",
      EMA000 = "",
      variavel = "agregado_emigracao",
      regra = "Tabela vazia",
      detalhe = "A tabela agregado_emigracao não possui registros na execução atual. Se houver agregados com AFF001=1, o script 12 deve registrar a inconsistência.",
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
    
    vars_emigracao_com_dominio <- intersect(names(agregado_emigracao), names(lista_dominios))
    vars_emigracao_com_dominio <- vars_emigracao_com_dominio[
      !grepl("_NUM$|_SERVIDOR$", vars_emigracao_com_dominio)
    ]
    
    for (v in vars_emigracao_com_dominio) {
      
      valores_validos <- as.character(lista_dominios[[v]])
      
      ids <- which(
        !campo_vazio(agregado_emigracao[[v]]) &
          !(trimws(as.character(agregado_emigracao[[v]])) %in% valores_validos)
      )
      
      adicionar_falha_emigracao(
        ids,
        v,
        "Valor fora do domínio",
        paste0("Valor observado em ", v, " não pertence ao domínio definido no dicionário SAR."),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 7. Identificadores obrigatórios e duplicidade
  # ----------------------------------------------------------
  
  vars_id_obrigatorias <- c("AFA000", "EMA000", "COD_DR")
  
  for (v in vars_id_obrigatorias) {
    if (v %in% names(agregado_emigracao)) {
      ids <- which(campo_vazio(agregado_emigracao[[v]]))
      adicionar_falha_emigracao(
        ids,
        v,
        "Identificador obrigatório vazio",
        paste0(v, " está vazio no registro de emigração internacional."),
        "Crítica"
      )
    }
  }
  
  if ("EMA000" %in% names(agregado_emigracao)) {
    ids <- which(!campo_vazio(agregado_emigracao$EMA000) & duplicated(agregado_emigracao$EMA000))
    adicionar_falha_emigracao(
      ids,
      "EMA000",
      "Duplicidade de identificador de emigrante",
      "EMA000 aparece mais de uma vez na tabela agregado_emigracao.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 8. Integridade com agregado familiar
  # ----------------------------------------------------------
  # Todo emigrante internacional deve estar associado a um agregado existente.
  
  if ("AFA000" %in% names(agregado_emigracao) && "AFA000" %in% names(agregado)) {
    ids <- which(
      !campo_vazio(agregado_emigracao$AFA000) &
        !(as.character(agregado_emigracao$AFA000) %in% as.character(agregado$AFA000))
    )
    
    adicionar_falha_emigracao(
      ids,
      "AFA000",
      "Emigrante sem agregado pai",
      "AFA000 do registro de emigração não foi encontrado na tabela de agregado.",
      "Crítica"
    )
  }
  
  # Se o agregado informou AFF001=2, não deveria haver registro detalhado de emigração.
  if (all(c("AFA000", "AFF001") %in% names(agregado)) && "AFA000" %in% names(agregado_emigracao)) {
    
    agregados_sem_emigracao <- agregado %>%
      filter(igual_codigo(AFF001, 2)) %>%
      pull(AFA000) %>%
      as.character()
    
    ids <- which(
      !campo_vazio(agregado_emigracao$AFA000) &
        as.character(agregado_emigracao$AFA000) %in% agregados_sem_emigracao
    )
    
    adicionar_falha_emigracao(
      ids,
      "AFA000/AFF001",
      "Registro de emigração criado apesar de AFF001=Não",
      "O agregado possui AFF001=2, mas há registro detalhado em agregado_emigracao.",
      "Crítica"
    )
  }
  
  # Comparar quantidade detalhada com AFF002, quando existir.
  if (all(c("AFA000", "AFF001", "AFF002") %in% names(agregado)) && "AFA000" %in% names(agregado_emigracao)) {
    
    contagem_emigrantes <- agregado_emigracao %>%
      filter(!campo_vazio(AFA000)) %>%
      count(AFA000, name = "qtd_emigrantes_servidor")
    
    agregado_contagem <- agregado %>%
      select(AFA000, AFF001, AFF002) %>%
      mutate(AFA000 = as.character(AFA000)) %>%
      left_join(contagem_emigrantes, by = "AFA000") %>%
      mutate(
        qtd_emigrantes_servidor = ifelse(is.na(qtd_emigrantes_servidor), 0L, qtd_emigrantes_servidor),
        AFF002_NUM = converter_numero_local(AFF002)
      )
    
    agregados_qtd_diferente <- agregado_contagem %>%
      filter(igual_codigo(AFF001, 1), !is.na(AFF002_NUM), AFF002_NUM != qtd_emigrantes_servidor) %>%
      pull(AFA000) %>%
      as.character()
    
    ids <- which(
      !campo_vazio(agregado_emigracao$AFA000) &
        as.character(agregado_emigracao$AFA000) %in% agregados_qtd_diferente
    )
    
    adicionar_falha_emigracao(
      ids,
      "AFF002/agregado_emigracao",
      "Quantidade de emigrantes detalhados diferente de AFF002",
      "AFF002 no agregado deve ser igual ao número de registros em agregado_emigracao associados ao agregado.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 9. Variáveis obrigatórias do registro de emigrante
  # ----------------------------------------------------------
  # Cada linha da tabela representa um emigrante internacional declarado.
  # Portanto, as variáveis principais do registro devem estar preenchidas.
  
  vars_obrigatorias_emigracao <- c(
    "EMA001",  # nome e apelido
    "EMA002",  # sexo
    "EMA003",  # idade na partida
    "EMA004",  # mês de partida
    "EMA004A", # ano de partida
    "EMA005",  # país de destino na altura da partida
    "EMA006",  # país de residência atual
    "EMA007",  # nível de instrução na partida
    "EMA008",  # motivo principal da partida
    "EMA009",  # recebeu remessa do estrangeiro
    "EMA010"   # enviou remessa ao estrangeiro
  )
  
  for (v in vars_obrigatorias_emigracao) {
    if (v %in% names(agregado_emigracao)) {
      ids <- which(campo_vazio(agregado_emigracao[[v]]))
      adicionar_falha_emigracao(
        ids,
        v,
        "Variável obrigatória vazia no registro de emigração",
        paste0(v, " deveria estar preenchida para cada registro de emigrante internacional."),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 10. Sexo do emigrante
  # ----------------------------------------------------------
  
  if ("EMA002" %in% names(agregado_emigracao)) {
    ids <- which(!campo_vazio(agregado_emigracao$EMA002) & !em_codigos(agregado_emigracao$EMA002, c(1, 2)))
    adicionar_falha_emigracao(
      ids,
      "EMA002",
      "Sexo do emigrante inválido",
      "EMA002 deve assumir apenas 1=Masculino ou 2=Feminino.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 11. Idade na altura da partida
  # ----------------------------------------------------------
  
  if ("EMA003" %in% names(agregado_emigracao)) {
    idade_partida <- converter_numero_local(agregado_emigracao$EMA003)
    
    ids <- which(!campo_vazio(agregado_emigracao$EMA003) & !is.na(idade_partida) & idade_partida < 0)
    adicionar_falha_emigracao(
      ids,
      "EMA003",
      "Idade na partida negativa",
      "EMA003 não pode ser menor que zero.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado_emigracao$EMA003) & !is.na(idade_partida) & idade_partida > idade_maxima_erro)
    adicionar_falha_emigracao(
      ids,
      "EMA003",
      "Idade na partida acima do limite máximo absoluto",
      paste0("EMA003 não deveria ser maior que ", idade_maxima_erro, " anos."),
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12. Data de partida: mês e ano
  # ----------------------------------------------------------
  
  if ("EMA004" %in% names(agregado_emigracao)) {
    mes_partida <- converter_numero_local(agregado_emigracao$EMA004)
    
    ids <- which(!campo_vazio(agregado_emigracao$EMA004) & !is.na(mes_partida) & (mes_partida < 1 | mes_partida > 12))
    adicionar_falha_emigracao(
      ids,
      "EMA004",
      "Mês de partida inválido",
      "EMA004 deve estar entre 1 e 12.",
      "Crítica"
    )
  }
  
  if ("EMA004A" %in% names(agregado_emigracao)) {
    ano_partida <- converter_numero_local(agregado_emigracao$EMA004A)
    
    ids <- which(!campo_vazio(agregado_emigracao$EMA004A) & !is.na(ano_partida) & (ano_partida < 2021 | ano_partida > 2026))
    adicionar_falha_emigracao(
      ids,
      "EMA004A",
      "Ano de partida fora do intervalo esperado",
      "EMA004A deve estar entre 2021 e 2026, conforme domínio do dicionário.",
      "Crítica"
    )
  }
  
  # A partida não pode ser posterior ao mês/ano da data de referência.
  if (all(c("EMA004", "EMA004A") %in% names(agregado_emigracao))) {
    mes_partida <- converter_numero_local(agregado_emigracao$EMA004)
    ano_partida <- converter_numero_local(agregado_emigracao$EMA004A)
    
    ano_ref <- as.integer(format(data_referencia_idade, "%Y"))
    mes_ref <- as.integer(format(data_referencia_idade, "%m"))
    
    ids <- which(
      !is.na(ano_partida) &
        !is.na(mes_partida) &
        (
          ano_partida > ano_ref |
            (ano_partida == ano_ref & mes_partida > mes_ref)
        )
    )
    
    adicionar_falha_emigracao(
      ids,
      "EMA004/EMA004A",
      "Data de partida posterior à data de referência",
      paste0("O mês/ano de partida não pode ser posterior a ", format(data_referencia_idade, "%m/%Y"), "."),
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 13. País de destino e país de residência atual
  # ----------------------------------------------------------
  
  for (v in c("EMA005", "EMA006")) {
    if (v %in% names(agregado_emigracao)) {
      ids <- which(campo_vazio(agregado_emigracao[[v]]))
      adicionar_falha_emigracao(
        ids,
        v,
        "País não preenchido",
        paste0(v, " deveria estar preenchida no registro de emigração internacional."),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 14. Motivo da partida e especificação de outro
  # ----------------------------------------------------------
  
  if (all(c("EMA008", "EMA008A") %in% names(agregado_emigracao))) {
    
    ids <- which(igual_codigo(agregado_emigracao$EMA008, 8) & campo_vazio(agregado_emigracao$EMA008A))
    adicionar_falha_emigracao(
      ids,
      "EMA008A",
      "Outro motivo da partida sem especificação",
      "EMA008=8 exige preenchimento de EMA008A.",
      "Crítica"
    )
    
    ids <- which(!igual_codigo(agregado_emigracao$EMA008, 8) & !campo_vazio(agregado_emigracao$EMA008A))
    adicionar_falha_emigracao(
      ids,
      "EMA008A",
      "Especificação de outro motivo preenchida indevidamente",
      "EMA008A está preenchida, mas EMA008 não é 8=Outro.",
      "Média"
    )
  }
  
  
  # ----------------------------------------------------------
  # 15. Remessas: valores válidos 1=Sim, 2=Não
  # ----------------------------------------------------------
  
  for (v in c("EMA009", "EMA010")) {
    if (v %in% names(agregado_emigracao)) {
      ids <- which(!campo_vazio(agregado_emigracao[[v]]) & !em_codigos(agregado_emigracao[[v]], c(1, 2)))
      adicionar_falha_emigracao(
        ids,
        v,
        "Categoria inválida em pergunta de remessa",
        paste0(v, " deve assumir apenas 1=Sim ou 2=Não."),
        "Crítica"
      )
    }
  }
  
  # Atualizar objeto na lista de bases, caso exista.
  if (exists("bases")) {
    bases$agregado_emigracao <- agregado_emigracao
  }
}


# ------------------------------------------------------------
# 16. Resumo das falhas de emigração
# ------------------------------------------------------------


# ------------------------------------------------------------
# Padronizar falhas com dicionário de regras de validação
# ------------------------------------------------------------
# A partir deste ponto, cada falha recebe um identificador único de regra
# e a coluna regra passa a exibir: CODIGO - descrição da regra.
# A coluna variavel passa a exibir: VARIAVEL (descrição da variável),
# quando a descrição existir no dicionário SAR.

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_emigracao <- padronizar_falhas_com_dicionario_regras(
    falhas_emigracao,
    "agregado_emigracao",
    "15_validar_agregado_emigracao.R"
  )
}
resumo_falhas_emigracao <- falhas_emigracao %>%
  group_by(variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), variavel)

if (nrow(resumo_falhas_emigracao) == 0) {
  resumo_falhas_emigracao <- data.frame(
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

falhas_por_gravidade <- falhas_emigracao %>%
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

arquivo_falhas_emigracao <- file.path(
  pasta_falhas,
  paste0("falhas_agregado_emigracao.csv")
)

arquivo_resumo_emigracao <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_agregado_emigracao.csv")
)

arquivo_html_emigracao <- file.path(
  pasta_relatorios,
  paste0("relatorio_falhas_agregado_emigracao.html")
)

write_csv2(falhas_emigracao, arquivo_falhas_emigracao)
write_csv2(resumo_falhas_emigracao, arquivo_resumo_emigracao)

# Atualizar e persistir a base de validação do módulo.
# Esta rotina usa a base de validação carregada do RDS, preserva as variáveis
# derivadas criadas pelo script 05 e grava somente:
# output_validacao_rgph4/bases_validacao/agregado_emigracao_validacao.rds
agregado_emigracao_validacao <- atualizar_base_com_falhas_modulo_local(agregado_emigracao, falhas_emigracao)
agregado_emigracao <- agregado_emigracao_validacao
bases[["agregado_emigracao"]] <- agregado_emigracao
gravar_base_validacao_modulo_local(agregado_emigracao, "agregado_emigracao")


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
falhas_emigracao_html <- head(falhas_emigracao, limite_linhas_html)

total_registros_emigracao <- nrow(agregado_emigracao)
total_falhas_emigracao <- nrow(falhas_emigracao)
total_tipos_falha <- nrow(resumo_falhas_emigracao)
total_falhas_criticas <- sum(falhas_emigracao$gravidade == "Crítica", na.rm = TRUE)

total_homens <- ifelse("EMA002" %in% names(agregado_emigracao), sum(igual_codigo(agregado_emigracao$EMA002, 1), na.rm = TRUE), NA)
total_mulheres <- ifelse("EMA002" %in% names(agregado_emigracao), sum(igual_codigo(agregado_emigracao$EMA002, 2), na.rm = TRUE), NA)
total_outro_motivo <- ifelse("EMA008" %in% names(agregado_emigracao), sum(igual_codigo(agregado_emigracao$EMA008, 8), na.rm = TRUE), NA)

html_emigracao <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Falhas - Emigração Internacional</title>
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

<h1>Relatório de Falhas - Módulo Emigração Internacional</h1>
<p class='subtitulo'>Validação diária RGPH4 | Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_registros_emigracao, "</div><div class='rotulo'>Registros analisados</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_emigracao, "</div><div class='rotulo'>Falhas encontradas</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_criticas, "</div><div class='rotulo'>Falhas críticas</div></div>
  <div class='card alerta'><div class='numero'>", total_tipos_falha, "</div><div class='rotulo'>Tipos de falha</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_homens), "</div><div class='rotulo'>Homens emigrantes</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_mulheres), "</div><div class='rotulo'>Mulheres emigrantes</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_outro_motivo), "</div><div class='rotulo'>Motivo outro</div></div>
</div>

<div class='nota'>
Este relatório verifica falhas que não deveriam passar pelo XML/CAPI no módulo de emigração internacional: identificadores, vínculo com agregado, quantidade declarada versus registros detalhados, domínios, variáveis obrigatórias, idade na partida, mês/ano de partida, país, motivo e remessas.
</div>

<h2>Resumo por gravidade</h2>
<table>
  <tr><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(falhas_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha por gravidade."), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Variável</th><th>Regra</th><th>Detalhe</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_emigracao, c("variavel", "regra", "detalhe", "gravidade", "ocorrencias"), "Nenhuma falha encontrada para este módulo."), "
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
    <th>Emigrante</th>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    falhas_emigracao_html,
    c("id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "ALA000", "AFA000", "EMA000", "variavel", "regra", "detalhe", "gravidade"),
    "Nenhuma falha detalhada encontrada."
  ), "
</table>

<p class='rodape'>
CSV detalhado: ", escapar_html(arquivo_falhas_emigracao), "<br>
CSV resumo: ", escapar_html(arquivo_resumo_emigracao), "<br>
HTML: ", escapar_html(arquivo_html_emigracao), "
</p>

</body>
</html>"
)

writeLines(html_emigracao, arquivo_html_emigracao, useBytes = TRUE)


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
  cat("Validação do módulo Emigração Internacional concluída\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Total de falhas registradas:", nrow(falhas_emigracao), "\n")
  cat("Falhas detalhadas:", arquivo_falhas_emigracao, "\n")
  cat("Resumo CSV:", arquivo_resumo_emigracao, "\n")
  cat("Relatório HTML:", arquivo_html_emigracao, "\n")
  cat("============================================================\n")
}
