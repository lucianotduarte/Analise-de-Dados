# ============================================================
# 16_validar_agregado_mortalidade.R
# RGPH4 - Validação diária do módulo Mortalidade
# ============================================================
# Este script valida regras estruturais, domínios e coerências
# obrigatórias da tabela agregado_mortalidade.csv.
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
#   15_validar_agregado_emigracao.R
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

if (!exists("agregado_mortalidade")) {
  stop("Objeto 'agregado_mortalidade' não existe. Execute antes o script 03_ler_dados_brutos.R.")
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

if (!exists("idade_maxima_erro")) {
  idade_maxima_erro <- 140
}

# Período de referência do bloco de mortalidade no XML atual:
# 01/06/2025 a 31/05/2026.
# Se estes objetos forem definidos no 01_configuracao.R, os valores de lá prevalecem.
if (!exists("periodo_mortalidade_inicio")) {
  periodo_mortalidade_inicio <- as.Date("2025-06-01")
}

if (!exists("periodo_mortalidade_fim")) {
  periodo_mortalidade_fim <- as.Date("2026-05-31")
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


# Carregar base de validação de Mortalidade criada pelo script 05, se existir.
agregado_mortalidade <- carregar_base_validacao_modulo_local("agregado_mortalidade", agregado_mortalidade)

if (!exists("bases") || !is.list(bases)) {
  bases <- list()
}

bases[["agregado_mortalidade"]] <- agregado_mortalidade


# ------------------------------------------------------------
# 3. Criar base de falhas do módulo Mortalidade
# ------------------------------------------------------------

falhas_mortalidade <- data.frame(
  modulo = character(),
  id_registro = character(),
  COD_REGIAO = character(),
  COD_SETOR = character(),
  COD_DR = character(),
  COD_LOC = character(),
  EDA000 = character(),
  ALA000 = character(),
  AFA000 = character(),
  MOA000 = character(),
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

adicionar_falha_mortalidade <- function(ids, variavel, regra, detalhe, gravidade = "Alta") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) {
    return(NULL)
  }
  
  novas <- data.frame(
    modulo = "agregado_mortalidade",
    id_registro = as.character(ids),
    COD_REGIAO = pegar_valor(agregado_mortalidade, "COD_REGIAO", ids),
    COD_SETOR = pegar_valor(agregado_mortalidade, "COD_SETOR", ids),
    COD_DR = pegar_valor(agregado_mortalidade, "COD_DR", ids),
    COD_LOC = pegar_valor(agregado_mortalidade, "COD_LOC", ids),
    EDA000 = pegar_valor(agregado_mortalidade, "EDA000", ids),
    ALA000 = pegar_valor(agregado_mortalidade, "ALA000", ids),
    AFA000 = pegar_valor(agregado_mortalidade, "AFA000", ids),
    MOA000 = pegar_valor(agregado_mortalidade, "MOA000", ids),
    variavel = variavel,
    regra = regra,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_mortalidade <<- bind_rows(falhas_mortalidade, novas)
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

criar_data_segura_local <- function(dia, mes, ano) {
  dia <- converter_inteiro_local(dia)
  mes <- converter_inteiro_local(mes)
  ano <- converter_inteiro_local(ano)
  
  # Para a data de falecimento, o dia pode estar vazio ou 0 quando não sabido.
  # Para construir uma data aproximada para teste de período, usa-se dia 15
  # quando mês e ano existem, mas o dia não existe ou é 0.
  dia_aprox <- dia
  dia_aprox[is.na(dia_aprox) | dia_aprox == 0] <- 15
  
  data_txt <- ifelse(
    is.na(mes) | is.na(ano),
    NA_character_,
    sprintf("%04d-%02d-%02d", ano, mes, dia_aprox)
  )
  
  suppressWarnings(as.Date(data_txt))
}

parse_data_texto_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA_character_
  
  resultado <- rep(as.Date(NA), length(x))
  
  formatos <- c("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d")
  
  for (fmt in formatos) {
    idx <- is.na(resultado) & !is.na(x)
    if (any(idx)) {
      temp <- suppressWarnings(as.Date(x[idx], format = fmt))
      resultado[idx] <- temp
    }
  }
  
  return(resultado)
}


# ------------------------------------------------------------
# 4. Se a tabela estiver vazia, registrar alerta e encerrar
# ------------------------------------------------------------

if (nrow(agregado_mortalidade) == 0) {
  
  falhas_mortalidade <- bind_rows(
    falhas_mortalidade,
    data.frame(
      modulo = "agregado_mortalidade",
      id_registro = "",
      COD_REGIAO = "",
      COD_SETOR = "",
      COD_DR = "",
      COD_LOC = "",
      EDA000 = "",
      ALA000 = "",
      AFA000 = "",
      MOA000 = "",
      variavel = "agregado_mortalidade",
      regra = "Tabela vazia",
      detalhe = "A tabela agregado_mortalidade não possui registros na execução atual. Se houver agregados com AFG001=1, o script 12 deve registrar a inconsistência.",
      gravidade = "Alerta",
      stringsAsFactors = FALSE
    )
  )
  
} else {
  
  # ----------------------------------------------------------
  # 5. Verificação de domínios válidos pelo dicionário
  # ----------------------------------------------------------
  
  if (exists("lista_dominios")) {
    
    vars_mortalidade_com_dominio <- intersect(names(agregado_mortalidade), names(lista_dominios))
    vars_mortalidade_com_dominio <- vars_mortalidade_com_dominio[
      !grepl("_NUM$|_SERVIDOR$", vars_mortalidade_com_dominio)
    ]
    
    for (v in vars_mortalidade_com_dominio) {
      
      valores_validos <- as.character(lista_dominios[[v]])
      
      ids <- which(
        !campo_vazio(agregado_mortalidade[[v]]) &
          !(trimws(as.character(agregado_mortalidade[[v]])) %in% valores_validos)
      )
      
      adicionar_falha_mortalidade(
        ids,
        v,
        "Valor fora do domínio",
        paste0("Valor observado em ", v, " não pertence ao domínio definido no dicionário SAR."),
        "Crítica"
      )
    }
  }
  
  
  # ----------------------------------------------------------
  # 6. Identificadores obrigatórios e duplicidade
  # ----------------------------------------------------------
  
  vars_id_obrigatorias <- c("AFA000", "MOA000", "COD_DR")
  
  for (v in vars_id_obrigatorias) {
    if (v %in% names(agregado_mortalidade)) {
      ids <- which(campo_vazio(agregado_mortalidade[[v]]))
      adicionar_falha_mortalidade(
        ids,
        v,
        "Identificador obrigatório vazio",
        paste0(v, " está vazio no registro de mortalidade."),
        "Crítica"
      )
    }
  }
  
  if ("MOA000" %in% names(agregado_mortalidade)) {
    ids <- which(!campo_vazio(agregado_mortalidade$MOA000) & duplicated(agregado_mortalidade$MOA000))
    adicionar_falha_mortalidade(
      ids,
      "MOA000",
      "Duplicidade de identificador de falecido",
      "MOA000 aparece mais de uma vez na tabela agregado_mortalidade.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 7. Integridade com agregado familiar
  # ----------------------------------------------------------
  
  if ("AFA000" %in% names(agregado_mortalidade) && "AFA000" %in% names(agregado)) {
    ids <- which(
      !campo_vazio(agregado_mortalidade$AFA000) &
        !(as.character(agregado_mortalidade$AFA000) %in% as.character(agregado$AFA000))
    )
    
    adicionar_falha_mortalidade(
      ids,
      "AFA000",
      "Óbito sem agregado pai",
      "AFA000 do registro de mortalidade não foi encontrado na tabela de agregado.",
      "Crítica"
    )
  }
  
  # Se o agregado informou AFG001=2, não deveria haver registro detalhado de mortalidade.
  if (all(c("AFA000", "AFG001") %in% names(agregado)) && "AFA000" %in% names(agregado_mortalidade)) {
    
    agregados_sem_obito <- agregado %>%
      filter(igual_codigo(AFG001, 2)) %>%
      pull(AFA000) %>%
      as.character()
    
    ids <- which(
      !campo_vazio(agregado_mortalidade$AFA000) &
        as.character(agregado_mortalidade$AFA000) %in% agregados_sem_obito
    )
    
    adicionar_falha_mortalidade(
      ids,
      "AFA000/AFG001",
      "Registro de mortalidade criado apesar de AFG001=Não",
      "O agregado possui AFG001=2, mas há registro detalhado em agregado_mortalidade.",
      "Crítica"
    )
  }
  
  # Comparar quantidade detalhada com AFG002, quando existir.
  if (all(c("AFA000", "AFG001", "AFG002") %in% names(agregado)) && "AFA000" %in% names(agregado_mortalidade)) {
    
    contagem_obitos <- agregado_mortalidade %>%
      filter(!campo_vazio(AFA000)) %>%
      count(AFA000, name = "qtd_mortalidade_servidor")
    
    agregado_contagem <- agregado %>%
      select(AFA000, AFG001, AFG002) %>%
      mutate(AFA000 = as.character(AFA000)) %>%
      left_join(contagem_obitos, by = "AFA000") %>%
      mutate(
        qtd_mortalidade_servidor = ifelse(is.na(qtd_mortalidade_servidor), 0L, qtd_mortalidade_servidor),
        AFG002_NUM = converter_numero_local(AFG002)
      )
    
    agregados_qtd_diferente <- agregado_contagem %>%
      filter(igual_codigo(AFG001, 1), !is.na(AFG002_NUM), AFG002_NUM != qtd_mortalidade_servidor) %>%
      pull(AFA000) %>%
      as.character()
    
    ids <- which(
      !campo_vazio(agregado_mortalidade$AFA000) &
        as.character(agregado_mortalidade$AFA000) %in% agregados_qtd_diferente
    )
    
    adicionar_falha_mortalidade(
      ids,
      "AFG002/agregado_mortalidade",
      "Quantidade de óbitos detalhados diferente de AFG002",
      "AFG002 no agregado deve ser igual ao número de registros em agregado_mortalidade associados ao agregado.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 8. Nome ou apelido do falecido
  # ----------------------------------------------------------
  
  if (all(c("MOA000A", "MOA000B") %in% names(agregado_mortalidade))) {
    ids <- which(campo_vazio(agregado_mortalidade$MOA000A) & campo_vazio(agregado_mortalidade$MOA000B))
    adicionar_falha_mortalidade(
      ids,
      "MOA000A/MOA000B",
      "Nome ou apelido do falecido não preenchido",
      "Pelo menos MOA000A ou MOA000B deveria estar preenchida para cada pessoa falecida.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 9. Sexo do falecido
  # ----------------------------------------------------------
  
  if ("MOA001" %in% names(agregado_mortalidade)) {
    ids <- which(campo_vazio(agregado_mortalidade$MOA001))
    adicionar_falha_mortalidade(
      ids,
      "MOA001",
      "Sexo do falecido não preenchido",
      "MOA001 deveria estar preenchida para cada pessoa falecida.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado_mortalidade$MOA001) & !em_codigos(agregado_mortalidade$MOA001, c(1, 2)))
    adicionar_falha_mortalidade(
      ids,
      "MOA001",
      "Sexo do falecido inválido",
      "MOA001 deve assumir apenas 1=Masculino ou 2=Feminino.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 10. Idade do falecido
  # ----------------------------------------------------------
  
  if ("MOA002A" %in% names(agregado_mortalidade)) {
    ids <- which(campo_vazio(agregado_mortalidade$MOA002A))
    adicionar_falha_mortalidade(
      ids,
      "MOA002A",
      "Tipo de idade do falecido não preenchido",
      "MOA002A deveria indicar se a idade foi declarada em dias, meses ou anos.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado_mortalidade$MOA002A) & !em_codigos(agregado_mortalidade$MOA002A, c(1, 2, 3)))
    adicionar_falha_mortalidade(
      ids,
      "MOA002A",
      "Tipo de idade do falecido inválido",
      "MOA002A deve assumir 1=menos de um mês, 2=1 a 11 meses ou 3=1 ano ou mais.",
      "Crítica"
    )
  }
  
  if (all(c("MOA002A", "MOA002") %in% names(agregado_mortalidade))) {
    dias_vida <- converter_numero_local(agregado_mortalidade$MOA002)
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA002A, 1) & campo_vazio(agregado_mortalidade$MOA002))
    adicionar_falha_mortalidade(
      ids,
      "MOA002",
      "Idade em dias não preenchida",
      "MOA002A=1 exige preenchimento de MOA002 com a idade em dias.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA002A, 1) & !campo_vazio(agregado_mortalidade$MOA002) & !is.na(dias_vida) & (dias_vida < 0 | dias_vida >= 31))
    adicionar_falha_mortalidade(
      ids,
      "MOA002",
      "Idade em dias inválida",
      "Para MOA002A=1, MOA002 deve estar entre 0 e 30 dias.",
      "Crítica"
    )
    
    ids <- which(!igual_codigo(agregado_mortalidade$MOA002A, 1) & !campo_vazio(agregado_mortalidade$MOA002))
    adicionar_falha_mortalidade(
      ids,
      "MOA002",
      "Idade em dias preenchida fora do fluxo",
      "MOA002 deveria estar vazia quando MOA002A não é 1.",
      "Crítica"
    )
  }
  
  if (all(c("MOA002A", "MOA003") %in% names(agregado_mortalidade))) {
    meses_vida <- converter_numero_local(agregado_mortalidade$MOA003)
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA002A, 2) & campo_vazio(agregado_mortalidade$MOA003))
    adicionar_falha_mortalidade(
      ids,
      "MOA003",
      "Idade em meses não preenchida",
      "MOA002A=2 exige preenchimento de MOA003 com a idade em meses.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA002A, 2) & !campo_vazio(agregado_mortalidade$MOA003) & !is.na(meses_vida) & (meses_vida < 1 | meses_vida > 11))
    adicionar_falha_mortalidade(
      ids,
      "MOA003",
      "Idade em meses inválida",
      "Para MOA002A=2, MOA003 deve estar entre 1 e 11 meses.",
      "Crítica"
    )
    
    ids <- which(!igual_codigo(agregado_mortalidade$MOA002A, 2) & !campo_vazio(agregado_mortalidade$MOA003))
    adicionar_falha_mortalidade(
      ids,
      "MOA003",
      "Idade em meses preenchida fora do fluxo",
      "MOA003 deveria estar vazia quando MOA002A não é 2.",
      "Crítica"
    )
  }
  
  if (all(c("MOA002A", "MOA004") %in% names(agregado_mortalidade))) {
    idade_anos <- converter_numero_local(agregado_mortalidade$MOA004)
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA002A, 3) & campo_vazio(agregado_mortalidade$MOA004))
    adicionar_falha_mortalidade(
      ids,
      "MOA004",
      "Idade em anos não preenchida",
      "MOA002A=3 exige preenchimento de MOA004 com a idade em anos completos.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA002A, 3) & !campo_vazio(agregado_mortalidade$MOA004) & !is.na(idade_anos) & idade_anos < 1)
    adicionar_falha_mortalidade(
      ids,
      "MOA004",
      "Idade em anos inválida",
      "Para MOA002A=3, MOA004 deve ser maior ou igual a 1 ano.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA002A, 3) & !campo_vazio(agregado_mortalidade$MOA004) & !is.na(idade_anos) & idade_anos > idade_maxima_erro)
    adicionar_falha_mortalidade(
      ids,
      "MOA004",
      "Idade em anos acima do limite máximo absoluto",
      paste0("MOA004 não deveria ser maior que ", idade_maxima_erro, " anos."),
      "Crítica"
    )
    
    ids <- which(!igual_codigo(agregado_mortalidade$MOA002A, 3) & !campo_vazio(agregado_mortalidade$MOA004))
    adicionar_falha_mortalidade(
      ids,
      "MOA004",
      "Idade em anos preenchida fora do fluxo",
      "MOA004 deveria estar vazia quando MOA002A não é 3.",
      "Crítica"
    )
  }
  
  # Conferir idade calculada/derivada no servidor, quando existir.
  if ("IDADE_FALECIDO_EM_ANOS_SERVIDOR" %in% names(agregado_mortalidade)) {
    idade_servidor_mor <- converter_numero_local(agregado_mortalidade$IDADE_FALECIDO_EM_ANOS_SERVIDOR)
    
    ids <- which(!is.na(idade_servidor_mor) & idade_servidor_mor < 0)
    adicionar_falha_mortalidade(
      ids,
      "IDADE_FALECIDO_EM_ANOS_SERVIDOR",
      "Idade derivada do falecido negativa",
      "A idade derivada do falecido não pode ser negativa.",
      "Crítica"
    )
    
    ids <- which(!is.na(idade_servidor_mor) & idade_servidor_mor > idade_maxima_erro)
    adicionar_falha_mortalidade(
      ids,
      "IDADE_FALECIDO_EM_ANOS_SERVIDOR",
      "Idade derivada do falecido acima do limite máximo absoluto",
      paste0("A idade derivada do falecido não deveria ser maior que ", idade_maxima_erro, " anos."),
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 11. Data de falecimento
  # ----------------------------------------------------------
  
  if ("MOA005" %in% names(agregado_mortalidade)) {
    ids <- which(campo_vazio(agregado_mortalidade$MOA005))
    adicionar_falha_mortalidade(
      ids,
      "MOA005",
      "Informação sobre data de falecimento não preenchida",
      "MOA005 deveria indicar se a data de falecimento foi informada ou se o informante não sabe.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado_mortalidade$MOA005) & !em_codigos(agregado_mortalidade$MOA005, c(1, 2)))
    adicionar_falha_mortalidade(
      ids,
      "MOA005",
      "Categoria inválida para informação da data de falecimento",
      "MOA005 deve assumir 1=Data de falecimento ou 2=Não sabe.",
      "Crítica"
    )
  }
  
  if (all(c("MOA005", "MOA006") %in% names(agregado_mortalidade))) {
    ids <- which(igual_codigo(agregado_mortalidade$MOA005, 1) & campo_vazio(agregado_mortalidade$MOA006))
    adicionar_falha_mortalidade(
      ids,
      "MOA006",
      "Data de falecimento não preenchida",
      "MOA005=1 exige preenchimento de MOA006.",
      "Crítica"
    )
    
    ids <- which(igual_codigo(agregado_mortalidade$MOA005, 2) & !campo_vazio(agregado_mortalidade$MOA006))
    adicionar_falha_mortalidade(
      ids,
      "MOA006",
      "Data de falecimento preenchida apesar de não saber",
      "MOA005=2 indica que não sabe a data; MOA006 deveria estar vazia.",
      "Crítica"
    )
  }
  
  if ("MOA006A" %in% names(agregado_mortalidade)) {
    dia_obito <- converter_numero_local(agregado_mortalidade$MOA006A)
    ids <- which(!campo_vazio(agregado_mortalidade$MOA006A) & !is.na(dia_obito) & (dia_obito < 0 | dia_obito > 31))
    adicionar_falha_mortalidade(
      ids,
      "MOA006A",
      "Dia de falecimento inválido",
      "MOA006A deve estar entre 0 e 31. O valor 0 é admitido como dia não informado.",
      "Crítica"
    )
  }
  
  if ("MOA006B" %in% names(agregado_mortalidade)) {
    mes_obito <- converter_numero_local(agregado_mortalidade$MOA006B)
    ids <- which(!campo_vazio(agregado_mortalidade$MOA006B) & !is.na(mes_obito) & (mes_obito < 1 | mes_obito > 12))
    adicionar_falha_mortalidade(
      ids,
      "MOA006B",
      "Mês de falecimento inválido",
      "MOA006B deve estar entre 1 e 12.",
      "Crítica"
    )
  }
  
  if ("MOA006C" %in% names(agregado_mortalidade)) {
    ano_obito <- converter_numero_local(agregado_mortalidade$MOA006C)
    ids <- which(!campo_vazio(agregado_mortalidade$MOA006C) & !is.na(ano_obito) & ano_obito >= 2027)
    adicionar_falha_mortalidade(
      ids,
      "MOA006C",
      "Ano de falecimento posterior ao permitido",
      "MOA006C não pode ser igual ou superior a 2027.",
      "Crítica"
    )
  }
  
  # Verificar período de referência quando houver data ou mês/ano suficiente.
  data_obito <- rep(as.Date(NA), nrow(agregado_mortalidade))
  
  if ("MOA006" %in% names(agregado_mortalidade)) {
    data_obito <- parse_data_texto_local(agregado_mortalidade$MOA006)
  }
  
  if (all(c("MOA006A", "MOA006B", "MOA006C") %in% names(agregado_mortalidade))) {
    data_obito_componentes <- criar_data_segura_local(
      agregado_mortalidade$MOA006A,
      agregado_mortalidade$MOA006B,
      agregado_mortalidade$MOA006C
    )
    
    data_obito[is.na(data_obito)] <- data_obito_componentes[is.na(data_obito)]
  }
  
  if (length(data_obito) == nrow(agregado_mortalidade)) {
    ids <- which(!is.na(data_obito) & data_obito < periodo_mortalidade_inicio)
    adicionar_falha_mortalidade(
      ids,
      "MOA006/MOA006A/MOA006B/MOA006C",
      "Data de falecimento anterior ao período de referência",
      paste0("A data de falecimento não pode ser anterior a ", format(periodo_mortalidade_inicio, "%d/%m/%Y"), "."),
      "Crítica"
    )
    
    ids <- which(!is.na(data_obito) & data_obito > periodo_mortalidade_fim)
    adicionar_falha_mortalidade(
      ids,
      "MOA006/MOA006A/MOA006B/MOA006C",
      "Data de falecimento posterior ao período de referência",
      paste0("A data de falecimento não pode ser posterior a ", format(periodo_mortalidade_fim, "%d/%m/%Y"), "."),
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 12. Causa externa de óbito
  # ----------------------------------------------------------
  
  if ("MOA009" %in% names(agregado_mortalidade)) {
    ids <- which(campo_vazio(agregado_mortalidade$MOA009))
    adicionar_falha_mortalidade(
      ids,
      "MOA009",
      "Causa externa de óbito não preenchida",
      "MOA009 deveria estar preenchida para cada pessoa falecida.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado_mortalidade$MOA009) & !em_codigos(agregado_mortalidade$MOA009, c(1, 2)))
    adicionar_falha_mortalidade(
      ids,
      "MOA009",
      "Categoria inválida em causa externa de óbito",
      "MOA009 deve assumir apenas 1=Sim ou 2=Não.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 13. Mortalidade materna
  # ----------------------------------------------------------
  # O XML abre MO-06 para óbitos de mulheres de 12 a 49 anos.
  
  idade_mor <- if ("IDADE_FALECIDO_EM_ANOS_SERVIDOR" %in% names(agregado_mortalidade)) {
    converter_numero_local(agregado_mortalidade$IDADE_FALECIDO_EM_ANOS_SERVIDOR)
  } else if ("MOA004" %in% names(agregado_mortalidade)) {
    idade_temp <- rep(NA_real_, nrow(agregado_mortalidade))
    
    # Criar vetores lógicos seguros (tratando NAs como FALSE)
    idx_1 <- !is.na(agregado_mortalidade$MOA002A) & igual_codigo(agregado_mortalidade$MOA002A, 1)
    idx_2 <- !is.na(agregado_mortalidade$MOA002A) & igual_codigo(agregado_mortalidade$MOA002A, 2)
    idx_3 <- !is.na(agregado_mortalidade$MOA002A) & igual_codigo(agregado_mortalidade$MOA002A, 3)
    
    idade_temp[idx_1] <- 0
    idade_temp[idx_2] <- 0
    
    # Atribuição segura com o índice tratado
    valores_idade <- converter_numero_local(agregado_mortalidade$MOA004)
    idade_temp[idx_3] <- valores_idade[idx_3]
    
    idade_temp
  } else {
    rep(NA_real_, nrow(agregado_mortalidade))
  }
  
  sexo_mor <- if ("MOA001" %in% names(agregado_mortalidade)) {
    as.character(agregado_mortalidade$MOA001)
  } else {
    rep(NA_character_, nrow(agregado_mortalidade))
  }
  
  universo_mortalidade_materna <- igual_codigo(sexo_mor, 2) &
    !is.na(idade_mor) &
    idade_mor >= 12 &
    idade_mor <= 49
  
  if ("MOC002" %in% names(agregado_mortalidade)) {
    ids <- which(universo_mortalidade_materna & campo_vazio(agregado_mortalidade$MOC002))
    adicionar_falha_mortalidade(
      ids,
      "MOC002",
      "Mortalidade materna não preenchida para mulher de 12 a 49 anos",
      "Óbito de mulher de 12 a 49 anos deveria ter MOC002 preenchida.",
      "Crítica"
    )
    
    ids <- which(!universo_mortalidade_materna & !campo_vazio(agregado_mortalidade$MOC002))
    adicionar_falha_mortalidade(
      ids,
      "MOC002",
      "Mortalidade materna preenchida fora do universo",
      "MOC002 deveria estar vazia para homens, menores de 12 anos ou mulheres com 50 anos ou mais.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(agregado_mortalidade$MOC002) & !em_codigos(agregado_mortalidade$MOC002, c(1, 2, 3, 4, 8)))
    adicionar_falha_mortalidade(
      ids,
      "MOC002",
      "Categoria inválida em mortalidade materna",
      "MOC002 deve assumir apenas 1, 2, 3, 4 ou 8.",
      "Crítica"
    )
  }
  
  # Atualizar objeto na lista de bases, caso exista.
  if (exists("bases")) {
    bases$agregado_mortalidade <- agregado_mortalidade
  }
}


# ------------------------------------------------------------
# 14. Resumo das falhas de mortalidade
# ------------------------------------------------------------


# ------------------------------------------------------------
# Padronizar falhas com dicionário de regras de validação
# ------------------------------------------------------------
# A partir deste ponto, cada falha recebe um identificador único de regra
# e a coluna regra passa a exibir: CODIGO - descrição da regra.
# A coluna variavel passa a exibir: VARIAVEL (descrição da variável),
# quando a descrição existir no dicionário SAR.

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_mortalidade <- padronizar_falhas_com_dicionario_regras(
    falhas_mortalidade,
    "agregado_mortalidade",
    "16_validar_agregado_mortalidade.R"
  )
}
resumo_falhas_mortalidade <- falhas_mortalidade %>%
  group_by(variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), variavel)

if (nrow(resumo_falhas_mortalidade) == 0) {
  resumo_falhas_mortalidade <- data.frame(
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

falhas_por_gravidade <- falhas_mortalidade %>%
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
# 15. Salvar resultados em CSV
# ------------------------------------------------------------

arquivo_falhas_mortalidade <- file.path(
  pasta_falhas,
  paste0("falhas_agregado_mortalidade.csv")
)

arquivo_resumo_mortalidade <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_agregado_mortalidade.csv")
)

arquivo_html_mortalidade <- file.path(
  pasta_relatorios,
  paste0("relatorio_falhas_agregado_mortalidade.html")
)

write_csv2(falhas_mortalidade, arquivo_falhas_mortalidade)
write_csv2(resumo_falhas_mortalidade, arquivo_resumo_mortalidade)

# Atualizar e persistir a base de validação do módulo.
# Esta rotina usa a base de validação carregada do RDS, preserva as variáveis
# derivadas criadas pelo script 05 e grava somente:
# output_validacao_rgph4/bases_validacao/agregado_mortalidade_validacao.rds
agregado_mortalidade_validacao <- atualizar_base_com_falhas_modulo_local(agregado_mortalidade, falhas_mortalidade)
agregado_mortalidade <- agregado_mortalidade_validacao
bases[["agregado_mortalidade"]] <- agregado_mortalidade
gravar_base_validacao_modulo_local(agregado_mortalidade, "agregado_mortalidade")


# ------------------------------------------------------------
# 16. Gerar relatório HTML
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
falhas_mortalidade_html <- head(falhas_mortalidade, limite_linhas_html)

total_registros_mortalidade <- nrow(agregado_mortalidade)
total_falhas_mortalidade <- nrow(falhas_mortalidade)
total_tipos_falha <- nrow(resumo_falhas_mortalidade)
total_falhas_criticas <- sum(falhas_mortalidade$gravidade == "Crítica", na.rm = TRUE)

total_homens <- ifelse("MOA001" %in% names(agregado_mortalidade), sum(igual_codigo(agregado_mortalidade$MOA001, 1), na.rm = TRUE), NA)
total_mulheres <- ifelse("MOA001" %in% names(agregado_mortalidade), sum(igual_codigo(agregado_mortalidade$MOA001, 2), na.rm = TRUE), NA)
total_materna_universo <- ifelse(exists("universo_mortalidade_materna"), sum(universo_mortalidade_materna, na.rm = TRUE), NA)

html_mortalidade <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Falhas - Mortalidade</title>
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

<h1>Relatório de Falhas - Módulo Mortalidade</h1>
<p class='subtitulo'>Validação diária RGPH4 | Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_registros_mortalidade, "</div><div class='rotulo'>Registros analisados</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_mortalidade, "</div><div class='rotulo'>Falhas encontradas</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_criticas, "</div><div class='rotulo'>Falhas críticas</div></div>
  <div class='card alerta'><div class='numero'>", total_tipos_falha, "</div><div class='rotulo'>Tipos de falha</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_homens), "</div><div class='rotulo'>Homens falecidos</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_mulheres), "</div><div class='rotulo'>Mulheres falecidas</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_materna_universo), "</div><div class='rotulo'>Universo mortalidade materna</div></div>
</div>

<div class='nota'>
Este relatório verifica falhas que não deveriam passar pelo XML/CAPI no módulo de mortalidade: identificadores, vínculo com agregado, quantidade declarada versus registros detalhados, nome/apelido, sexo, idade, data de falecimento, período de referência, causa externa e mortalidade materna.
</div>

<h2>Resumo por gravidade</h2>
<table>
  <tr><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(falhas_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha por gravidade."), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Variável</th><th>Regra</th><th>Detalhe</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_mortalidade, c("variavel", "regra", "detalhe", "gravidade", "ocorrencias"), "Nenhuma falha encontrada para este módulo."), "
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
    <th>Falecido</th>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    falhas_mortalidade_html,
    c("id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "ALA000", "AFA000", "MOA000", "variavel", "regra", "detalhe", "gravidade"),
    "Nenhuma falha detalhada encontrada."
  ), "
</table>

<p class='rodape'>
CSV detalhado: ", escapar_html(arquivo_falhas_mortalidade), "<br>
CSV resumo: ", escapar_html(arquivo_resumo_mortalidade), "<br>
HTML: ", escapar_html(arquivo_html_mortalidade), "
</p>

</body>
</html>"
)

writeLines(html_mortalidade, arquivo_html_mortalidade, useBytes = TRUE)


# ------------------------------------------------------------
# 17. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Validação do módulo Mortalidade concluída\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Total de falhas registradas:", nrow(falhas_mortalidade), "\n")
  cat("Falhas detalhadas:", arquivo_falhas_mortalidade, "\n")
  cat("Resumo CSV:", arquivo_resumo_mortalidade, "\n")
  cat("Relatório HTML:", arquivo_html_mortalidade, "\n")
  cat("============================================================\n")
}
