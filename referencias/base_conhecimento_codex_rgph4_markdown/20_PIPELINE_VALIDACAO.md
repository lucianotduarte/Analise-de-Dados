# 20_PIPELINE_VALIDACAO.md – Pipeline de Validação e Plausibilidade


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Visão geral

O pipeline de validação/plausibilidade discutido inclui scripts numerados de 20 a 27, além de scripts de dashboard Shiny, listagens HTML e aplicações de regras SQL.

Fluxo central:

```text
20 / 20b / 20c / 20d
  ↓
21
  ↓
22 / 22b
  ↓
23 / 24 / 24b / 25 / 25b / 26 / 27
```

## 2. Script 20

### Objetivo

Preparar/ler regras iniciais, dicionários e insumos dos XMLs.

### Entradas

- XMLs dos módulos;
- dicionário original;
- arquivos auxiliares de labels;
- regras extraídas de scripts anteriores.

### Saídas

- objetos intermediários de regras;
- dicionário consolidado;
- bases de varredura.

## 3. Script 20b

### Objetivo

Varredura dos XMLs para identificar regras candidatas, universos, saltos e bypass.

### Decisões importantes

- Deve considerar `INACOL = 1` para descartar coletivos quando o questionário for de particular.
- Deve levar em conta que regras de indivíduo diferem entre alojamento comum e coletivo.
- Deve usar `qitem id` para interpretar corretamente fluxos de saltos.
- Deve distinguir não resposta de não se aplica.
- Deve corrigir interpretação de `TRUE` e `VISITA`.

### Entradas

- XML de indivíduo;
- XMLs dos demais módulos;
- dicionário.

### Saídas

- regras candidatas de universo;
- varreduras por módulo;
- arquivos RDS/CSV de revisão.

## 4. Script 20c

### Objetivo

Criar dicionário de plausibilidade e regras aplicáveis.

### Lógica utilizada

- Incorporar tipos e tamanhos do dicionário original.
- Construir regras de codificação.
- Classificar variáveis por tipo.
- Identificar códigos válidos.
- Gerar expressões de preenchimento.

### Decisões metodológicas

- As regras devem se basear no dicionário original.
- Não resposta deve ser tratada apenas quando universo atendido.
- Valores inválidos ou fora do universo devem ser preservados em base bruta.

### Saídas

```text
dicionario_plausibilidade.rds
regras_codificacao_plausibilidade.rds
```

## 5. Script 20d

### Objetivo

Preparar versão final das regras de codificação/plausibilidade para aplicação no Script 21.

### Saídas

```text
01_regras_e_dicionarios/regras_codificacao_plausibilidade.rds
01_regras_e_dicionarios/dicionario_plausibilidade.rds
```

## 6. Script 21

### Objetivo

Preparar bases válidas/plausibilidade e recodificadas.

### Entradas

```text
regras_codificacao_plausibilidade.rds
dicionario_plausibilidade.rds
bases de validação por módulo
```

### Saídas observadas

```text
base_validos_plausibilidade.rds
base_validos_plausibilidade.csv
base_validos_plausibilidade.xlsx
bases_recodificadas/
relatorio_preparacao_base_validos_plausibilidade.xlsx
```

### Mensagem observada

O script concluiu com sucesso e processou módulos:

```text
agregado
individuo
mortalidade
emigracao_internacional
edificio
alojamento
```

### Ajuste conhecido

Aviso `cur_data()` deprecated em dplyr 1.1.0; usar `pick()` futuramente.

## 7. Script 22

### Objetivo

Criar indicadores derivados e bases analíticas após preparação de válidos.

### Decisões

- Preservar nomes fixos de saída.
- Não acrescentar `id_execucao_plausibilidade` aos nomes dos arquivos.

## 8. Script 22b

### Objetivo

Criar derivadas adicionais e ajustes de indicadores.

### Decisão

Remover referência a `id_execucao_plausibilidade` para não criar gráficos por dia/hora.

## 9. Script 23

### Objetivo

Relatórios de plausibilidade e validações por variável/módulo.

## 10. Script 24

### Objetivo

Frequências, índices HTML e gráficos.

### Decisões

- Incluir descrição no índice das variáveis.
- Corrigir descrição que repetia nome da variável.
- Restringir histogramas/boxplots a lista definida pelo usuário.
- Gerar pirâmide etária.
- Homens à esquerda e mulheres à direita.

## 11. Script 24b

### Objetivo

Relatórios/documentos univariados.

### Decisão

Não acrescentar `id_execucao_plausibilidade` aos nomes dos outputs.

## 12. Script 25

### Objetivo

Detectar combinações estranhas/suspeitas.

### Exemplos

- Mulher jovem com número elevado de filhos.
- Inconsistências entre fecundidade e idade.
- Sequência de atividade econômica incompatível.

## 13. Script 25b

### Objetivo

Parte adicional de combinações estranhas.

## 14. Script 26

### Objetivo

Relatórios consolidados e/ou índices finais.

## 15. Script 27

### Objetivo

Fechamento do pipeline de relatórios.

## 16. Dashboard Shiny de qualidade

Foi analisado e dividido em scripts. Decisões:

- Aplicar regras somente quando `STATUS = 1`.
- Em indivíduo, aplicar `INACOL = 0` para particulares.
- Descartar variáveis `INU...` dos scripts voltados a particulares.
- Aplicar `IND0040 = 1` para população residente em análises que exigem residentes.
- Corrigir cálculo de completude: `n_missing` e `n_preenchido` devem ser proporções/quantidades coerentes.
- Variáveis `IND0164`, `IND0163`, `IND0165` aplicam-se somente a visitantes: `IND0040 = 2 AND IND0050 = 1`.
- Corrigir erros de `round` e `if` por valores não escalares/NA.

## 17. Aplicação de regras final

Foram consideradas três arquiteturas:

1. `sqldf`: simples, mas lenta e consome memória.
2. `data.table`: eficiente localmente, mas difícil para regras com `EXISTS` SQL.
3. SQL no MySQL: preferida para grandes bases e notebook com pouca memória.

Decisão final recomendada:

```text
Processar regras diretamente no MySQL com SELECT/UNION ALL/GROUP_CONCAT.
R apenas envia a consulta e recebe falhas/resumos.
```

## 18. Dependências completas

```text
XML + dicionário original
  → 20b varredura XML
  → 20c dicionário plausibilidade
  → 20d regras codificação
  → 21 bases válidas/recodificadas
  → 22/22b derivadas
  → 23-27 relatórios
  → Catálogo de regras final
  → Aplicação SQL/data.table
  → Bases marcadas + falhas detalhadas
```
