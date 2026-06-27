# 12_REGRAS_PLAUSIBILIDADE.md – Plausibilidade, Consistência e Distribuições


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Estrutura do dicionário de regras

O catálogo final de regras possui colunas para:

```text
ID_REGRA
MODULO
TABELA
VARIAVEL_TECNICA
QUESTION
DESCRICAO
TIPO_REGRA
DEPENDENCIA_PREENCHIMENTO_VERIFICACAO
VARIAVEIS_PRECEDENTES
EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO
EXPRESSAO_LOGICA_LITERAL
MENSAGEM_CAMPO_SUPERVISAO
ACAO_RECOMENDADA
CRITICIDADE
```

## 2. Tipos de plausibilidade

### 2.1 Valor inválido

Valor fora dos códigos do dicionário.

### 2.2 Consistência lógica

Combinação impossível.

Exemplo:

```text
Filhos ainda vivos > total de filhos nascidos vivos.
```

### 2.3 Combinação suspeita

Possível, mas pouco provável.

Exemplo:

```text
Mulher de 20 a 24 anos com mais de 5 filhos nascidos vivos.
```

### 2.4 Alerta operacional

Exemplo:

```text
DR com percentual elevado de alojamentos vazios.
```

### 2.5 Integridade relacional

Exemplo:

```text
Indivíduo sem agregado correspondente.
```

## 3. Regras derivadas e indicadores

Indicadores discutidos:

```text
AFB001 total de pessoas
Taxa de pessoas por agregado
Razão de masculinidade
Distribuições etárias
Pessoas por DR
Agregados por DR
Média de pessoas por agregado
```

## 4. Distribuições numéricas

Foi decidido produzir histogramas e boxplots apenas para variáveis numéricas selecionadas, não para todas indiscriminadamente. A lista foi restringida pelo usuário.

Também foi acrescentada pirâmide etária com base em `IDADE_INDIVIDUO_EM_ANOS`.

Regra para pirâmide:

- usar somente sexo `1` e `2`;
- excluir não declarado/branco;
- padrão adotado: homens à esquerda, mulheres à direita.

## 5. Regras espaciais

Foi discutido que mapas de calor não devem refletir apenas volume populacional. Em áreas de capital, centroides próximos e distritos densos podem distorcer a visualização. A lógica deve permitir identificar concentração de diferenças independentemente do volume populacional.

## 6. Alertas de alojamentos vazios

Regra operacional:

```text
Selecionar DRs com mais de 4% de alojamentos vazios.
Dentro desses DRs, listar alojamentos com ALA003 = 2.
```

Mensagem:

```text
Verifique se realmente não há ninguém residindo. Se ocupado e morador está ausente, deixe nota informativa.
```

## 7. Cartografia versus enumeração

Foi planejada regra para:

- alojamento sem agregado na enumeração;
- pessoas na cartografia;
- DR com média de moradores por agregado menor na enumeração que na cartografia.

A implementação ficou pendente da chave confirmada com Raphael.

## 8. Limites e cercas

Memória de regras existentes:

```text
CIG21 = 1,05
CIG22–CIG26 = 1,10
LICIG05 = população 0–4
LICIG06 = população 60+
LICIG15 = LICIG05
LICIG16 = LICIG06
```

Também foram discutidos IQR, MAD, erro relativo e limites por região/milieu.

## 9. Regras de combinações suspeitas

Exemplo validado:

```sql
STATUS = 1
AND INACOL = 0
AND IND0030 = 2
AND IDADE BETWEEN 20 AND 24
AND IND0490 > 5
```

Classificação:

```text
Tipo: Combinação suspeita / plausibilidade
Ação: Verificar no terreno
Criticidade: 3
```

## 10. Catálogo de regras

Foi gerado catálogo completo com 308 regras consolidadas e depois versões filtradas. A planilha validada inclui exemplos de todos os tipos de regra e deve ser fonte oficial para aplicação.
