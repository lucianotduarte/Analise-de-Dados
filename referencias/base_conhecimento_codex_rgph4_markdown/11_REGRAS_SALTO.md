# 11_REGRAS_SALTO.md – Regras de Salto


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Conceito de salto

Salto é uma regra de fluxo que determina se uma pergunta deve ser pulada ou apresentada. Diferente do universo, o salto descreve o caminho do questionário.

O universo de preenchimento de uma variável pode ser derivado dos saltos anteriores.

## 2. Diferença entre salto e universo

- **Universo**: condição sob a qual uma pergunta é aplicável.
- **Salto**: instrução de fluxo que leva a outra pergunta ou seção.

Exemplo:

```text
Se idade < 5, pular atividade econômica.
```

Universo da atividade econômica:

```sql
IDADE >= 5
```

## 3. Como identificar saltos

Nos XMLs, usar:

- regras de entrada;
- regras de salto/bypass;
- `qitem id`;
- condições associadas às respostas;
- comandos de navegação do fluxo.

O campo `qitem id` deve ser usado para interpretar corretamente a precedência das perguntas.

## 4. Como aplicar saltos em validação

Uma variável não preenchida só é falha se a pergunta deveria ter sido alcançada pelo fluxo.

Logo:

```text
falha = dependência de entrada verdadeira AND campo vazio
```

Preenchimento fora do universo:

```text
falha = dependência de entrada falsa AND campo preenchido
```

## 5. Sequência de atividade econômica

A sequência `IND0350`, `IND0361` a `IND0368` deve ser tratada como cadeia condicional.

Exemplo para `IND0364`:

```sql
STATUS = 1
AND INACOL = 0
AND IDADE >= 5
AND IND0350 = 2
AND IND0361 = 2
AND IND0362 = 2
AND IND0363 = 2
```

Falha de completude:

```sql
... dependência ...
AND IND0364 está nula ou em branco
```

Preenchimento fora do universo:

```sql
STATUS = 1
AND INACOL = 0
AND NOT (... dependência ...)
AND IND0364 está preenchida
```

## 6. Caso `IND0368`

`IND0368` deve ser preenchida quando todas as perguntas anteriores indicaram “Não”:

```sql
STATUS = 1
AND INACOL = 0
AND IDADE >= 5
AND IND0350 = 2
AND IND0361 = 2
AND IND0362 = 2
AND IND0363 = 2
AND IND0364 = 2
AND IND0365 = 2
AND IND0366 = 2
AND IND0367 = 2
```

## 7. Visitantes

As perguntas de visitantes `IND0163`, `IND0164`, `IND0165` dependem de:

```sql
IND0040 = 2 AND IND0050 = 1
```

com filtro geral `STATUS=1 AND INACOL=0`.

## 8. Fecundidade

As perguntas de fecundidade dependem de sexo e idade:

```sql
IND0030 = 2
AND IDADE_INDIVIDUO_EM_ANOS >= 12
```

e, para perguntas posteriores, de ter declarado filho nascido vivo:

```sql
IND0480 = 1
```

## 9. Casos especiais

### 9.1 Menores de 5 anos

Não devem ter atividade econômica preenchida se o fluxo manda pular, salvo se o desenho do questionário explicitamente capta trabalho infantil.

### 9.2 `STATUS = 4`

Não aplicar regras gerais de questionário completo. Deve ter tratamento específico de listagem preenchida e restante do questionário em branco.

## 10. Impacto nos scripts

Scripts de completude devem conter colunas:

```text
DEPENDENCIA_PREENCHIMENTO_VERIFICACAO
VARIAVEIS_PRECEDENTES
EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO
```

A regra não deve ser aplicada apenas por variável vazia sem avaliar o universo.
