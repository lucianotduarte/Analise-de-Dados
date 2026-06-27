# REGRAS_EXTRAIDAS_XML.md – Extração e Interpretação de Regras dos XMLs


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Objetivo

Documentar o conhecimento sobre leitura dos XMLs dos questionários do RGPH4 para extração de regras de universo, saltos, bypass e preenchimento.

## 2. Problema central

Os XMLs contêm lógica de fluxo do questionário, mas a conversão direta pode gerar expressões incorretas se não forem tratados:

```text
TRUE redundante
VISITA
qitem id
saltos de bypass
condições aninhadas
negações indevidas
```

## 3. Campos relevantes no XML

A extração deve observar:

```text
question
var
qitem id
regras de entrada
regras de salto
bypass
condições de resposta
```

## 4. Interpretação de `question`

A coluna `question` deve vir exatamente do dicionário/XML, pois corresponde ao que aparece na aplicação e manual.

Exemplo:

```text
IND0364 → question = IN-81.04
```

Nunca substituir por forma genérica como `IN-81 / item IND0364` quando o dicionário contém `IN-81.04`.

## 5. Universos candidatos

Cada variável deve ter uma expressão de dependência de preenchimento:

```text
DEPENDENCIA_PREENCHIMENTO_VERIFICACAO
```

A expressão de falha é:

```text
dependência verdadeira AND variável vazia/nula
```

## 6. Tratamento de TRUE

Problema encontrado:

```text
regras_entrada_xml = TRUE
regras_salto_bypass_xml = TRUE || ([VISITA] n.eq 1)
expressao_universo_candidata = !(TRUE || (VISITA == 1))
```

Essa expressão estava errada.

Decisão:

- Se `TRUE` aparece junto com condição real, não deve dominar a expressão.
- Descartar `TRUE` redundante quando houver outra regra.
- Evitar negação de `TRUE || condição`.

## 7. Tratamento de VISITA

`VISITA != 1` deve ser preservado quando faz parte do universo.

Exemplo correto discutido:

```r
(IDADE >= 3) & (IND0220 == 2) & (VISITA != 1)
```

## 8. Conversão de operadores

### XML para R

```text
.eq  → ==
.n.eq → !=
gte → >=
lte → <=
gt  → >
lt  → <
AND → &
OR  → |
```

### XML/SQL para MySQL

```sql
VAR IS NULL OR TRIM(CAST(VAR AS CHAR)) = ''
```

### SQL para data.table

SQL não é diretamente entendido por data.table. Exemplo SQL:

```sql
STATUS = 1 AND TRIM(CAST(AFF001 AS TEXT)) = '2' AND EXISTS (...)
```

Não pode ser convertido automaticamente para `data.table` se contiver `EXISTS`. Regras com subconsulta devem ser aplicadas no SQL.

## 9. Regras com comentários

Foram encontradas expressões incompletas com comentários:

```sql
STATUS = 1 AND /* regra conforme descrição: EDA003=2 exige preenchimento de EDA003B. */
```

Decisão: interpretar o comentário usando descrição e mensagem, gerando:

```sql
STATUS = 1
AND TRIM(CAST(EDA003 AS CHAR)) = '2'
AND (
  EDA003B IS NULL
  OR TRIM(CAST(EDA003B AS CHAR)) = ''
)
```

## 10. qitem id

O `qitem id` deve ser usado para ordenar e interpretar a precedência das perguntas. Sem isso, o script pode inferir regras de universo erradas.

## 11. Variáveis sem salto anterior

Perguntas sem condição de entrada anterior são obrigatórias universais do módulo, salvo se forem metadados, derivadas ou campos de sistema.

Exemplo:

```text
AF-01 é aplicada a todos os agregados.
```

Regra:

```sql
STATUS = 1 AND AFA001 está vazia/nula
```

## 12. Variáveis condicionais

Perguntas dependentes de resposta anterior devem ter dependência explícita.

Exemplo:

```sql
STATUS = 1
AND INACOL = 0
AND IND0040 = 2
AND IND0050 = 1
```

para variáveis de visitantes.

## 13. Preenchimento fora do universo

Além da completude, deve haver regra inversa:

```text
se dependência falsa e variável preenchida → preenchimento fora do universo
```

## 14. Impacto nos scripts

- Script 20b deve ser revisado para usar `qitem id`.
- Script 20c deve criar dicionário de plausibilidade com universos corretos.
- Script 21 deve aplicar recodificação apenas considerando universos corretos.
- Catálogo final deve trazer expressão técnica e literal.
- Aplicação final deve usar SQL no servidor sempre que possível.

## 15. Exemplos reais

### IND0163

```sql
STATUS = 1
AND INACOL = 0
AND IND0040 = 2
AND IND0050 = 1
AND IND0163 está vazia/nula
```

### IND0368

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
AND IND0368 está vazia/nula
```

### IN-113 / fecundidade

```sql
STATUS = 1
AND INACOL = 0
AND IND0030 = 2
AND IDADE >= 12
AND IND0480 = 1
AND IND0511 ou IND0512 está vazio/nulo
```

## 16. Recomendação final para agentes de código

Nunca gerar regra de missing sem:

1. confirmar módulo;
2. aplicar `STATUS = 1`;
3. aplicar `INACOL` quando tabela for indivíduo;
4. aplicar dependência de salto/universo;
5. testar nulo/branco;
6. registrar falha sem corrigir valor.
