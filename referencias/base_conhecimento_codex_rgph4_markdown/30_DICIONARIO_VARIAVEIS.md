# 30_DICIONARIO_VARIAVEIS.md – Dicionário, Recodificação e Tipos


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Papel do dicionário original

Todas as regras devem se basear no dicionário original. O dicionário contém:

```text
id
modulo
variavel
descricao
tamanho
tipo
question
categorias/códigos
labels
```

A coluna `question` é fundamental porque representa o identificador visível no app e no manual do AR.

## 2. Tipos de variáveis

### 2.1 Numéricas

Variáveis numéricas devem permitir checagens de faixa, valores extremos, histogramas, boxplots e cálculos.

### 2.2 Categóricas

Categóricas possuem códigos válidos no dicionário. Devem ter validação de valor inválido.

### 2.3 Alfanuméricas

Campos texto, identificadores, códigos com zeros à esquerda e especificações abertas. Devem ser tratados como texto.

## 3. Não resposta

Decisão adotada:

- Não resposta só é marcada quando o registro pertence ao universo da variável.
- Campo aplicável e em branco/nulo é não resposta.

Para numéricas:

```text
não resposta = -9 / -99 / -999 / -9999, conforme tamanho
```

Para alfanuméricas:

```text
não resposta = 99 / 999 / 9999, conforme tamanho
```

## 4. Não se aplica

Não se aplica ocorre quando o universo não é atendido ou o salto pulou a variável. Decisão:

```text
não se aplica / inválidos = manter valor original na base bruta
```

Não recodificar indiscriminadamente campos fora do universo sem análise.

## 5. Regras especiais de recodificação

### Numéricas

```text
Não resposta = -9, -99, -999, -9999
Não se aplica/inválidos = manter original
```

### Alfanuméricas

```text
Categóricas com zeros à esquerda.
Texto aberto deve ser mantido.
Mínimo 2 posições.
Não resposta = 99, 999, 9999.
Se houver colisão com código válido, acrescentar uma posição.
Não se aplica/inválidos = manter original.
```

## 6. Labels de variáveis e categorias

Foi decidido manter funções específicas para aplicar:

1. labels das variáveis;
2. labels/categorias dos valores.

HTMLs e gráficos devem usar essas funções para exibir descrições e categorias corretamente.

## 7. Variáveis abertas

Foi criado script para frequências de variáveis texto abertas, com índice HTML separado. Variáveis incluídas:

```text
EDA002A, EDA002B, EDA003A, EDA003B, EDA004A,
ALB002A, ALB003A, ALB004A, ALB005A, ALB008A, ALB010A, ALB012A,
ALA007,
AFC004A, AFC005A, AFC006A,
EMA005, EMA006, EMA008A,
IND0060A, IND0101, IND0114, IND0115, IND0141,
IND0161, IND0162, IND0164, IND0165, IND0167, IND0168,
IND0171, IND0181, IND0191, IND0201, IND0211,
IND0230, IND0231, IND0232, IND0233, IND0234, IND0235, IND0236, IND0237, IND0238,
IND0257, IND0267, IND0271, IND0371, IND0400, IND0410,
IND0470, IND0471, IND0471A, IND0472, IND0473,
RE02,
INU000, INU004, INU009A, INU010A, INU010B,
INU020, INU021, INU022, INU023, INU024, INU025, INU026, INU027, INU027X,
INU061, INU062, INU063, INU064
```

## 8. Identificadores

IDs nunca devem ser tratados como numéricos.

Exemplo:

```text
0111007100600101507001
```

Deve ser filtrado com aspas:

```sql
WHERE ID IN ('0111007100600101507001')
```

## 9. SQL e valores vazios

Em SQL, para testar campo vazio/nulo:

```sql
CAMPO IS NULL OR TRIM(CAST(CAMPO AS CHAR)) = ''
```

Quando performance for crítica e o tipo for conhecido, evitar `CAST`.

## 10. Diferença entre NULL e branco

Foi discutido que bancos SQL podem diferenciar:

```text
NULL = ausência de valor no banco
'' = string vazia
'   ' = espaços
```

Após ler para R, ainda é possível identificar `NA` versus string vazia se a leitura preservar isso, mas a melhor investigação é no momento da consulta SQL.

## 11. Frequência e histogramas

Variáveis numéricas selecionadas devem ter histogramas e boxplots. A pirâmide etária deve usar `IDADE_INDIVIDUO_EM_ANOS`, sexo 1 e 2 apenas, homens à esquerda.

## 12. Catálogo de regras

O catálogo final de regras deve trazer `question`, `descricao`, expressões técnicas e literais, ação e criticidade.
