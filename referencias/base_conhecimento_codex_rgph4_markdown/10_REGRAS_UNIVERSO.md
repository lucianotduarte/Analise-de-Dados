# 10_REGRAS_UNIVERSO.md – Regras de Universo


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Conceito de universo

O universo é a condição que define se uma variável ou pergunta deve ser avaliada/preenchida para determinado registro.

Uma variável só deve ser considerada como não resposta quando:

```text
o registro pertence ao universo da variável
E a variável está nula ou em branco
```

Se o registro não pertence ao universo, o campo em branco pode representar `não se aplica`, não erro.

## 2. Universo versus salto

Universo define aplicabilidade. Salto define o fluxo que leva ou não a uma pergunta.

Exemplo:

```text
IND0163 é obrigatória apenas para visitantes.
Universo: STATUS=1 AND INACOL=0 AND IND0040=2 AND IND0050=1.
```

Se a pessoa não é visitante, a variável não deve ser exigida.

## 3. Interpretação nos XMLs

Foi discutido que os XMLs contêm regras de entrada, saltos, bypass e `qitem id`. A varredura dos XMLs deve:

- ler condições de entrada;
- ler saltos e bypass;
- respeitar `qitem id` para identificar fluxo real;
- construir expressão candidata de universo;
- simplificar expressões;
- descartar `TRUE` quando houver outra condição efetiva;
- manter `VISITA != 1` quando for parte do fluxo.

## 4. Tratamento de TRUE

Foi encontrado problema na leitura de regras, por exemplo para `IND0220`, onde o script gerou:

```text
regras_entrada_xml = TRUE
regras_salto_bypass_xml = TRUE || ([VISITA] n.eq 1)
expressao_universo_candidata = !(TRUE || (VISITA == 1))
```

Isso estava errado. A decisão foi:

- `TRUE` não deve dominar a expressão quando há condições reais.
- Se houver outra condição de universo, descartar `TRUE` redundante.
- Não construir negações absurdas como `!(TRUE || condição)`.

## 5. Tratamento de VISITA

Foi decidido que `VISITA != 1` deve ser mantida quando faz parte da regra real de entrada/salto. Exemplo de universo correto discutido:

```r
(IDADE >= 3) & (IND0220 == 2) & (VISITA != 1)
```

## 6. Conversão XML para R

A conversão deve gerar expressões R avaliáveis. Exemplos:

```text
[IDADE] gte 3 → IDADE >= 3
[IND0220] eq 2 → IND0220 == 2
[VISITA] neq 1 → VISITA != 1
```

Para missing em R:

```r
is.na(VAR) | trimws(as.character(VAR)) == ""
```

## 7. Conversão XML para SQL

Em SQL/MySQL:

```sql
VAR IS NULL OR TRIM(CAST(VAR AS CHAR)) = ''
```

Comparações:

```sql
TRIM(CAST(VAR AS CHAR)) = '2'
CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
```

## 8. Regras específicas discutidas

### 8.1 Visitantes

```sql
STATUS = 1
AND INACOL = 0
AND IND0040 = 2
AND IND0050 = 1
```

Variáveis: `IND0163`, `IND0164`, `IND0165`.

### 8.2 Atividade econômica

`IND0350` é exigida para pessoas de 5 anos ou mais em alojamentos particulares.

```sql
STATUS = 1
AND INACOL = 0
AND IDADE_INDIVIDUO_EM_ANOS >= 5
```

### 8.3 Fecundidade

```sql
STATUS = 1
AND INACOL = 0
AND IND0030 = 2
AND IDADE_INDIVIDUO_EM_ANOS >= 12
```

### 8.4 Coletivos

```sql
STATUS = 1
AND INACOL = 1
```

Para variáveis `INU`.

## 9. Casos problemáticos

- Variáveis com regra gerada apenas como comentário `/* ... */` devem ser interpretadas.
- `TRUE` em expressão de XML pode gerar universo inválido se não simplificado.
- `VISITA` não pode ser eliminado se for condição real.
- Regras de coletivos não devem passar pelo agregado.
- Cálculo de missing deve considerar universo antes de contar não preenchido.

## 10. Regra geral para completude

```sql
[dependência de preenchimento]
AND (
  VARIAVEL IS NULL
  OR TRIM(CAST(VARIAVEL AS CHAR)) = ''
)
```

A expressão de falha deve sempre ser a dependência + teste de vazio/nulo.
