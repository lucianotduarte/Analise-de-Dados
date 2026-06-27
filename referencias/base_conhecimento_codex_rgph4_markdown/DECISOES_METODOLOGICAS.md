# DECISOES_METODOLOGICAS.md – Registro das Decisões Tomadas


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## Decisão 1 – Aplicar regras inicialmente apenas para STATUS = 1

- **Contexto:** Todas as tabelas têm coluna `STATUS`.
- **Problema:** Regras aplicadas a questionários incompletos gerariam falsos missing.
- **Alternativas:** aplicar a todos os registros; aplicar somente aos completos; tratar cada status desde o início.
- **Decisão final:** aplicar inicialmente apenas a `STATUS = 1`.
- **Justificativa:** questionários completos/finalizados são o universo apropriado para validação de completude. Status 0, 2, 3 e 4 serão tratados posteriormente.

## Decisão 2 – Separar indivíduo particular e coletivo por INACOL

- **Contexto:** A tabela `individuo` contém registros de particulares e coletivos.
- **Problema:** Regras de `IND` e `INU` têm universos distintos.
- **Decisão final:** `IND...` usar `STATUS=1 AND INACOL=0`; `INU...` usar `STATUS=1 AND INACOL=1`.
- **Justificativa:** evita aplicar regras de questionário particular em coletivos e vice-versa.

## Decisão 3 – Coletivos não passam pela tabela agregado no join

- **Contexto:** Diagnóstico mostrou 4225 de 4275 indivíduos coletivos sem agregado.
- **Problema:** Join `individuo → agregado → alojamento` falhava para coletivos.
- **Decisão final:** para `INACOL=1`, usar `individuo → alojamento → edificio`.
- **Justificativa:** indivíduos em coletivos são ligados diretamente ao alojamento coletivo.

## Decisão 4 – IDs devem ser tratados como texto

- **Contexto:** IDs longos têm zeros à esquerda e podem exceder precisão numérica.
- **Problema:** filtros sem aspas e conversão numérica podem alterar valores.
- **Decisão final:** manter IDs como texto em R e SQL.
- **Justificativa:** preservar integridade das chaves.

## Decisão 5 – Não usar ID_PONTO como chave universal

- **Contexto:** `ID_PONTO` identifica edifício/ponto.
- **Problema:** múltiplos alojamentos/agregados no mesmo ponto geram multiplicação indevida.
- **Decisão final:** usar chaves hierárquicas derivadas do ID e chaves específicas de cada tabela.
- **Justificativa:** respeitar cardinalidade da hierarquia.

## Decisão 6 – Criar chaves derivadas antes dos joins

- **Contexto:** `individuo` não tem `id_agregado` nem `id_alojamento` separados.
- **Decisão final:** derivar substrings do `ID` do indivíduo.
- **Justificativa:** simplifica joins e reduz erro.

## Decisão 7 – Mensagem de falha deve usar question do dicionário

- **Contexto:** `question` aparece no app/manual.
- **Problema:** mensagens com apenas nome técnico dificultam trabalho de campo.
- **Decisão final:** usar `[question] ([descrição]) [problema]`.
- **Justificativa:** facilita localização da pergunta pelo AR/supervisor.

## Decisão 8 – Adicionar expressão lógica literal no catálogo

- **Contexto:** Expressões técnicas SQL podem ser difíceis para validação metodológica.
- **Decisão final:** criar coluna com explicação em linguagem natural.
- **Justificativa:** melhora auditoria e comunicação com equipe não programadora.

## Decisão 9 – Adicionar ação recomendada e criticidade

- **Contexto:** Regras exigem tratamentos diferentes.
- **Decisão final:** incluir `ACAO_RECOMENDADA` e `CRITICIDADE`.
- **Justificativa:** orienta campo, gabinete e priorização.

## Decisão 10 – Escala de criticidade 1 a 5

- **Decisão final:** 5 crítica máxima; 4 alta; 3 média; 2 baixa; 1 informativa.
- **Justificativa:** classificação simples e operacional.

## Decisão 11 – Sexo, idade, relação de parentesco e condição de residência são criticidade 5

- **Contexto:** variáveis estruturais para indicadores demográficos.
- **Decisão final:** não preenchimento é criticidade máxima.
- **Justificativa:** comprometem a validade do questionário.

## Decisão 12 – Catálogo de regras com ID AAA99999

- **Decisão final:** `EDI00001`, `ALO00001`, `AGR00001`, `IND00001`, `INU00001`, etc.
- **Justificativa:** ordenação e rastreabilidade.

## Decisão 13 – Interpretar comentários `/* ... */` em expressões

- **Contexto:** planilhas tinham expressões como `STATUS=1 AND /* regra conforme descrição */`.
- **Decisão final:** transformar comentários em lógica operacional usando descrição e mensagem.
- **Justificativa:** expressões finais precisam ser executáveis.

## Decisão 14 – Regras devem registrar falhas sem corrigir

- **Decisão final:** preservar valores originais e criar colunas de marcação.
- **Justificativa:** tratamento auditável e reversível.

## Decisão 15 – Produzir tabela longa de falhas

- **Decisão final:** uma linha por falha além da base marcada.
- **Justificativa:** facilita auditoria, resumos e análise por regra.

## Decisão 16 – Processamento pesado deve ocorrer no MySQL

- **Contexto:** notebook com pouca memória e banco remoto.
- **Decisão final:** usar SQL no servidor; R apenas envia consulta e recebe resultados.
- **Justificativa:** melhor performance e menor uso de memória local.

## Decisão 17 – Evitar sqldf para grandes bases

- **Contexto:** `sqldf` copia dataframes para SQLite temporário.
- **Decisão final:** usar `DBI + RMariaDB` para grandes volumes.
- **Justificativa:** processamento no servidor e sem cópia local.

## Decisão 18 – Para protótipos pequenos, sqldf é aceitável

- **Decisão final:** permitido para testes e joins pequenos.
- **Justificativa:** simplicidade durante exploração.

## Decisão 19 – Para regras com EXISTS, manter SQL

- **Contexto:** `data.table` não interpreta subconsultas SQL.
- **Decisão final:** regras transversais com `EXISTS`, `SELECT`, `JOIN` devem ser aplicadas no SQL.
- **Justificativa:** naturalidade e performance no banco.

## Decisão 20 – Aplicar regras via UNION ALL

- **Decisão final:** cada regra vira um `SELECT`, todas unidas por `UNION ALL`.
- **Justificativa:** eficiente, auditável e compatível com acesso leitura.

## Decisão 21 – Não usar CREATE/INSERT se usuário tem só leitura

- **Decisão final:** gerar apenas consultas `SELECT`.
- **Justificativa:** respeita permissões do banco.

## Decisão 22 – Variáveis visitantes dependem de IND0040=2 e IND0050=1

- **Decisão final:** `IND0163`, `IND0164`, `IND0165` só no universo de visitantes.
- **Justificativa:** corrigir cálculo de missing.

## Decisão 23 – Atividade econômica considera ocupação ampla

- **Decisão final:** ocupado se `IND0350=1` ou `IND0361...IND0368=1` ou `IND0370<=8`.
- **Justificativa:** corrigir regra E-02 e força de trabalho.

## Decisão 24 – Pirâmide etária deve ter homens à esquerda

- **Decisão final:** filtrar sexo 1 e 2; homens à esquerda, mulheres à direita.
- **Justificativa:** padrão usual de pirâmides etárias.

## Decisão 25 – Alojamentos vazios com DR > 4% entram em listagem de campo

- **Decisão final:** usar `ALA003=2` e DR com percentual elevado.
- **Justificativa:** identificar risco de erro operacional/subcobertura.

## Decisão 26 – Listagens HTML por DR com layout para celular

- **Decisão final:** usar cartões, não tabelas largas.
- **Justificativa:** uso em terreno via celular.

## Decisão 27 – Frequências de variáveis abertas devem ter índice HTML separado

- **Decisão final:** criar relatório próprio para textos abertos.
- **Justificativa:** análise qualitativa e padronização de respostas abertas.

## Decisão 28 – No app Shiny de atendimento, não carregar tabela inteira

- **Decisão final:** consulta por nome executada diretamente no MySQL.
- **Justificativa:** segurança, desempenho e memória.

## Decisão 29 – HTML de coletivos deve quebrar por COD_DR e alojamento

- **Decisão final:** relatório com `INU000`, `INU004`, `INU005`, `ALA007`, `ALA006`, `ALA005`.
- **Justificativa:** revisão organizada dos coletivos.

## Decisão 30 – Dicionário é fonte oficial para question e descrições

- **Decisão final:** nunca reconstruir `question` manualmente quando o dicionário tem o valor.
- **Justificativa:** manter consistência com app/manual.
