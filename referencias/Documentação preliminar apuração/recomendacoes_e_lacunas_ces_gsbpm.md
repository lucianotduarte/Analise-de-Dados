# Diretrizes Metodológicas: Recomendações da CES/UNECE e Resolução de Lacunas no GSBPM para o RGPH-4

**Status:** Homologado  
**Data:** 27/06/2026  
**Entidade:** Instituto Nacional de Estatística (INE) - Guiné-Bissau  
**Foco:** Engenharia de Crítica e Imputação de Microdados  

---

## 1. Introdução e Enquadramento Internacional

O tratamento de microdados do **Quarto Recenseamento Geral da População e Habitação (RGPH-4)** exige aderência estrita aos padrões internacionais de estatística oficial para garantir a transparência, a reprodutibilidade e a validação do censo por agências externas de financiamento e auditoria. 

Este documento estabelece a ponte técnica e metodológica entre:
1.  **As Recomendações da CES (Conference of European Statisticians / UNECE)** para as Rodadas de Censos de População e Habitação.
2.  **O Modelo GSBPM (Generic Statistical Business Process Model)**, concentrando-se especificamente na **Fase 5 (Processar)**.

Abaixo estão descritos o mapeamento de processos, as lacunas estruturais identificadas no desenho inicial do sistema e os mecanismos de mitigação computacional adotados em ambiente **R + MySQL**.

---

## 2. Matriz de Alinhamento GSBPM (Fase 5 - Processar)

Para impedir ações arbitrárias de manipulação de dados no console do servidor, cada rotina de programação em R foi mapeada dentro de um subprocesso estrito do GSBPM:

```text
[5.1 Integrar] ──> [5.2 Codificar] ──> [5.3 Validar] ──> [5.4 Imputar] ──> [5.5 Derivar] ──> [5.8 Finalizar]