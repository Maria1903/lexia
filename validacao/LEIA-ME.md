# Validação da legibilidade (Lexia 1.5.2)

Arquivos desta pasta:

- `validar_silabas.R`: script de validação. Com a pasta `lexia` como diretório de trabalho, rode `source("validacao/validar_silabas.R")`.
- `palavras_referencia.csv`: 211 palavras do português com a contagem de sílabas anotada à mão. A anotação segue a divisão silábica ortográfica, em que ditongos crescentes finais átonos contam como uma sílaba (his-tó-ria, á-gua).
- `resultado_referencia_v151_v152.csv`: comparação da contagem antiga (1.5.1) e da nova (1.5.2) com essa lista.
- `exemplo_amostra_preenchida.csv`: 200 ocorrências sorteadas do corpus de exemplo e contadas à mão.

## Resultados

| Teste | Versão 1.5.1 | Versão 1.5.2 |
|---|---|---|
| Lista de referência (211 palavras): acerto | 65,4% | 98,1% |
| Lista de referência: erro médio (sílabas/palavra) | −0,355 | −0,009 |
| Amostra do corpus de exemplo (200 ocorrências): acerto | 91,5% | 99,5% |
| Amostra: efeito do erro no índice de Flesch | +7,2 pontos | +0,4 ponto |

Palavras em que a nova regra ainda erra: Coimbra, reunir, reunião, saiu.

## Como validar no seu corpus

1. Gere a amostra: `gerar_amostra("caminho/do/corpus.csv", "nome_da_coluna_de_texto")`.
2. Abra `validacao/amostra_para_contar.csv` no Excel ou no LibreOffice, preencha a coluna `silabas_manual` e salve no mesmo formato.
3. Calcule o resultado: `avaliar_amostra()`.

O script informa o acerto, o viés em sílabas por palavra e quantos pontos esse viés desloca o índice de Flesch.
