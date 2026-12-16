# Lexia: análise de texto como dado

**Autoria:** Prof.ª Dr.ª Maria do Carmo Soares de Lima
**DOI:** https://doi.org/10.5281/zenodo.25262292
**Versão:** 1.6.0 · **Licença:** GPL-3

O Lexia é um aplicativo em R Shiny que transforma documentos em dados (decisões judiciais, discursos, notícias, entrevistas) e roda análises clássicas de *text as data* sem que a pessoa usuária precise programar.

- **Usar online, sem instalar:** _(endereço da versão online)_
- **Histórico de versões:** [NEWS.md](NEWS.md)
- **Como citar:** veja [CITATION.cff](CITATION.cff) ou o botão "Cite this repository" no GitHub.

## O que a versão 1 faz

| Etapa | Recursos |
|---|---|
| 1. Dados | Planilha CSV/Excel (com metadados), PDF, DOCX, ODT, TXT, texto colado, páginas web (URL), corpus de exemplo. Detecção automática de idioma. |
| 2. Pré-processamento | Minúsculas, pontuação, números, símbolos, URLs, acentos, stopwords (Snowball) e lista própria com curingas, stemming ou lematização (UDPipe), n-gramas de 1 a 3, frequência mínima e palavra-no-contexto (KWIC). |
| 3. Análise lexical | Esparsidade e curva de esparsidade, efeito de cada etapa da limpeza, estatísticas por documento, riqueza lexical (TTR, Guiraud, Herdan, Yule K, MATTR, MTLD), hapax legomena, legibilidade de Flesch em português, leis de Zipf e Heaps, colocações (com opção de unir expressões), palavras-chave por grupo (keyness) e dispersão. |
| 4. Frequência | Contagem, TF-IDF somado ou entre grupos e TF-IDF por documento; barras ou nuvem de palavras; comparação por metadado. |
| 5. Sentimento e emoções | Polaridade: OpLexicon 3.0, SentiLex-PT, Lexicoder LSD2015, AFINN, Bing, Loughran-McDonald ou léxico próprio. Emoções: NRC EmoLex (8 emoções, em português, inglês, espanhol, francês, italiano e alemão), NRC Emotion Intensity e NRC VAD. |
| 6. Tópicos | LDA (VEM ou Gibbs), termos por tópico, proporções por documento e por metadado. |
| 7. Similaridade | Cosseno (com ou sem TF-IDF), mapa de calor, pares mais parecidos. |
| 8. Escalonamento | Wordfish (o usuário orienta o eixo) e Wordscores (o usuário define as referências; reescalonamento LBG opcional). |
| 9. Redes | Co-ocorrência de palavras (documento ou janela), bigramas, documentos semelhantes, menções e hashtags (com ou sem autor) e metadado–termo; pesos por contagem ou medida de associação (Jaccard, Dice, PMI, NPMI); rede interativa, comunidades (Louvain, com modularidade Q), centralidade e exportação para o Gephi (GraphML). |
| 10. Emojis | Ranking de emojis, sentimento (Emoji Sentiment Ranking, CC BY-SA 4.0), emoções (EmoTag1200, arquivo enviado pelo usuário) e comparação entre o tom das palavras e dos emojis. No pré-processamento, emojis podem ser removidos, mantidos ou convertidos em palavras (nomes oficiais Unicode CLDR). |
| 11. Relatório | HTML, Word ou PDF; script R reprodutível; pacote .zip com corpus, script e tabelas. |

## Como rodar no seu computador

1. Instale o R (≥ 4.1) e, se quiser, o RStudio.
2. Abra esta pasta como diretório de trabalho e rode uma vez:
   ```r
   source("instalar.R")
   ```
3. Abra o app:
   ```r
   shiny::runApp()
   ```

> No Linux, o pacote `topicmodels` precisa da biblioteca GSL (`sudo apt install libgsl-dev`), e o `pdftools` precisa da `libpoppler-cpp-dev`.

## Como publicar online

O passo a passo está em [PUBLICAR.md](PUBLICAR.md). Em resumo: o código vai para um repositório público no GitHub, o `publicar.R` gera o `manifest.json` e o Posit Connect Cloud publica o app a partir do repositório.

## Dicionários com termos de uso

NRC EmoLex, NRC Emotion Intensity, NRC VAD, AFINN, Bing e Loughran-McDonald **não vêm dentro do Lexia**. Na primeira vez que um deles é escolhido, o app mostra os termos de uso; só depois do aceite ele baixa o arquivo da fonte oficial e o guarda no computador. Os dicionários do NRC e o Loughran-McDonald são gratuitos para pesquisa e ensino; o uso comercial exige licença dos autores. O relatório cita automaticamente o dicionário usado.

Se o download automático do NRC falhar, baixe o pacote .zip na página oficial (https://saifmohammad.com/WebPages/NRC-Emotion-Lexicon.htm) e envie-o pelo campo "arquivo do NRC" na aba Sentimento. Se um dicionário do pacote `textdata` não baixar, rode no console, por exemplo, `textdata::lexicon_afinn()`, responda 1 para aceitar a licença e tente de novo no app.

## Estrutura

```
lexia/
├── app.R                 # interface e servidor principal
├── instalar.R            # instalação dos pacotes
├── publicar.R            # gera o manifest.json para a publicação online
├── dependencias.R        # lista de pacotes para a publicação (nunca é executado)
├── LICENSE, CITATION.cff, NEWS.md, PRIVACIDADE.md, PUBLICAR.md
├── R/
│   ├── utils.R           # constantes, leitura de dados, apoio
│   ├── analises.R        # funções de análise (sem interface)
│   ├── lexicos.R         # catálogo e download dos dicionários
│   ├── redes.R           # construção e métricas das redes
│   ├── lematizacao.R     # lematização com UDPipe
│   ├── lexical.R         # análise lexical (esparsidade, riqueza, Zipf, Heaps…)
│   ├── emojis.R          # extração, nomes, sentimento e emoções dos emojis
│   ├── graficos.R        # gráficos usados no app e no relatório
│   ├── script.R          # gerador do script R reprodutível
│   ├── inicio.R          # página inicial
│   └── mod_*.R           # um módulo Shiny por aba
├── relatorio/relatorio.Rmd
├── validacao/            # testes de sílabas e do estimador de Zipf
└── dados/exemplo.csv     # 10 discursos fictícios para teste
```

Cada análise está em um módulo independente (`mod_*.R`), e a lógica fica separada da interface (`analises.R`). Para incluir uma análise nova, crie um módulo e registre-o no `app.R`.

## Roteiro da versão 2

- Leitura de imagens e PDFs escaneados (OCR, com `tesseract`)
- STM com metadados (`stm`)
- Sentimento com modelos de IA (transformers), no modo local
- Comportamento conforme o ambiente: no modo online, os recursos pesados ficam desligados
- Curva de Heaps com média de várias ordens aleatórias dos documentos

## Referências

Benoit, K. et al. (2018). quanteda: An R package for the quantitative analysis of textual data. *JOSS*.
Blei, D.; Ng, A.; Jordan, M. (2003). Latent Dirichlet Allocation. *JMLR*.
Clauset, A.; Shalizi, C. R.; Newman, M. E. J. (2009). Power-law distributions in empirical data. *SIAM Review*, 51(4), 661-703.
Laver, M.; Benoit, K.; Garry, J. (2003). Extracting policy positions from political texts using words as data. *APSR*.
Slapin, J.; Proksch, S.-O. (2008). A scaling model for estimating time-series party positions from texts. *AJPS*.
Souza, M. et al. (2012). OpLexicon: a sentiment lexicon for Portuguese.
Silva, M. J.; Carvalho, P.; Sarmento, L. (2012). Building a sentiment lexicon for social judgement mining (SentiLex-PT).


## Privacidade

Na versão online, os textos enviados são processados só durante a sessão e não são guardados. Para documentos sigilosos ou com dados pessoais sensíveis, use o Lexia no seu computador. Detalhes em [PRIVACIDADE.md](PRIVACIDADE.md).

## Dicionários e modelos de terceiros

O Lexia não distribui os dicionários de sentimento nem os modelos de lematização: eles são baixados da fonte oficial no primeiro uso, depois que a pessoa usuária aceita os termos de cada um. Vários deles (NRC EmoLex, NRC Emotion Intensity, NRC VAD, Loughran-McDonald e os modelos UDPipe de italiano e alemão) só podem ser usados sem fins comerciais. O SentiLex-flex-PT02 (CC BY) é enviado pela própria pessoa usuária.

## Licença

Lexia é software livre, distribuído sob a GNU General Public License, versão 3 (arquivo [LICENSE](LICENSE)). Você pode usar, estudar, modificar e redistribuir o código, desde que as versões modificadas também sejam distribuídas sob a GPL-3 e mantenham a indicação de autoria.

Copyright (C) 2026 Maria do Carmo Soares de Lima
