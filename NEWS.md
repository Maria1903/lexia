# Histórico de versões do Lexia

## Versão 1.6.0

- Pronta para publicação: licença GPL-3 (`LICENSE`), arquivo de citação (`CITATION.cff`), aviso de privacidade (`PRIVACIDADE.md`), guia de publicação (`PUBLICAR.md`) e script `publicar.R`, que gera o `manifest.json` exigido pelo Posit Connect Cloud.
- Modo servidor: ativado pela variável de ambiente `LEXIA_MODO=servidor` (ou detectado automaticamente no shinyapps.io e no Posit Connect). Nesse modo, o app mostra o aviso de privacidade na página inicial e no rodapé, e o limite de upload cai de 100 MB para 30 MB por arquivo (ajustável por `LEXIA_UPLOAD_MB`).
- A pasta de cache dos dicionários passa a usar a pasta temporária quando a pasta do usuário não pode ser gravada, como em alguns servidores.
- O rodapé mostra a licença e, se a variável `LEXIA_URL_CODIGO` estiver definida, um link para o código-fonte.
- `dependencias.R` lista os pacotes que o app carrega só quando precisa, para que a publicação os instale.
- O histórico de versões saiu do README e veio para este arquivo.

## Versão 1.5.11

- **Comparação palavras × emojis com zonas neutras ajustáveis.** Há um limiar para o índice das palavras e outro para o sentimento dos emojis, ambos com padrão 0,1, como antes. Ao mexer nos limiares, a comparação muda na hora, e o gráfico mostra as zonas neutras como faixas cinza.
- **Explicação no app e no relatório:** a regra usada, a contagem de documentos que concordam, discordam ou ficam neutros, e o viés positivo do Emoji Sentiment Ranking, com o sentimento médio dos emojis do próprio corpus e quantos casos de discordância têm palavras negativas e emojis positivos. Também fica dito que "possível ironia" é uma hipótese para orientar a leitura, não uma detecção.

## Versão 1.5.10

- **Janela de co-ocorrência medida no texto original (padrão).** As stopwords e os termos excluídos passam a deixar lacunas, e a janela de 5 corresponde a 5 palavras do texto lido. Pontuação, números, símbolos e URLs não contam na distância.
- A opção "Só entre palavras de conteúdo" mantém o cálculo até a 1.5.9, em que as palavras removidas são ignoradas e a janela alcança trechos maiores. Com n-gramas, só essa opção se aplica, e o app avisa.
- O resumo da rede, o relatório e o script R dizem qual distância foi usada. O pré-processamento guarda uma versão dos tokens com lacunas (`prep$tokens_lacunas`).

## Versão 1.5.9

- **Medidas de associação na rede de co-ocorrência.** O campo "Peso das ligações" oferece: contagem bruta (padrão, como antes), Jaccard, Dice, informação mútua pontual (PMI, só valores positivos) e PMI normalizada (NPMI).
  - No contexto "documento", as frequências são contagens de documentos. No contexto "janela", são ocorrências de palavras.
  - O mínimo de co-ocorrências continua valendo para a contagem bruta, o que protege a PMI de pares raros. As ligações guardam as duas informações: o peso e as co-ocorrências, que aparecem no tooltip e no GraphML.
- **Comunidades reprodutíveis.** A semente é fixada antes do Louvain (campo "Semente das comunidades", padrão 123), e a mesma rede passa a gerar sempre as mesmas comunidades, no app e no script.
- **Modularidade Q exibida** no resumo da rede e no relatório, com uma leitura: abaixo de 0,3, fraca; de 0,3 a 0,5, moderada; de 0,5 em diante, nítida.

## Versão 1.5.8

- **NRC Emotion Intensity e NRC VAD: média documentada e base de cálculo visível.** O valor de cada documento continua sendo a média das intensidades das palavras do léxico encontradas, como recomendam Mohammad (2023) e Teodorescu e Mohammad (2023).
  - A tabela ganha, para cada dimensão, a coluna "(n)", com o número de ocorrências de palavras do léxico que entraram na média.
  - Documentos com menos palavras do léxico que o mínimo escolhido (padrão 10) em alguma dimensão são sinalizados no app e no relatório, porque suas médias são instáveis. Nesses casos, convém comparar grupos.
- **Intensidade mínima ajustável no NRC Emotion Intensity** (padrão 0, que usa todas as palavras). Com um corte de 0,33 a 0,5, só as palavras mais fortes de cada emoção entram na média, o que melhorou as medidas em Teodorescu e Mohammad (2023). O corte não se aplica ao NRC VAD, cujas dimensões vão de um polo a outro.
- O relatório e o script R registram o limiar e o mínimo usados.

## Versão 1.5.7

- **Só o Lexicoder (LSD2015) exige corpus detectado como inglês.** AFINN, Bing, Loughran-McDonald, NRC Intensity e NRC VAD voltam a aparecer sempre que o idioma escolhido for o inglês, como antes da 1.5.6.
- **Negações do Lexicoder tratadas**, como recomendam Young e Soroka (2012) e a documentação do quanteda. A opção "Tratar negações (recomendado)" vem marcada na aba Sentimento.
  - Positivas = ocorrências de `positive` − ocorrências de `neg_positive` (ex.: "not good" anula o "good").
  - Negativas = ocorrências de `negative` − ocorrências de `neg_negative` (ex.: "not bad" anula o "bad").
  - A tabela por documento ganha as colunas "Positivas negadas" e "Negativas negadas". Na tabela de palavras, as expressões negadas aparecem com o sinal do desconto, e a soma das contribuições continua igual ao saldo.
- **Expressões de várias palavras do LSD2015** (74 negativas, como "at odds", e 84 positivas, como "big heart*") passam a ser reconhecidas. Antes, a busca era feita palavra por palavra e elas nunca eram encontradas.
- O script R reproduz o cálculo com `tokens_lookup()`, com ou sem negação, conforme a opção usada no app.

## Versão 1.5.6

- **Léxicos de polaridade e de intensidade tratados separadamente.**
  - **Polaridade** (OpLexicon, SentiLex, Lexicoder, Bing, Loughran-McDonald; pesos -1, 0 e +1): positivas e negativas são contagens, e o índice é (P − N) / (P + N).
  - **Intensidade** (AFINN, de -5 a +5, e léxicos próprios com pesos graduados): positivas e negativas são somas de intensidade, o índice ponderado é saldo / (soma das intensidades), e há duas colunas novas, palavras do léxico encontradas e intensidade média.
  - O tipo do léxico próprio é detectado pelos pesos. O NRC Emotion Intensity passa a ser resumido pela média de intensidade das palavras encontradas, como o NRC VAD, e não mais por soma por 100 palavras.
- **Lematização (UDPipe)** como terceira opção de "Redução das palavras" no pré-processamento.
  - Na primeira vez, o modelo do idioma é baixado. Para pt, en, es e fr, os modelos permitem uso comercial; para it e de, só há modelos não comerciais. A licença é mostrada antes do aceite.
  - O SentiLex-PT passa a acompanhar essa escolha: com lematização, usa a versão de lemas (pacote lexiconPT) sobre o texto lematizado; sem lematização, usa a versão de formas flexionadas (SentiLex-flex-PT02.txt, licença CC BY). Como ela não vem no lexiconPT, o arquivo é enviado uma vez na aba Sentimento e fica guardado no computador.
- **Dicionários só para inglês** (Lexicoder, AFINN, Bing, Loughran-McDonald, NRC Intensity e VAD) só aparecem quando a detecção automática indica que o corpus está em inglês, mesmo que o idioma tenha sido escolhido manualmente. *(Na 1.5.7, essa regra ficou só para o Lexicoder.)*
- Novo pacote: `udpipe` (já incluído no `instalar.R`).

## Versão 1.5.5

- Aba Frequência, três leituras do TF-IDF:
  - **TF-IDF somado** (sem metadado): o rótulo deixa de ser "frequência". Uma nota explica que o TF-IDF de cada termo em cada documento é somado no corpus, o que equivale à frequência total × IDF, e que essa soma não diz qual documento o termo caracteriza.
  - **TF-IDF entre grupos** (com metadado): os textos de cada grupo são tratados como um único documento, e o TF-IDF mostra o que caracteriza cada grupo em relação aos outros. A tabela informa em quantos documentos do grupo o termo aparece.
  - **TF-IDF por documento** (nova): os termos mais característicos de cada documento. O gráfico mostra até 12 documentos escolhidos, e a tabela e o CSV trazem todos.
- O relatório e o script reprodutível acompanham a medida escolhida e incluem a nota explicativa.

## Versão 1.5.4

- Lei de Zipf: nova opção para estimar o expoente por máxima verossimilhança, pelo método de Clauset, Shalizi e Newman (2009, *SIAM Review*, 51(4), 661-703). O método ajusta uma lei de potência discreta às frequências das palavras, escolhe o limiar xmin pelo teste de Kolmogorov-Smirnov e informa α, o erro-padrão, xmin, o tamanho da cauda, a distância KS e o expoente de Zipf equivalente, s = 1/(α − 1). A regressão (MQO) continua no gráfico, para comparação. A implementação usa apenas o R base, sem pacotes novos, e foi testada com dados simulados de expoente conhecido (`validacao/testar_zipf_mv.R`).

## Versão 1.5.3

- MATTR (aba Análise lexical → Riqueza lexical):
  - A janela deixou de ser escolhida automaticamente a partir do tamanho dos documentos. O padrão agora é fixo, de 50 palavras, e pode ser ajustado na aba. Assim, o mesmo documento tem sempre o mesmo MATTR, e análises diferentes ficam comparáveis.
  - Quando há documentos menores que a janela, a aba avisa quantos ficaram sem valor.
  - A janela usada aparece na tabela, no gráfico, no relatório e no script reprodutível.

## Versão 1.5.2

- Legibilidade de Flesch:
  - **Sílabas:** a contagem agora segue as regras de hiato e ditongo do português (po-e-ta, di-a, ci-ên-cia, his-tó-ria, á-gua, qua-tro, ra-iz, cons-ti-tu-i-ção). Numa lista de 211 palavras anotadas à mão, o acerto subiu de 65% para 98%. Numa amostra do corpus de exemplo, o erro no índice caiu de +7,2 para +0,4 ponto.
  - **Frases:** o ponto de abreviações (Dr., Min., Rel., fls., p., art.…) e de iniciais de nomes (Maria C. Santos) deixa de ser contado como fim de frase. A aba Legibilidade aceita abreviações extras.
- Nova pasta `validacao/`, com a lista de referência, os resultados e um script para validar a contagem de sílabas no seu próprio corpus.

## Versão 1.5.1

- Aba Análise lexical → Documentos: todas as estatísticas por documento (palavras, tipos, frases, tamanho médio, sílabas, Flesch e proporção de hapax) passam a usar a mesma base de palavras, sem pontuação, números, símbolos e URLs, independentemente das opções do pré-processamento. Antes, "tipos" e "proporção de hapax" vinham da base do pré-processamento, e as URLs contavam como palavras (inclusive no Flesch).
- Nota explicativa na aba sobre a diferença em relação ao TTR da aba Riqueza lexical.

## Versão 1.5.0

- A tabela "Efeito de cada etapa da limpeza" (aba Análise lexical) agora é registrada pelo próprio pré-processamento, depois de cada passo. Antes, ela refazia a limpeza por conta própria e ignorava a opção de emojis e a segunda passada de stopwords após a remoção de acentos, de modo que essas diferenças apareciam na última linha como se fossem efeito dos cortes de frequência.
- O rótulo da etapa de limpeza de caracteres passa a refletir as opções realmente escolhidas (e o tratamento dado aos emojis).
- A constante de versão exibida no app, no relatório e no script reprodutível foi corrigida (estava como 1.0.0).

