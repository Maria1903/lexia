# Como publicar o Lexia

São duas publicações independentes, e dá para fazer uma sem a outra:

- **A. Código para baixar:** um repositório público no GitHub (com DOI pelo Zenodo, opcional).
- **B. App online:** o Posit Connect Cloud roda o Lexia no navegador, a partir do repositório do GitHub.

> **Antes de tornar o código público,** confirme com o NIT da universidade se há algum pedido de proteção a fazer antes (por exemplo, o registro de programa de computador no INPI). Depois de publicado, o código é de conhecimento público.

---

## Passo 0: gerar o manifest.json (no seu computador)

O servidor precisa saber quais pacotes instalar. No RStudio, com a pasta do Lexia aberta como diretório de trabalho:

```r
source("instalar.R")   # se ainda não instalou os pacotes
source("publicar.R")   # cria o arquivo manifest.json
```

Rode o app uma vez antes (`shiny::runApp()`) para conferir que tudo funciona com os pacotes instalados. Sempre que atualizar pacotes ou o código, rode `source("publicar.R")` de novo e envie o novo `manifest.json`.

## A. GitHub (código para baixar)

Não é preciso usar a linha de comando: tudo pode ser feito pelo site.

1. Crie uma conta em https://github.com (se ainda não tiver).
2. Clique em **New repository**. Nome sugerido: `lexia`. Marque **Public**. Não marque a opção de criar README nem licença, porque eles já vêm na pasta.
3. Na página do repositório vazio, clique em **uploading an existing file** e arraste **o conteúdo** da pasta `lexia` (não a pasta em si), incluindo o `manifest.json` gerado no passo 0. Clique em **Commit changes**.
   - Arquivos que começam com ponto (como `.gitignore`) podem ficar ocultos no seu sistema; se não aparecerem, não tem problema.
4. Edite o `CITATION.cff` no próprio site (ícone de lápis) para incluir o seu ORCID e o endereço do repositório.
5. Crie uma versão para download: no repositório, clique em **Releases → Create a new release**, use a etiqueta `v1.6.0` e publique. O GitHub gera automaticamente o .zip do código.

### DOI pelo Zenodo (opcional, recomendado para citação)

1. Entre em https://zenodo.org com a conta do GitHub.
2. Em **GitHub** (menu do usuário), ative o repositório `lexia`.
3. Crie a release do passo 5 **depois** de ativar: o Zenodo arquiva a versão e gera um DOI. Cada nova release ganha um DOI próprio.

## B. Posit Connect Cloud (app online)

No plano gratuito, o repositório precisa ser público. O plano gratuito permite até 5 apps, com 4 GB de memória.

1. Entre em https://connect.posit.cloud com a conta do GitHub.
2. Clique em **Publish → Shiny**, escolha o repositório `lexia`, o ramo `main` e o arquivo principal `app.R`.
3. Em **Advanced settings → Variables**, crie:
   - `LEXIA_MODO` = `servidor` (liga o aviso de privacidade e o limite de upload de 30 MB);
   - `LEXIA_URL_CODIGO` = endereço do repositório no GitHub (mostra o link "código-fonte" no rodapé);
   - opcional: `LEXIA_UPLOAD_MB` = outro limite de upload, em MB.
4. Clique em **Publish**. A primeira publicação demora, porque o servidor instala todos os pacotes.
5. Copie o endereço do app e coloque-o no `README.md` (linha "Usar online").

Com **Automatically publish on push** ligado, cada atualização enviada ao GitHub republica o app.

### Alternativa sem GitHub

No RStudio, o botão azul **Publish** (ao lado de "Run App") publica direto no Connect Cloud ou no shinyapps.io, sem repositório. Nesse caso, ninguém consegue baixar o código, e o `LEXIA_MODO` precisa ser configurado no painel do serviço.

## Depois de publicar: o que testar

- Carregar o corpus de exemplo e rodar as abas 2 a 11.
- Lematização (baixa o modelo UDPipe no primeiro uso) e um dicionário com termos de uso (NRC ou AFINN).
- Gerar o relatório em HTML e Word. O PDF precisa de LaTeX no servidor e pode não funcionar online.
- Enviar um PDF (o pacote `pdftools` depende de bibliotecas do sistema).

Se algo falhar só online, o registro de erros fica em **Logs**, na página do app no Connect Cloud.
