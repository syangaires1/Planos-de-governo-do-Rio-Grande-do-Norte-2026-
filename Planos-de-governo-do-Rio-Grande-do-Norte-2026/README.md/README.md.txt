# Planos de Governo do Rio Grande do Norte (Eleições 2026)

Este repositório contém os scripts em R e a estrutura de processamento de dados utilizados para extrair, limpar e analisar os planos de governo das candidaturas ao Governo do Estado do Rio Grande do Norte nas eleições de 2026.

## 🎯 Objetivo do Projeto
Transformar documentos oficiais em formato PDF, disponibilizados pelo Tribunal Superior Eleitoral (TSE) via plataforma DivulgaCandContas, em bases de dados textuais estruturadas (em formato de sentences), adequadas para análise de conteúdo político e classificação temática (metodologia MARPOR  ManifestoBERTa).

## 📂 Estrutura do Repositório
 `dataraw` Armazena os arquivos PDF originais baixados do TSE.
 `dataprocessed` Contém as planilhas processadas e limpas prontas para análise.
 `scripts` Códigos em R numerados na ordem de execução.

## 🚀 Ordem de Execução dos Scripts
Para reproduzir o fluxo de trabalho completo, execute os scripts na seguinte sequência

1. `scripts01_extracao_ocr.R` Realiza a leitura dos PDFs originais. Utiliza extração direta de texto e, quando necessário (documentos escaneados), aplica Reconhecimento Ótico de Caracteres (OCR). Remove cabeçalhos recorrentes, rodapés, numeração de páginas, sumários e ruídos de OCR, estruturando o texto em unidades de análise.
2. `scripts02_analise_marpor.R` Gera estatísticas descritivas, análise de frequência de termos e formata a base final para codificação temática.

## 📦 Pacotes Necessários
Certifique-se de ter o R (versão = 4.2) instalado, juntamente com os seguintes pacotes

```r
install.packages(c(
  tidyverse,   # Manipulação e limpeza de dados (dplyr, stringr, tidyr)
  pdftools,    # Extração de texto de arquivos PDF
  tesseract,   # Motor de OCR para PDFs baseados em imagem
  writexl,     # Exportação das bases limpas para Excel (.xlsx)
  readxl,      # Leitura de planilhas
  tidytext,    # Tokenização e análise textual
  manifestoR   # Integração com a metodologia do Manifesto Project (MARPOR)
))
```
Nota Para usar o pacote `tesseract` em português, lembre-se de baixar o modelo de idioma executando `tesseracttesseract_download(por)` na primeira vez.

## 🔒 Ética e Privacidade (LGPD)
Os dados utilizados nesta pesquisa são documentos públicos oficiais submetidos à Justiça Eleitoral. Nenhuma informação pessoal sensível, credencial de acesso ou dado protegido pela Lei Geral de Proteção de Dados (LGPD) é armazenado neste repositório.


