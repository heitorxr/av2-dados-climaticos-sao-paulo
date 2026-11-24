# Dados Climaticos em Cidades de São Paulo

Projeto da AV2 de Visualização de Dados: um dashboard interativo para explorar observações meteorológicas de aeroportos que representam São Paulo, Guarulhos, Campinas e São José dos Campos.

Os dados vêm de boletins METAR disponibilizados pela NOAA/AWC e pelo histórico do Iowa Environmental Mesonet (IEM).

## Funcionalidades

- Filtros por cidade, período e variável.
- Séries horárias e médias diárias de temperatura, umidade relativa derivada e velocidade do vento.
- Comparação de medianas, quartis e médias por turno.
- Associação entre temperatura e umidade pela correlação de Spearman.
- Exportação do recorte em CSV e dos gráficos em PNG.

Desenvolvido em **R**, com **Shiny, bslib, tidyverse e ggplot2**.

## Trabalho anterior

[AV1 — Visualização de dados](https://github.com/heitorxr/av1-visualizacao-simepar)
