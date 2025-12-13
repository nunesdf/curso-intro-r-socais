## O que cada seção faz?


## 1. Carrega o tidyverse para manipulação de dados
library(tidyverse)

## 2. Define o diretório de trabalho onde estão os arquivos de dados
setwd("~/Documentos/Dados/")

## 3. Cria/lê dados de pesquisa sociológica e transforma Sexo em fator
d <- data.frame(
  Nome = paste0("Pessoa_", 1:100),
  Sexo = sample(c(0, 1), 100, replace = TRUE),
  Renda = round(runif(100, 1000, 10000)),
  Alienacao1 = sample(0:27, 100, replace = TRUE),
  Alienacao2 = sample(0:27, 100, replace = TRUE),
  Partic1 = sample(0:100, 100, replace = TRUE),
  Partic2 = sample(0:100, 100, replace = TRUE),
  Escolaridade = sample(1:5, 100, replace = TRUE)
) %>%
  mutate(Sexo = factor(Sexo, labels = c("Masculino", "Feminino")))

## 4. Mostra estatísticas resumidas de todas as variáveis
summary(d)

## 5. Calcula média e desvio padrão de Alienacao por Sexo
d %>%
  group_by(Sexo) %>%
  summarize(
    Alien = mean(Alienacao1, na.rm = TRUE),
    AlienDP = sd(Alienacao1, na.rm = TRUE)
  )

## 6. Transforma os dados de formato largo para longo
d2 <- d %>%
  select(Nome, Sexo, Renda, Alienacao1, Alienacao2, Partic1, Partic2) %>%
  as.data.frame() %>%
  reshape(
    varying = list(c("Alienacao1", "Alienacao2"), c("Partic1", "Partic2")),
    direction = "long",
    v.names = c("Alienacao", "Partic"),
    timevar = "Onda",
    idvar = "Nome"
  ) %>%
  arrange(Nome, Onda)

## 7. Mostra a coluna Nome do data frame
d2$Nome

## 8. Multiplica o código numérico de Sexo por 3
as.numeric(d2$Sexo) * 3

## 9.
## Você só quer aqueles que tiveram altos scores de Alienação em ambas as ondas.
## Como você faria subset dos seus dados para analisar apenas esses indivíduos?

## 10.
## Você quer analisar rapidamente a distribuição da variável Participação em ambas as ondas.
## Quais são algumas maneiras que você poderia visualizar isso?
