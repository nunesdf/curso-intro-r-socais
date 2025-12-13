###############
## Funções ##
###############

## Quais são os elementos para escrever uma função nomeada?

## O que o código a seguir faz?
coisa <- list()
for (i in 1:10) {
  coisa[[i]] <- mean(dados[, i])
}

## E esta linha de código?
coisa <- lapply(dados, mean)


#############
## ggplot2 ##
#############

## Vamos praticar com ggplot2 :)
## Dê uma olhada no conjunto de dados de pesquisa sociológica (longo ou largo) e pense em como você
## poderia apresentar os dados de forma informativa. Então responda estas perguntas:
## 1. Que tipo de gráfico você quer fazer?
## 2. Como os dados precisam estar para preparar para este gráfico
##    (i.e., em qual formato precisam estar)?
## 3. Qual código R você usaria para fazê-lo?

## Como você esperaria que este gráfico parecesse?
ggplot(dados_resumo, aes(
  x = onda, y = media,
  group = sexo,
  fill = sexo,
  color = sexo
)) +
  geom_bar(stat = "identity") +
  geom_errorbar(aes(ymin = media - ep, ymax = media + ep))
