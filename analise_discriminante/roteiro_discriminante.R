# Análise discriminante: salmão e íris

library(MASS)
library(ggplot2)


# Parte 1. Salmão: dois grupos (Wichern, Exemplo 11.8)
# anéis de crescimento na escama: fase de água doce e fase marinha

salmao <- read.csv("salmao.csv")

table(salmao$origem)

aggregate(cbind(agua_doce, marinho) ~ origem, data = salmao, FUN = mean)

ggplot(salmao, aes(x = agua_doce, y = marinho, col = origem)) +
  geom_point() +
  theme_minimal()

ajuste_s <- lda(origem ~ agua_doce + marinho, data = salmao)
ajuste_s

x <- predict(ajuste_s)$x
tapply(x, salmao$origem, mean)

table(real = salmao$origem, previsto = predict(ajuste_s)$class)

cv_s <- lda(origem ~ agua_doce + marinho, data = salmao, CV = TRUE)

fora_s <- table(real = salmao$origem, previsto = cv_s$class)

fora_s

mean(cv_s$class != salmao$origem)

prop.table(fora_s, 1)

# erro total 7%, mas Alasca erra 12% e Canadá 2%

plot(ajuste_s)

cv_sq <- qda(origem ~ agua_doce + marinho, data = salmao, CV = TRUE)
table(real = salmao$origem, previsto = cv_sq$class)

# quadrática erra 8 (5 e 3): não melhora o total e estima mais parâmetros

cv_p <- lda(origem ~ agua_doce + marinho, data = salmao, prior = c(0.8, 0.2), CV = TRUE)

table(real = salmao$origem, previsto = cv_p$class)