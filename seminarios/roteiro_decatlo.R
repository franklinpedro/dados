# Análise fatorial do decatlo


# Os dados são os resultados de 41 decatletas em duas competições de 2004
# (Décastar e Jogos Olímpicos), nas 10 provas do decatlo. Alguns atletas
# aparecem nas duas competições; o nome em maiúsculas é o do Décastar.
#
# O objetivo é explicar as correlações entre as provas por poucas capacidades
# do atleta, que não medimos diretamente (os fatores). Queremos saber quantas
# capacidades há, dar um nome a cada uma e dar a cada atleta uma nota em cada
# capacidade. O modelo é X - mu = L F + epsilon, ou seja, R = L L' + Psi.


# 1. Dados

# O conjunto está no pacote FactoMineR; sem o pacote, use o CSV desta pasta.
data(decathlon, package = "FactoMineR")
dec <- decathlon
# dec <- read.csv("decatlo_2004.csv", row.names = 1)

X <- dec[, 1:10]
names(X) <- c("Corrida100", "Distancia", "Peso", "Altura", "Corrida400",
              "Barreiras", "Disco", "Vara", "Dardo", "Corrida1500")

# Nas corridas, tempo menor é melhor. Trocando o sinal, valor maior passa a
# ser desempenho melhor em todas as provas, e carga positiva quer dizer que
# a capacidade ajuda na prova.
corridas <- c("Corrida100", "Corrida400", "Barreiras", "Corrida1500")
X[corridas] <- -X[corridas]
n <- nrow(X)
p <- ncol(X)


# 2. Correlações

R <- cor(X)
round(R, 2)

# Há dois blocos. As corridas curtas e o salto em distância andam juntos
# (correlações de 0,51 a 0,60) e os arremessos também (peso e disco 0,62,
# peso e altura 0,49). Vara e 1500 m quase não se correlacionam com as
# outras provas; o 1500 m só com o 400 m. Já dá para esperar duas
# capacidades: velocidade e força.


# 3. Os dados servem para análise fatorial?

# Teste de esfericidade de Bartlett, com H0: R = I.
T_esf <- -(n - 1 - (2 * p + 5) / 6) * log(det(R))
gl <- p * (p - 1) / 2
c(T = T_esf, gl = gl, valor_p = pchisq(T_esf, gl, lower.tail = FALSE))

# T = 133 com 45 gl e p < 0,001: há correlação para explicar.

# KMO, que compara as correlações com as correlações parciais.
A <- solve(R)
Q <- -A / sqrt(outer(diag(A), diag(A)))
r2 <- sum(R[upper.tri(R)]^2)
q2 <- sum(Q[upper.tri(Q)]^2)
r2 / (r2 + q2)

# KMO = 0,60, medíocre na escala de Kaiser. Há estrutura comum, mas fraca,
# em boa parte porque temos só 41 atletas para 10 provas. Seguimos, tratando
# os resultados como exploratórios.


# 4. Número de fatores

autovalores <- eigen(R)$values
round(autovalores, 2)
round(cumsum(autovalores) / p, 2)
plot(autovalores, type = "b", pch = 19, xlab = "Componente", ylab = "Autovalor")
abline(h = 1, lty = 2)

# Teste de razão de verossimilhanças para m = 1, ..., 4 (H0: m fatores bastam).
for (m in 1:4) {
  aj <- factanal(X, factors = m)
  cat("m =", m, " qui-quadrado =", round(aj$STATISTIC, 1), " gl =", aj$dof,
      " valor-p =", round(aj$PVAL, 3), "\n")
}

# Quatro autovalores passam de 1 (3,27; 1,74; 1,40; 1,06), mas o teste já
# aceita 2 fatores a 5% (p = 0,074), e 1 fator é rejeitado (p = 0,001).
# Ficamos com m = 2 e depois conferimos m = 3.


# 5. Estimação e rotação

# Máxima verossimilhança com 2 fatores, rotação varimax e escores pelo
# método da regressão. O cutoff esconde as cargas menores que 0,3.
ajuste <- factanal(X, factors = 2, rotation = "varimax", scores = "regression")
print(ajuste$loadings, cutoff = 0.3, digits = 2)

# O fator 1 reúne 100 m (0,69), distância (0,76), 400 m (0,79) e barreiras
# (0,68): é a velocidade. O fator 2 reúne peso (0,94), disco (0,64), altura
# (0,49) e dardo (0,38): é a força. Juntos explicam 41% da variância das
# provas.

round(sort(1 - ajuste$uniquenesses, decreasing = TRUE), 2)

# Comunalidades: peso (0,90), 400 m (0,62) e distância (0,60) são bem
# explicados pelos dois fatores. Vara (0,01), 1500 m (0,07) e dardo (0,14)
# quase nada: vara e dardo dependem de técnica própria, e o 1500 m de outra
# capacidade, a resistência.


# 6. Ajuste

L <- ajuste$loadings
residuos <- R - (L %*% t(L) + diag(ajuste$uniquenesses))
round(residuos, 2)

# A maioria dos resíduos fica entre -0,10 e 0,10. Os maiores envolvem o
# 1500 m (com o 400 m, 0,26; com a vara, -0,26; com o dardo, 0,24): a
# ligação entre 400 m e 1500 m, que é resistência, fica sem explicação.


# 7. E com três fatores?

ajuste3 <- factanal(X, factors = 3, rotation = "varimax")
print(ajuste3$loadings, cutoff = 0.3, digits = 2)
round(ajuste3$uniquenesses, 3)

# O terceiro fator é só o 1500 m (carga 0,98), com especificidade 0,005.
# Um fator de uma prova só
# não é comum a nada, então ficamos com 2 fatores. Com mais provas de fundo,
# a resistência viraria um fator: no Wichern (Exemplo 9.6), com 280 atletas,
# ela aparece como quarto fator, ligando 1500 m e 400 m.


# 8. Escores

escores <- ajuste$scores
rownames(escores) <- rownames(dec)
colnames(escores) <- c("Velocidade", "Forca")

head(escores[order(-escores[, "Velocidade"]), ], 5)
head(escores[order(-escores[, "Forca"]), ], 5)

# Os mais rápidos são Karpov, Warners e Clay; os mais fortes, Sebrle,
# Karpov e Parkhomenko.

round(cor(escores, dec$Points), 2)

# A pontuação final tem correlação 0,77 com a velocidade e 0,58 com a força.

aggregate(escores, by = list(Competicao = dec$Competition), FUN = mean)

# Os atletas olímpicos têm média maior nas duas capacidades, principalmente
# em força.

plot(escores, pch = 19,
     col = ifelse(dec$Competition == "OlympicG", "tomato", "gray40"))
abline(h = 0, v = 0, lty = 3)
text(escores, rownames(escores), pos = 3, cex = 0.6)
legend("bottomright", c("Jogos Olímpicos", "Décastar"), pch = 19,
       col = c("tomato", "gray40"), bty = "n")

# No canto superior direito estão os atletas completos, como Sebrle (campeão
# olímpico) e Karpov. Drews é rápido e fraco nos arremessos; Parkhomenko é
# o contrário.


# Conclusão
#
# As 10 provas se resumem em duas capacidades, velocidade e força, e cada
# atleta ganhou uma nota em cada uma. Ficam de fora a vara e o dardo, que
# dependem de técnica, e o 1500 m, que depende de resistência. A amostra é
# pequena, o KMO é medíocre e com três fatores aparece um caso de Heywood,
# então a análise deve ser lida como exploratória.
