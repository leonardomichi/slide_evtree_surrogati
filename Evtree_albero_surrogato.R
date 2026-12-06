#### evtree come born-again tree di una random forest
#### Grubinger, Zeileis & Pfeiffer (2011); Breiman & Shang (1996)
####
#### La random forest si usa comunque: la domanda e' quale albero piccolo
#### la riassume meglio. Due alberi surrogati, stimati sulle previsioni
#### OOB della forest con gli stessi vincoli:
####  - CART-BAT:   ricerca greedy, un taglio alla volta
####  - EVTREE-BAT: ricerca globale dell'albero (algoritmo evolutivo)
####
#### Misura: fidelity, cioe' accordo dell'albero con la forest
####  - fidelity OOB:  sulle unita' di stima, rispetto alle previsioni OOB
####                   della forest (le stesse su cui l'albero e' stimato)
####  - fidelity test: su unita' nuove, rispetto alle previsioni della
####                   forest (controllo: il riassunto vale anche fuori?)
####
#### Tre casi, 20 ripetizioni ciascuno (70% stima, 30% test):
####  - scacchiera: dati simulati, interazione pura tra x1 e x2
####  - Vehicle:    dati reali, classificazione in 4 classi
####  - Boston:     dati reali, regressione (prezzo delle case)

library(randomForest)
library(rpart)
library(evtree)
library(partykit)
library(mlbench)   # Vehicle
library(MASS)      # Boston

max.depth <- 4     # alberi piccoli, leggibili
min.bucket <- 10   # almeno 10 unita' per foglia
min.split <- 20


#### Un esempio: perche' la ricerca greedy puo' fallire
#### Scacchiera 2 x 2: nessun taglio, da solo, separa le due classi

set.seed(1)
X <- data.frame(x1 = runif(400), x2 = runif(400))
X$y <- factor(ifelse((X$x1 > 0.5) == (X$x2 > 0.5), "A", "B"))
plot(X$x1, X$x2, pch = 16, col = c("#45818e", "#c24450")[X$y], xlab = "x1", ylab = "x2")

# CART sceglie il primo taglio senza guardare quelli successivi
cart.es <- rpart(y ~ ., data = X, control = rpart.control(maxdepth = 2, minbucket = 10))
cart.es
mean(predict(cart.es, X, type = "class") == X$y)

# evtree valuta alberi interi
ev.es <- evtree(y ~ ., data = X, control = evtree.control(maxdepth = 2, minbucket = 10, seed = 1))
ev.es
plot(ev.es)
mean(predict(ev.es, X) == X$y)


#### Dati

# Scacchiera con rumore: la classe dipende da x1 e x2 solo insieme
# (interazione senza effetti principali), 8 variabili di solo rumore,
# 10% delle etichette scambiate
genera.scacchiera <- function(n) {
  X <- as.data.frame(matrix(runif(n * 10), n, 10))
  names(X) <- paste0("x", 1:10)
  y <- ifelse((X$x1 > 0.5) == (X$x2 > 0.5), "A", "B")
  scambia <- runif(n) < 0.1
  y[scambia] <- ifelse(y[scambia] == "A", "B", "A")
  X$y <- factor(y)
  X
}

# Vehicle: 846 sagome di veicoli (bus, opel, saab, van), 18 misure della forma
data(Vehicle)
names(Vehicle)[names(Vehicle) == "Class"] <- "y"

# Boston: 506 zone di Boston, prezzo mediano delle case (medv)
data(Boston)
names(Boston)[names(Boston) == "medv"] <- "y"


#### Ripetizioni

nsim <- 20
casi <- c("scacchiera", "Vehicle", "Boston")
modelli <- c("CART.BAT", "EVTREE.BAT")

# Fidelity: quota di previsioni uguali a quelle della forest
# (classificazione) oppure R^2 rispetto alle previsioni della forest
# (regressione)
fidelity <- function(p, rf.p) {
  if (is.numeric(rf.p)) 1 - sum((p - rf.p)^2) / sum((rf.p - mean(rf.p))^2)
  else mean(as.character(p) == as.character(rf.p))
}

risultati <- NULL

for (caso in casi) {
  for (i in 1:nsim) {

    set.seed(123 + i)
    if (caso == "scacchiera") dati <- genera.scacchiera(2000)
    if (caso == "Vehicle") dati <- Vehicle
    if (caso == "Boston") dati <- Boston
    n <- nrow(dati)
    regressione <- is.numeric(dati$y)

    id <- sample(n, floor(0.7 * n))
    train <- dati[id, ]
    test <- dati[-id, ]

    # Random forest e pseudo-risposta OOB: ogni unita' e' prevista dagli
    # alberi che non l'hanno usata (le previsioni sui dati di stima
    # riprodurrebbero quasi esattamente y)
    rf <- randomForest(y ~ ., data = train, ntree = 500)
    bat <- train
    bat$y <- rf$predicted
    rf.test <- predict(rf, newdata = test)

    # Alberi surrogati, stessi vincoli
    alberi <- list(
      CART.BAT = rpart(y ~ ., data = bat,
                       control = rpart.control(maxdepth = max.depth, minbucket = min.bucket,
                                               minsplit = min.split, cp = 0.01, xval = 0)),
      EVTREE.BAT = evtree(y ~ ., data = bat,
                          control = evtree.control(maxdepth = max.depth, minbucket = min.bucket,
                                                   minsplit = min.split, alpha = 1, ntrees = 100,
                                                   niterations = 10000, seed = 123 + i)))

    for (m in modelli) {
      if (regressione) tipo <- "vector" else tipo <- "class"
      if (inherits(alberi[[m]], "party")) tipo <- "response"
      p.bat <- predict(alberi[[m]], newdata = bat, type = tipo)     # unita' di stima
      p.test <- predict(alberi[[m]], newdata = test, type = tipo)   # unita' nuove
      if (inherits(alberi[[m]], "rpart")) foglie <- sum(alberi[[m]]$frame$var == "<leaf>")
      else foglie <- width(alberi[[m]])
      risultati <- rbind(risultati, data.frame(caso, replica = i, modello = m,
                                               fid.oob = fidelity(p.bat, bat$y),
                                               fid.test = fidelity(p.test, rf.test),
                                               foglie))
    }

    # Riferimento (solo classificazione): un albero senza tagli, che
    # prevede sempre la classe OOB piu' frequente
    if (!regressione) {
      banale <- names(which.max(table(bat$y)))
      risultati <- rbind(risultati, data.frame(caso, replica = i, modello = "Banale",
                                               fid.oob = fidelity(rep(banale, nrow(bat)), bat$y),
                                               fid.test = fidelity(rep(banale, nrow(test)), rf.test),
                                               foglie = 1))
    }
  }
  cat(caso, "fatto\n")
}


#### Sintesi

sintesi <- aggregate(cbind(fid.oob, fid.test, foglie) ~ caso + modello,
                     data = risultati, FUN = mean)
sintesi <- sintesi[order(match(sintesi$caso, casi),
                         match(sintesi$modello, c(modelli, "Banale"))), ]
sintesi[, 3:5] <- round(sintesi[, 3:5], 3)
rownames(sintesi) <- NULL
sintesi

# Confronto appaiato (stessa ripetizione, stessa forest):
# differenza EVTREE-BAT - CART-BAT, errore standard e ripetizioni vinte
confronto <- function(caso, misura) {
  a <- risultati[risultati$caso == caso & risultati$modello == "EVTREE.BAT", misura]
  b <- risultati[risultati$caso == caso & risultati$modello == "CART.BAT", misura]
  d <- a - b
  data.frame(caso, misura, media = round(mean(d), 3), se = round(sd(d) / sqrt(length(d)), 3),
             evtree.meglio = sum(d > 0), pari = sum(d == 0), cart.meglio = sum(d < 0))
}
appaiati <- NULL
for (caso in casi) {
  appaiati <- rbind(appaiati, confronto(caso, "fid.oob"), confronto(caso, "fid.test"),
                    confronto(caso, "foglie"))
}
appaiati


#### Grafici

# Ogni segmento e' una ripetizione: sale se EVTREE-BAT riassume meglio
# la forest della CART-BAT stimata sugli stessi dati
par(mfrow = c(2, 3))
for (misura in c("fid.oob", "fid.test")) {
  for (caso in casi) {
    a <- risultati[risultati$caso == caso & risultati$modello == "CART.BAT", misura]
    b <- risultati[risultati$caso == caso & risultati$modello == "EVTREE.BAT", misura]
    plot(NA, xlim = c(0.8, 2.2), ylim = range(a, b), xaxt = "n", xlab = "",
         ylab = misura, main = caso)
    axis(1, at = 1:2, labels = c("CART-BAT", "EVTREE-BAT"))
    segments(1, a, 2, b, col = ifelse(b > a, "#45818e", "#c24450"))
  }
}
par(mfrow = c(1, 1))

write.csv(risultati, "risultati_surrogati.csv", row.names = FALSE)
write.csv(sintesi, "sintesi_surrogati.csv", row.names = FALSE)
write.csv(appaiati, "confronti_surrogati.csv", row.names = FALSE)
