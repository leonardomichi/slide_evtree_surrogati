# Prepara le figure (fig/) e i numeri (numeri.tex) per le slide.
# Legge i risultati di Evtree_albero_surrogato.R (risultati_surrogati.csv)
# senza rieseguire le ripetizioni; solo la prima ripetizione della scacchiera
# viene rifatta, con gli stessi passi e lo stesso seme, per il grafico delle
# classi previste.
suppressMessages({library(randomForest); library(rpart); library(evtree); library(partykit)})

dir.create("fig", showWarnings = FALSE)
col.cart <- "#E11D48"; col.ev <- "#059669"; col.rf <- "#F59E0B"; col.test <- "#2563EB"

ris <- read.csv("risultati_surrogati.csv")
casi <- c("scacchiera", "Vehicle", "Boston")

valore <- function(caso, modello, misura) ris[ris$caso == caso & ris$modello == modello, misura]
media <- function(caso, modello, misura) mean(valore(caso, modello, misura))
diffe <- function(caso, misura) valore(caso, "EVTREE.BAT", misura) - valore(caso, "CART.BAT", misura)

# Grafico appaiato: un segmento per ripetizione, da CART-BAT a EVTREE-BAT,
# verde se EVTREE-BAT e' piu' fedele alla forest, rosso se lo e' CART-BAT;
# a sinistra la fidelity OOB, a destra quella sul test
appaiato <- function(caso, titolo, ylab = "fidelity") {
  x <- c(1, 2, 3.3, 4.3)
  v <- list(valore(caso, "CART.BAT", "fid.oob"), valore(caso, "EVTREE.BAT", "fid.oob"),
            valore(caso, "CART.BAT", "fid.test"), valore(caso, "EVTREE.BAT", "fid.test"))
  lim <- range(unlist(v)); lim <- lim + c(-1, 1) * 0.04 * diff(lim)
  plot(NA, xlim = c(0.6, 4.7), ylim = lim, xaxt = "n", xlab = "", ylab = ylab, main = titolo)
  abline(v = 2.65, col = "grey80")
  for (k in c(1, 3)) {
    a <- v[[k]]; b <- v[[k + 1]]
    colore <- ifelse(b > a, col.ev, ifelse(b < a, col.cart, "grey50"))
    segments(x[k], a, x[k + 1], b, col = adjustcolor(colore, 0.55))
    segments(x[k], mean(a), x[k + 1], mean(b), lwd = 3, col = "black")
    points(x[k:(k + 1)], c(mean(a), mean(b)), pch = 21, bg = c(col.cart, col.ev), cex = 1.3)
  }
  mtext(rep(c("CART", "EVTREE"), 2), side = 1, at = x, line = 0.25, cex = 0.8,
        col = rep(c(col.cart, col.ev), 2), font = 2)
  mtext(c("OOB fidelity", "test fidelity"), side = 1, at = c(1.5, 3.8), line = 1.15, cex = 0.85)
}


# ---------------------------------------------------------------- slide 1
# Scacchiera 2 x 2 senza rumore: CART (greedy) contro evtree (come nello script)
set.seed(1)
sc <- data.frame(x1 = runif(400), x2 = runif(400))
sc$y <- factor(ifelse((sc$x1 > 0.5) == (sc$x2 > 0.5), "A", "B"))
cart.sc <- rpart(y ~ ., data = sc, control = rpart.control(maxdepth = 2, minbucket = 10))
ev.sc <- evtree(y ~ ., data = sc, control = evtree.control(maxdepth = 2, minbucket = 10, seed = 1))
acc.cart.sc <- mean(predict(cart.sc, sc, type = "class") == sc$y)
acc.ev.sc <- mean(predict(ev.sc, sc) == sc$y)
griglia <- expand.grid(x1 = seq(0, 1, length = 150), x2 = seq(0, 1, length = 150))
disegna <- function(pred, titolo) {
  plot(griglia, col = ifelse(pred == "A", "#FECDD3", "#A7F3D0"), pch = 15, cex = 0.5,
       axes = FALSE, xlab = "", ylab = "", main = titolo, xaxs = "i", yaxs = "i")
  points(sc$x1, sc$x2, pch = 16, cex = 0.35, col = ifelse(sc$y == "A", col.cart, col.ev))
  box(col = "grey60")
}
cairo_pdf("fig/scacchiera.pdf", width = 2.2, height = 1.2, pointsize = 7)
par(mfrow = c(1, 2), mar = c(0.4, 0.4, 1.3, 0.4))
disegna(predict(cart.sc, griglia, type = "class"), sprintf("CART: %.0f%%", 100 * acc.cart.sc))
disegna(predict(ev.sc, griglia), sprintf("evtree: %.0f%%", 100 * acc.ev.sc))
invisible(dev.off())


# ---------------------------------------------------------------- slide 4: scacchiera
# Prima ripetizione rifatta con gli stessi passi dello script
genera.scacchiera <- function(n) {
  X <- as.data.frame(matrix(runif(n * 10), n, 10))
  names(X) <- paste0("x", 1:10)
  y <- ifelse((X$x1 > 0.5) == (X$x2 > 0.5), "A", "B")
  scambia <- runif(n) < 0.1
  y[scambia] <- ifelse(y[scambia] == "A", "B", "A")
  X$y <- factor(y)
  X
}
set.seed(123 + 1)
dati <- genera.scacchiera(2000)
id <- sample(2000, floor(0.7 * 2000))
train <- dati[id, ]
rf <- randomForest(y ~ ., data = train, ntree = 500)
bat <- train; bat$y <- rf$predicted
cart.bat <- rpart(y ~ ., data = bat, control = rpart.control(maxdepth = 4, minbucket = 10,
                  minsplit = 20, cp = 0.01, xval = 0))
ev.bat <- evtree(y ~ ., data = bat, control = evtree.control(maxdepth = 4, minbucket = 10,
                 minsplit = 20, alpha = 1, ntrees = 100, niterations = 10000, seed = 123 + 1))
# classi previste sulle unita' di stima: OOB della forest e i due alberi
p.rf <- bat$y
p.cart <- predict(cart.bat, bat, type = "class")
p.ev <- predict(ev.bat, bat)
# controllo: stessa fidelity OOB salvata dallo script per la ripetizione 1
stopifnot(abs(mean(p.ev == p.rf) - ris$fid.oob[ris$caso == "scacchiera" & ris$replica == 1 &
                                                ris$modello == "EVTREE.BAT"]) < 1e-12)

col.A <- "#3B82F6"; col.B <- "#F97316"
cairo_pdf("fig/scacchiera_casi.pdf", width = 4.6, height = 1.35, pointsize = 7)
layout(matrix(1:4, 1), widths = c(1, 1, 1, 1.75))
par(mar = c(1.2, 1.2, 1.4, 0.3), mgp = c(0.3, 0, 0))
for (k in 1:3) {
  p <- list(p.rf, p.cart, p.ev)[[k]]
  plot(bat$x1, bat$x2, pch = 16, cex = 0.25, asp = 1, col = ifelse(p == "A", col.A, col.B),
       xaxt = "n", yaxt = "n", xlab = expression(x[1]), ylab = expression(x[2]),
       main = c("Forest (OOB)", "CART-BAT", "EVTREE-BAT")[k], col.main = c(col.rf, col.cart, col.ev)[k])
}
par(mar = c(2.3, 2.9, 1.4, 0.3), mgp = c(1.9, 0.3, 0), tcl = -0.15, las = 1)
appaiato("scacchiera", "Fidelity, 20 reps")
invisible(dev.off())


# ---------------------------------------------------------------- slide 5 e 6: Vehicle e Boston
for (caso in c("Vehicle", "Boston")) {
  cairo_pdf(paste0("fig/", caso, ".pdf"), width = 2.45, height = 2.0, pointsize = 7)
  par(mar = c(2.4, 3.5, 1.4, 0.3), mgp = c(2.4, 0.3, 0), tcl = -0.15, las = 1)
  appaiato(caso, paste(caso, "- 20 repetitions"),
           ylab = ifelse(caso == "Vehicle", "fidelity (agreement)", "fidelity (R² with the forest)"))
  invisible(dev.off())
}


# ---------------------------------------------------------------- slide 7: sintesi
# Differenze appaiate EVTREE-BAT - CART-BAT con intervallo +/- 2 errori standard
tab <- NULL
for (caso in casi) for (misura in c("fid.oob", "fid.test")) {
  d <- diffe(caso, misura)
  tab <- rbind(tab, data.frame(caso, misura, m = mean(d), se = sd(d) / sqrt(length(d))))
}
cairo_pdf("fig/sintesi.pdf", width = 4.6, height = 1.15, pointsize = 7)
par(mfrow = c(1, 3), mar = c(2.2, 2.6, 1.4, 0.4), mgp = c(1.1, 0.3, 0), tcl = -0.15)
tit <- c(scacchiera = "Chessboard", Vehicle = "Vehicle", Boston = "Boston")
for (caso in casi) {
  t <- tab[tab$caso == caso, ]
  lim <- range(0, t$m - 2 * t$se, t$m + 2 * t$se, na.rm = TRUE)
  lim <- lim + c(-1, 1) * 0.08 * diff(lim)
  plot(t$m, 2:1, xlim = lim, ylim = c(0.5, 2.5), pch = 16, col = c(col.ev, col.test), yaxt = "n",
       xlab = "EVTREE-BAT - CART-BAT", ylab = "", main = tit[caso], cex = 1.2)
  axis(2, at = 2:1, labels = c("OOB", "test"), las = 1, tick = FALSE)
  abline(v = 0, lty = 2, col = "grey50")
  segments(t$m - 2 * t$se, 2:1, t$m + 2 * t$se, 2:1, col = c(col.ev, col.test), lwd = 2)
}
invisible(dev.off())


# ---------------------------------------------------------------- numeri
# nomi delle macro senza cifre; pm() va usato in modo matematico: $\vd...$
f <- function(x, d) formatC(x, format = "f", digits = d)
pm <- function(x, d) paste0(ifelse(x >= 0, "+", "-"), formatC(abs(x), format = "f", digits = d))
n.ve <- floor(0.7 * 846)
m <- c(nVe = n.ve, logNVe = f(log(n.ve), 2), sogliaVe = f(log(n.ve) / 2, 2),
       errMinVe = floor(log(n.ve) / 2) + 1,
       accCartSc = round(100 * acc.cart.sc), accEvSc = round(100 * acc.ev.sc),
       nsim = max(ris$replica))
for (caso in casi) {
  k <- c(scacchiera = "S", Vehicle = "V", Boston = "B")[caso]
  for (mod in c("CART.BAT", "EVTREE.BAT")) {
    nm <- c(CART.BAT = "Cart", EVTREE.BAT = "Ev")[mod]
    m[paste0("fidOob", nm, k)] <- f(media(caso, mod, "fid.oob"), 3)
    m[paste0("fidTest", nm, k)] <- f(media(caso, mod, "fid.test"), 3)
    m[paste0("fog", nm, k)] <- f(media(caso, mod, "foglie"), 1)
  }
  if (caso != "Boston") {
    m[paste0("fidOobBanale", k)] <- f(media(caso, "Banale", "fid.oob"), 3)
    m[paste0("fidTestBanale", k)] <- f(media(caso, "Banale", "fid.test"), 3)
  }
  for (misura in c("fid.oob", "fid.test")) {
    nm <- c(fid.oob = "Oob", fid.test = "Test")[misura]
    d <- diffe(caso, misura)
    m[paste0("d", nm, k)] <- pm(mean(d), 3)
    m[paste0("se", nm, k)] <- f(sd(d) / sqrt(length(d)), 3)
    m[paste0("v", nm, k)] <- sum(d > 0)       # ripetizioni vinte da EVTREE-BAT
    m[paste0("p", nm, k)] <- sum(d == 0)      # pari
  }
}
writeLines(sprintf("\\newcommand{\\v%s}{%s}", names(m), m), "numeri.tex")
print(m)
