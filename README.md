# evtree come albero surrogato di una random forest

Slide e codice R per il corso *Multivariate Analysis and Statistical Learning* (MASL).

Una random forest prevede bene ma non si legge. Un modo per riassumerla è un **born-again tree** (Breiman e Shang, 1996): un albero piccolo stimato sulle previsioni della forest invece che sulla risposta osservata. La domanda è quale albero riassume meglio la forest, a parità di vincoli:

- **CART-BAT**: ricerca greedy (`rpart`), un taglio alla volta senza tornare indietro;
- **EVTREE-BAT**: ricerca globale dell'albero intero con un algoritmo evolutivo (`evtree`, Grubinger, Zeileis e Pfeiffer, 2011).

## Disegno dello studio

- Random forest con 500 alberi sul 70% dei dati; come pseudo-risposta si usano le previsioni **OOB** della forest.
- Entrambi gli alberi hanno gli stessi vincoli: profondità ≤ 4, almeno 10 unità per foglia, `minsplit = 20` (CART con `cp = 0.01`, evtree con `alpha = 1`).
- La qualità del riassunto si misura con la **fidelity**, cioè l'accordo tra l'albero e la forest: quota di previsioni uguali in classificazione, R² rispetto alle previsioni della forest in regressione.
  - *fidelity OOB*: sulle unità di stima, rispetto alle previsioni OOB su cui l'albero è stimato;
  - *fidelity test*: sul 30% di unità nuove, rispetto alle previsioni della forest.
- Tre casi, 20 ripetizioni ciascuno. I confronti sono appaiati: stessa divisione dei dati, stessa forest, stesse pseudo-risposte.

| Caso | Tipo | Dati |
|---|---|---|
| Scacchiera | classificazione, simulati | n = 2000; la classe dipende solo dall'interazione tra x1 e x2, più 8 variabili di rumore e il 10% di etichette scambiate |
| Vehicle | classificazione, reali | 846 sagome di veicoli (bus, van, Opel, Saab), 18 misure della forma (`mlbench`) |
| Boston | regressione, reali | 506 zone di Boston, prezzo mediano delle case `medv`, 13 predittori (`MASS`) |

## Risultati

Medie su 20 ripetizioni. "Vinte" è il numero di ripetizioni in cui EVTREE-BAT è più fedele alla forest di CART-BAT.

| Caso | Fidelity OOB<br>CART → EVTREE | Fidelity test<br>CART → EVTREE | Foglie<br>CART / EVTREE | Vinte da EVTREE<br>OOB / test |
|---|---|---|---|---|
| Scacchiera | 0.642 → 0.953 | 0.610 → 0.952 | 6.5 / 4.25 | 19 / 20 |
| Vehicle | 0.779 → 0.824 | 0.737 → 0.770 | 8.7 / 11.0 | 20 / 17 |
| Boston (R²) | 0.913 → 0.941 | 0.875 → 0.902 | 7.5 / 10.5 | 20 / 18 |

Come riferimento, un albero senza tagli (che prevede sempre la classe più frequente) ha fidelity OOB 0.514 sulla scacchiera e 0.280 su Vehicle.

EVTREE-BAT riassume meglio la forest in tutti e tre i casi, anche sulle unità nuove:

- sulla **scacchiera** di molto e con meno foglie: la ricerca greedy non vede l'interazione e CART-BAT resta poco sopra l'albero senza tagli;
- sui **dati reali** il guadagno è di pochi punti e arriva con più foglie, quindi in parte può dipendere dalla dimensione dell'albero e non solo dalla ricerca globale.

## Contenuto della cartella

| File | Contenuto |
|---|---|
| `Evtree_albero_surrogato.R` | Esempio della scacchiera 2 × 2, simulazione completa (3 casi × 20 ripetizioni), sintesi e confronti appaiati |
| `output_Evtree_albero_surrogato.txt` | Output della console dello script precedente |
| `risultati_surrogati.csv` | Risultati di ogni ripetizione: caso, modello, fidelity OOB e test, numero di foglie |
| `sintesi_surrogati.csv` | Medie per caso e modello |
| `confronti_surrogati.csv` | Differenze appaiate EVTREE-BAT − CART-BAT, errore standard e ripetizioni vinte |
| `crea_figure_slide.R` | Crea le figure in `fig/` e i numeri in `numeri.tex` a partire da `risultati_surrogati.csv` |
| `numeri.tex` | Macro LaTeX con i numeri citati nelle slide |
| `fig/` | Figure delle slide (PDF) |
| `slide_evtree.tex` | Sorgente delle slide (Beamer, in inglese) |
| `slide_evtree.pdf` | Slide compilate |

## Come riprodurre

Pacchetti R necessari:

```r
install.packages(c("randomForest", "rpart", "evtree", "partykit", "mlbench", "MASS"))
```

Dalla cartella del progetto:

```bash
Rscript Evtree_albero_surrogato.R      # simulazione: scrive i tre file .csv
Rscript crea_figure_slide.R            # figure in fig/ e numeri.tex
pdflatex slide_evtree.tex              # slide
```

La simulazione usa semi fissi (`set.seed(123 + i)` per la ripetizione `i`), quindi i risultati sono riproducibili. `crea_figure_slide.R` non rifà le ripetizioni: legge `risultati_surrogati.csv` e rifà solo la prima ripetizione della scacchiera per il grafico delle classi previste, controllando che la fidelity coincida con quella salvata.

## Riferimenti

- Breiman L., Friedman J. H., Olshen R. A., Stone C. J. (1984). *Classification and Regression Trees*. Wadsworth.
- Breiman L., Shang N. (1996). Born again trees. Technical report, University of California, Berkeley.
- Breiman L. (2001). Random forests. *Machine Learning*, 45(1), 5–32.
- Grubinger T., Zeileis A., Pfeiffer K.-P. (2014). evtree: Evolutionary learning of globally optimal classification and regression trees in R. *Journal of Statistical Software*, 61(1), 1–29.
