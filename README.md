# Sampling Methods for Automobile Data

Progetto realizzato per il corso di **Campionamento**.

## Autori

* Giovanni Giacomo Cerasoli
* Alessandro Ricchebono

## Obiettivo

Il progetto analizza come cambiano la precisione delle stime e la varianza dello stimatore al variare della dimensione campionaria e della tecnica di campionamento utilizzata.

L’obiettivo principale è stimare la media della variabile `displacement` — la cilindrata delle automobili — confrontando:

* campionamento casuale semplice;
* campionamento stratificato;
* bootstrap.

## Dataset

Il dataset contiene informazioni relative a **398 automobili** prodotte tra il 1970 e il 1982.

Le principali variabili analizzate sono:

```r id="y2ldgm"
mpg
cylinders
displacement
horsepower
weight
acceleration
model_year
origin
car_name
```

Le variabili `mpg`, `displacement` e `weight` sono state convertite nel Sistema Internazionale:

```r id="8n2hwp"
mpg -> km/l
displacement -> cm^3
weight -> kg
```

La variabile di interesse è `displacement`.

```r id="7yqk6q"
Mean displacement   = 3170 cm^3
Median displacement = 2433 cm^3
Min                  = 1114 cm^3
Max                  = 7456 cm^3
```

La distribuzione risulta asimmetrica a destra: la media è superiore alla mediana e i valori più elevati di cilindrata presentano una maggiore dispersione.

## Analisi esplorativa

L’analisi descrittiva evidenzia una relazione inversa tra cilindrata e consumo:

* a valori elevati di `displacement` corrispondono generalmente valori più bassi di `km/l`;
* le automobili americane presentano mediamente cilindrata, peso e potenza più elevati;
* le automobili europee e giapponesi mostrano cilindrate inferiori e maggiore efficienza nei consumi;
* le auto con 6 o 8 cilindri sono associate a valori più elevati di cilindrata e consumi maggiori.

## Campionamento casuale semplice

È stato effettuato un campionamento casuale semplice senza reinserimento, considerando taglie campionarie comprese tra 30 e 200 osservazioni.

```r id="j0ihuw"
n = 30, 31, ..., 200
```

All’aumentare della dimensione campionaria, la media campionaria tende ad avvicinarsi alla media reale della popolazione.

Gli intervalli di confidenza al 95% contengono la media reale in:

```r id="lyj9qr"
164 campioni su 171
```

un risultato coerente con il livello di confidenza selezionato.

Per bilanciare precisione e numerosità, è stata scelta una taglia campionaria pari a:

```r id="quifx5"
n = 95
```

con una distanza massima accettata tra media campionaria e media reale pari a:

```r id="zg4dgn"
d = 300
```

## Campionamento stratificato

Con `n = 95` sono stati confrontati tre diversi criteri di stratificazione:

* numero di cilindri;
* area geografica di produzione;
* consumo espresso in `km/l`.

La numerosità di ciascuno strato è stata calcolata in modo proporzionale:

```r id="h1zqcf"
n_h = n * N_h / N
```

### Risultati principali

| Stratificazione | Media stimata | Scostamento dalla media reale | Varianza stimatore |
| --------------- | ------------: | ----------------------------: | -----------------: |
| `cylinders`     |       3113.66 |            Leggera sottostima |            2426.62 |
| `origin`        |       3385.58 |                    Sovrastima |           13771.56 |
| `km/l`          |       3183.11 |  Molto vicina al valore reale |            6143.88 |

La stratificazione per `km/l` fornisce la stima più vicina alla media reale, mentre la stratificazione per numero di cilindri presenta la varianza stimata più bassa.

## Analisi bootstrap

L’analisi bootstrap è stata condotta utilizzando il campione ottenuto dalla stratificazione per `km/l`.

Sono stati effettuati:

```r id="rwfkfm"
10.000 ricampionamenti
```

di ampiezza:

```r id="6yim08"
n = 40
```

La distribuzione delle medie bootstrap risulta approssimativamente normale. La media bootstrap si avvicina leggermente più della media del campione originale al valore atteso della popolazione.

## Conclusioni

Il progetto evidenzia come la dimensione del campione influenzi direttamente la precisione delle stime: all’aumentare di `n`, diminuisce la varianza dello stimatore e la media campionaria tende a stabilizzarsi intorno al valore reale.

Il campionamento stratificato può produrre stime più precise rispetto al campionamento casuale semplice, soprattutto quando gli strati sono costruiti usando variabili fortemente associate alla variabile di interesse.

In questo caso, la stratificazione per `km/l` ha fornito la stima più vicina alla media reale della cilindrata, mentre il bootstrap ha permesso di approssimare empiricamente la distribuzione campionaria della media.
