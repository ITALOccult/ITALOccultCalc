# Piano di intervento: Phase1 / Phase2 e pipeline occultazioni

**Stato:** Priorità 1 e 2.3 implementate (t_ref==0, MJD TDB documentato, angoli DB, fallback SPK Phase1, ordine refine/Horizons documentato).

## A) Problemi evidenziati

### 1. Phase2: `t_ref == 0` (closest_approach_mjd non impostato)

**File:** `src/phase2_occultation_geometry.cpp` (righe 191-196)

**Problema:** Se `star.closest_approach_mjd == 0`, il blocco `if (t_ref == 0)` è vuoto. Si usano comunque `t_start = t_ref - window` e `t_end = t_ref + window`, quindi la finestra di ricerca GSS diventa circa **MJD -0.007 a +0.007** (intorno a 0), data non fisica.

**Impatto:** Candidati inseriti a mano o da percorsi alternativi senza `closest_approach_mjd` portano a ricerca CA su epoca errata e risultati inutili o fuori range.

---

### 2. Phase2: epoca / scala tempo (MJD vs TDB)

**File:** `src/phase2_occultation_geometry.cpp` (es. 294-295, 318)

**Problema:** `event.t_ca_mjd` e `params.closest_approach_mjd` sono usati come MJD; non è esplicitato se siano **MJD UTC** o **MJD TDB**. L’`OccultationAnalyzer` e `AstDynWrapper::getApparentStateGeocentric(mjd)` potrebbero assumere TDB. Se Phase1 fornisce MJD UTC e Phase2/analyzer usano TDB senza conversione, si introduce un errore sistematico (ordine di minuti).

**Impatto:** Possibile offset temporale sul CA e sull’epoca degli elementi di Bessel.

---

### 3. Phase2: `loadAsteroidFromDB` — convenzione angoli

**File:** `src/phase2_occultation_geometry.cpp` (righe 434-450)

**Problema:** Si passa `orbital->i`, `orbital->Omega`, `orbital->omega`, `orbital->M` a `setKeplerianElements`. In `AsteroidSqliteDatabase::getOrbitalElements` gli angoli sono convertiti in **radianti** (da gradi nel DB), quindi l’uso è coerente. Va però **documentato** che `OrbitalElements` è in radianti e che il wrapper si aspetta radianti, per evitare doppie conversioni in futuri refactor.

**Impatto:** Basso se nessuno cambia le convenzioni; rischio di bug se qualcuno assume gradi.

---

### 4. Phase2: limiti sigma ombra non popolati

**File:** `src/phase2_occultation_geometry.cpp` (righe 284, 325-328)

**Problema:** `analyzer_config.compute_sigma_limits = false` (TODO covarianza). I campi `north_lat_deg`, `north_lon_deg`, `south_lat_deg`, `south_lon_deg` in `ShadowPoint` vengono copiati da `bessel_point` ma restano 0 se l’analyzer non li calcola.

**Impatto:** Limiti 1-sigma dell’ombra non disponibili finché non si abilita il calcolo con covarianza.

---

### 5. Phase2: ordine operazioni `refineOrbit` / `fetchHorizons`

**File:** `src/phase2_occultation_geometry.cpp` (righe 420-424)

**Problema:** Si esegue prima `refineOrbit` e poi `fetchHorizons`. Se entrambi sono attivi, il fit con MPC viene subito sovrascritto dagli elementi JPL. L’ordine potrebbe essere voluto (Horizons ha priorità) ma non è documentato; in alcuni casi si potrebbe volere solo refinement o solo Horizons.

**Impatto:** Comportamento non ovvio per chi abilita entrambi; rischio di confusione su quale orbita sia effettivamente usata.

---

### 6. Phase1: path DE441 e fallback

**File:** `src/phase1_candidate_screening.cpp` (righe 36-42)

**Problema:** Il path del kernel è hardcoded: `de441_part-2.bsp` in `$HOME/.ioccultcalc/ephemerides/`. Se il file non esiste, il propagator può fallire in costruzione o a runtime. Non c’è fallback esplicito (es. de440.bsp o messaggio chiaro).

**Impatto:** Phase1 può non partire in ambienti dove è presente solo de440 o un altro SPK.

---

### 7. Duplicazione logica caricamento asteroide

**Problema:** Sia Phase1 che Phase2 espongono `loadAsteroidFromJSON`, `loadAsteroidFromDB`, `loadAsteroidFromEQ1` (e Phase2 anche `setAsteroidElements`). La logica è duplicata (path default, parsing JSON, conversione elementi). Eventuali correzioni vanno replicate in più punti.

**Impatto:** Manutenzione più costosa e rischio di incoerenze (es. frame ECLIPTIC vs EQUATORIAL, epoch JD vs MJD).

---

### 8. Logging e verbose

**Problema:** Molti `std::cout` / `std::cerr` fissi in Phase2 (e in parte Phase1). Non c’è un livello di verbosità configurabile (solo Phase1 ha `setVerbose`); in produzione si vorrebbe ridurre l’output.

**Impatto:** Log rumorosi e difficili da filtrare.

---

## B) Piano per la soluzione

### Priorità 1 (correzioni rapide, alta priorità)

| # | Azione | File | Dettaglio |
|---|--------|------|-----------|
| 1.1 | Gestire `t_ref == 0` | `phase2_occultation_geometry.cpp` | Se `star.closest_approach_mjd == 0`: (a) saltare il candidato e riportare evento “non valido” con messaggio, oppure (b) usare un fallback esplicito (es. `mid_mjd` della sessione o primo candidato). Preferibile (a) per evitare dati spuri. |
| 1.2 | Documentare epoca (MJD TDB vs UTC) | `phase2_occultation_geometry.cpp`, `phase1_candidate_screening.h` | In header/commenti: specificare che `closest_approach_mjd` e `t_ca_mjd` sono **MJD TDB** (o UTC se è così). Allineare Phase1: se `getApparentPoint(mjd)` usa TDB, allora `best_mjd` in Phase1 deve essere TDB; in caso contrario introdurre conversione TT/TDB dove serve. |
| 1.3 | Verificare convenzione angoli DB | `phase2_occultation_geometry.cpp` | Aggiungere commento in `loadAsteroidFromDB`: “OrbitalElements from getOrbitalElements() uses radians; setKeplerianElements expects radians.” Opzionale: assert o check che i valori siano in intervallo radiante (es. `i` in [0, π]). |

### Priorità 2 (miglioramenti funzionali)

| # | Azione | File | Dettaglio |
|---|--------|------|-----------|
| 2.1 | Abilitare sigma limits quando possibile | `phase2_occultation_geometry.cpp`, `occultation_analyzer` | Dopo il refinement, se la covarianza è disponibile nel wrapper, passarla all’analyzer e porre `compute_sigma_limits = true`. Popolare i campi north/south in `ShadowPoint` solo se calcolati. |
| 2.2 | Documentare ordine refine vs Horizons | `phase2_occultation_geometry.cpp`, `phase2_occultation_geometry.h` | In `Phase2Config` o nel commento di `calculatePreciseGeometry`: “Se sia refine_orbit che use_horizons sono true, viene eseguito prima il refinement, poi il fetch Horizons (orbita finale = Horizons).” Valutare un flag `refine_then_horizons` o `horizons_overrides_refinement` per rendere il comportamento configurabile. |
| 2.3 | Fallback SPK in Phase1 | `phase1_candidate_screening.cpp` | In costruzione `Impl`: se `de441_part-2.bsp` non esiste, provare `de441.bsp` o `de440.bsp`; in assenza di kernel, log chiaro e disabilitazione del propagator o uscita controllata invece di crash. |

### Priorità 3 (refactoring e manutenzione)

| # | Azione | File | Dettaglio |
|---|--------|------|-----------|
| 3.1 | Centralizzare caricamento asteroide | Nuovo modulo o `asteroid_loader` | Un solo punto che da (JSON path / DB number / EQ1 path / elementi) popola gli elementi e li imposta sul wrapper. Phase1 e Phase2 chiamano questo modulo. Riduce duplicazione e incoerenze di frame/epoch. |
| 3.2 | Logging configurabile | Phase2 (e opzionale Phase1) | Introdurre livello di log (es. 0=quiet, 1=normale, 2=verbose) in `Phase2Config` e sostituire `std::cout` con chiamate condizionate. Stesso stile per Phase1 dove già esiste `setVerbose`. |

### Ordine consigliato di implementazione

1. **1.1** – Fix `t_ref == 0` (impatto immediato, rischio basso).  
2. **1.2** – Documentare e, se necessario, allineare MJD TDB/UTC (evita errori sottili).  
3. **1.3** – Commento convenzione angoli in `loadAsteroidFromDB`.  
4. **2.3** – Fallback SPK Phase1 (robustezza).  
5. **2.1** e **2.2** – Sigma limits e documentazione ordine refine/Horizons.  
6. **3.1** e **3.2** – Refactor caricamento e logging quando si tocca quella parte di codice.

---

## Riepilogo

| Categoria        | Numero problemi | Priorità 1 | Priorità 2 | Priorità 3 |
|------------------|-----------------|------------|------------|------------|
| Bug / rischio    | 3               | 1.1, 1.2   | 2.3        | -          |
| Convenzioni     | 2               | 1.3        | 2.2        | -          |
| Funzionalità    | 1               | -          | 2.1        | -          |
| Struttura/UX    | 2               | -          | -          | 3.1, 3.2   |

Implementando almeno le azioni di Priorità 1 si eliminano i rischi principali (epoca errata, candidati con `t_ref == 0`, ambiguità angoli). Le priorità 2 e 3 possono essere affrontate in seguito in base al tempo disponibile.
