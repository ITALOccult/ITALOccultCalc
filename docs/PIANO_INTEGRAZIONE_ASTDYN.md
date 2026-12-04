# Piano di integrazione AstDyn – IOccultCalc

Piano operativo per migrare la logica di calcolo orbitale e temporale verso **AstDyn** (ITALOccult/AstDyn) con **uso diretto** della libreria e dei suoi tipi: nessun wrapper, massima precisione e sicurezza. Vedi [Protocollo di integrazione](PROTOCOLLO_INTEGRAZIONE_ASTDYN.md).

---

## Regola: solo codice applicativo

**Non si modifica il codice della libreria** (`external/ITALOccultLibrary`). Tutte le modifiche riguardano solo il progetto IOccultCalc (`src/`, `include/`, `docs/`). Eventuali correzioni o evoluzioni della libreria vanno fatte nel repository AstDyn (https://github.com/ITALOccult/AstDyn.git).

---

## Stato di avanzamento (sintesi)

| Fase | Descrizione | Stato |
|------|-------------|--------|
| **0** | Preparazione, protocollo, astdyn_interface (costanti/tempo/Kepler) | ✅ Fatto |
| **1** | Costanti e tempo (base) | ✅ Fatto: phase1, phase2, ephemeris, gauss, occultation_engine, initial_orbit, orbital_elements, orbfit_wrapper |
| **2** | astdyn_interface: solo I/O + AstDyn, propagatore reale | ✅ Fatto: propagatore reale + optional per propagate/tryFromFile/parseEQ1/parseRWO. |
| **3** | Phase1 / Phase2 / occultation_engine (tipi AstDyn ovunque) | ✅ Fatto: epoch con at::mjd_to_jd(0) al posto di 2400000.5; costanti/ tempo da AstDyn. |
| **4** | Propagazione e orbital_elements (uso diretto AstDyn) | ✅ Fatto: orbit_propagator ac::/at::, GMS; orbital_elements già Fase 1; gauss già AstDyn. |
| **5** | Ephemeris e time_utils (centralizzazione) | ✅ Fatto: ephemeris Fase 1; time_utils con ac::/at::; doc scale in docs/SCALE_TEMPORALI_TDB_UTC_TT.md |
| **6** | Pulizia e checklist finale | ✅ Fatto: rimossi 2400000.5 da occult4_xml, asteroid_sqlite_db, astdys_client, iers_data, allnum_database, chebyshev_detector; uso astdyn::time. |

---

## 1. Obiettivi

| Obiettivo | Descrizione |
|-----------|-------------|
| **Uso diretto** | Il programma include AstDyn e usa i suoi tipi e API come propri: `astdyn::propagation::KeplerianElements`, `astdyn::Vector3d`, `astdyn::MJD`, propagatori AstDyn, ecc. Nessuna layer intermedio (wrapper/adapter) che avvolga la libreria. |
| **Precisione e sicurezza** | Un’unica implementazione (AstDyn) per costanti, conversioni e propagazione; controllo a compile-time su unità e frame grazie ai tipi della libreria. |
| **Code That Fits in Your Head** | Funzioni brevi (< 15 righe), complessità ciclomatica < 6, guard clause, firme oneste (tipi AstDyn invece di `double` dove ha senso). |

---

## 2. Mappa moduli e priorità

### Moduli già dipendenti da AstDyn (da allineare all’uso diretto)

| File | Ruolo | Stato |
|------|--------|--------|
| `src/astdyn_interface.cpp` | I/O formati AstDyS/RWO ↔ tipi AstDyn; fit orbitale; propagazione | 🟡 Costanti/tempo/Kepler da AstDyn; **propagatore reale** (HighPrecisionPropagator) implementato; restano: Result/optional per errori. |
| `src/phase1_candidate_screening.cpp` | Screening candidati, propagazione | ✅ Fase 1: ac::, at::, astdyn::MJD, ac::GMS; elementi già KeplerianElements. |
| `src/phase2_occultation_geometry.cpp` | Geometria occultazione, Bessel | ✅ Fase 1: ac::DEG_TO_RAD, at::jd_to_mjd. |
| `src/occultation_engine.cpp` | Motore occultazioni, elementi | ✅ Fase 1: ac::DEG_TO_RAD, ac::RAD_TO_DEG, at::jd_to_mjd. |
| `src/ephemeris.cpp` | Ephemeris asteroide | ✅ Fase 1: ac::K_GAUSS, ac::DEG_TO_RAD; rimossa costante locale. |
| `src/gauss_asteroid_position.cpp` | Posizione da elementi (Gauss) | ✅ Fase 1: at::jd_to_mjd; rimosse funzioni locali JD/MJD. |
| `src/occultation_analyzer.cpp` | Analisi e ricerca CA | ⬜ Da migrare. |
| `src/astdys_client.cpp` | Client AstDyS, elementi | ⬜ Da migrare. |
| `src/mpc_client.cpp` | Client MPC | ⬜ Da migrare (costanti angolari). |

### Moduli con logica orbitale da migrare (no dipendenza AstDyn oggi)

| File | Ruolo | Azione |
|------|--------|--------|
| `src/orbit_propagator.cpp` | Propagazione orbita (RKF78, RA15, ecc.) | Valutare sostituzione con propagatori AstDyn o uso di tipi/costanti AstDyn. |
| `src/orbital_elements.cpp` | Conversioni elementi (client) | Allineare a `astdyn::propagation::OrbitalElements`; rimuovere duplicati. |
| `src/initial_orbit.cpp` | Orbita iniziale (Gauss, ecc.) | ✅ Fase 1: ac::K_GAUSS, ac::GMS (rimossa costante locale GAUSS_K). |
| `src/time_utils.cpp` | GMST, conversioni tempo | Allineare a `astdyn::time` dove possibile; annotare scale. |
| `src/coordinates.cpp` | Rotazioni, frame | Usare `astdyn::coordinates` / ReferenceFrame per rotazioni invece di matrici manuali. |
| `include/ioccultcalc/types.h` | `DEG_TO_RAD`, `JulianDate`, obliquità | Dove possibile usare direttamente i tipi/costanti AstDyn; mantenere compatibilità solo per I/O legacy; **nessun wrapper** che nasconda la libreria. |

### Moduli a bassa priorità (tocco leggero)

| File | Note |
|------|------|
| `src/jpl_ephemeris.cpp`, `src/jpl_horizons_client.cpp` | Costanti e conversioni angolo/tempo da AstDyn quando si tocca. |
| `src/refraction.cpp`, `src/topocentric.cpp` | Solo costanti angolari (DEG_TO_RAD) se centralizzate. |
| Parser (preston, occult4_xml, ecc.) | I/O e formati; tempo in uscita in MJD/JD con `astdyn::time` se già in uso. |

---

## 3. Fasi del piano

### Fase 0 – Preparazione ✅

- [x] Documento [PROTOCOLLO_INTEGRAZIONE_ASTDYN.md](PROTOCOLLO_INTEGRAZIONE_ASTDYN.md).
- [x] In `astdyn_interface`: costanti da `astdyn::constants`, tempo da `astdyn::time`, conversioni Kepler/Cartesian da `astdyn::propagation`.
- [ ] Build e test di regressione (dipende dalla libreria: non modificare `external/ITALOccultLibrary`).

**Deliverable**: build pulita quando la libreria è compilabile; nessuna regressione sui flussi migrati.

---

### Fase 1 – Costanti e tempo (base) ✅ completata

**Obiettivo**: un solo posto per costanti fisiche e conversioni MJD/JD; type alias AstDyn per tempo/angoli nelle nuove firme.

| # | Task | File | Stato |
|---|------|------|--------|
| 1.1 | Costanti fisiche | `ephemeris`, `phase1`, `phase2`, `occultation_engine`, `initial_orbit`, `orbital_elements.cpp`, `orbfit_wrapper.cpp` | ✅ Fatto. `types.h`: compatibilità legacy. |
| 1.2 | Conversioni tempo | Come sopra + `gauss_asteroid_position.cpp`, `astdyn_interface.cpp` | ✅ Fatto. |
| 1.3 | Firma tipi | Moduli toccati | Parziale: es. `getApparentPoint(astdyn::MJD)` in phase1. Estendere dove si refactora. |

**Validazione**: nei file migrati niente `2400000.5` né `0.01720209895`; test verdi. **Solo modifiche in IOccultCalc, mai in `external/ITALOccultLibrary`.**

---

### Fase 2 – Uso diretto in astdyn_interface (completamento) ✅

**Obiettivo**: in questo modulo si usano **solo** tipi e API AstDyn per elementi e tempo; la conversione avviene solo al confine I/O (file ↔ tipi AstDyn). Nessuna logica Kepler/Cartesian propria.

| # | Task | File | Azione |
|---|------|------|--------|
| 2.1 | Solo I/O + AstDyn | `astdyn_interface.cpp` | ✅ Fatto. |
| 2.2 | Propagatore | `astdyn_interface.cpp` | ✅ Fatto: propagate usa HighPrecisionPropagator; DE441 discovery. |
| 2.3 | Error handling | `astdyn_interface.cpp` | ✅ Fatto: optional per propagate, tryFromFile (EQ1/RWO), parseEQ1File/parseRWOFile. |

**Dipendenze**: Fase 1 utile ma non bloccante.  
**Validazione**: test che usano fit/propagazione; nessuna duplicazione di logica orbitale; tipi AstDyn usati in modo diretto.

---

### Fase 3 – Phase1 e Phase2 (uso diretto AstDyn) ✅

**Obiettivo**: in Phase1/Phase2 le variabili orbitali e temporali usano **tipi/costanti AstDyn**; conversioni tempo da `astdyn::time`.

| # | Task | File | Stato |
|---|------|------|--------|
| 3.1 | Phase1 | `phase1_candidate_screening.cpp` | Fatto: epoch con `at::mjd_to_jd(0)` al posto di 2400000.5; già `KeplerianElements`, `astdyn::MJD` in getApparentPoint. |
| 3.2 | Phase2 | `phase2_occultation_geometry.cpp` | Fatto: epoch con `at::mjd_to_jd(0)`; costanti/tempo da ac/at. |
| 3.3 | occultation_engine | `occultation_engine.cpp` | Fatto: epoch con `at::mjd_to_jd(0)`; costanti e conversioni da Fase 1. |

**Dipendenze**: Fase 1 completata.  
**Validazione**: test end-to-end occultazioni (es. 138716, 782); output numerico invariato entro tolleranza.

---

### Fase 4 – Propagazione e elementi orbitali (uso diretto) ✅

**Obiettivo**: i moduli di propagazione e elementi usano costanti e tempo AstDyn; nessuna duplicazione JD/MJD.

| # | Task | File | Stato |
|---|------|------|--------|
| 4.1 | orbital_elements (client) | `orbital_elements.cpp` | Già Fase 1 (ac::TWO_PI); interfaccia client mantenuta. |
| 4.2 | gauss_asteroid_position | `gauss_asteroid_position.cpp` | Già AstDyn (at::, constants, Propagator). |
| 4.3 | orbit_propagator | `orbit_propagator.cpp` | ac::GMS, ac::PI, ac::TWO_PI, at::jd_to_mjd; GM_SUN_AU = ac::GMS. |

**Dipendenze**: Fase 1 e 2.  
**Validazione**: test di propagazione e confronto con riferimenti (JPL, Horizons) invariato; nessuna duplicazione di equazioni di Kepler o conversioni frame nel client.

---

### Fase 5 – Ephemeris e tempo (centralizzazione) ✅

**Obiettivo**: scale temporali e conversioni tempo centralizzate; annotazioni TDB/UTC dove serve.

| # | Task | File | Stato |
|---|------|------|--------|
| 5.1 | ephemeris.cpp | `ephemeris.cpp` | ✅ Fase 1: GMS e costanti da `astdyn::constants`. |
| 5.2 | time_utils | `time_utils.cpp` | ✅ ac::DEG_TO_RAD, ac::TWO_PI, ac::JD2000; at::mjd_to_jd in mjdToUtcString; API client invariata. |
| 5.3 | Documentazione scale | `docs/SCALE_TEMPORALI_TDB_UTC_TT.md` | ✅ Nota TDB/UTC/TT per Phase1, Phase2, ephemeris, propagator, time_utils. |

**Dipendenze**: Fase 1.  
**Validazione**: nessun uso di costanti tempo duplicate; test che usano ephemeris e time_utils verdi.

---

### Fase 6 – Pulizia e checklist finale ✅

**Obiettivo**: rimuovere doppioni JD/MJD; allineamento a `astdyn::time` ovunque in `src/`.

| # | Task | Stato |
|---|------|--------|
| 6.1 | Doppioni | Rimosso 2400000.5 da: occult4_xml, asteroid_sqlite_db, astdys_client, iers_data, allnum_database, chebyshev_detector; uso `astdyn::time::mjd_to_jd` / `jd_to_mjd`. |
| 6.2 | Checklist protocollo | Costanti e tempo da AstDyn in moduli toccati; optional in astdyn_interface; tipi client mantenuti dove serve compatibilità. |
| 6.3 | Test e release | Build libreria ed esempi verdi. `tools/test_covariance_loading` rifattorizzato: carica stato con `OrbitFitAPI::parse_eq1`, verifica `state.covariance.has_value()` direttamente (nessun AstDynWrapper). |

**Dipendenze**: Fasi 1–5.  
**Validazione**: tutte le voci della checklist del [Protocollo](PROTOCOLLO_INTEGRAZIONE_ASTDYN.md) soddisfatte; build e test verdi.

---

## 4. Ordine consigliato e stima

| Fase | Descrizione | Dipendenze | Stima (ordine di grandezza) |
|------|-------------|------------|-----------------------------|
| 0 | Preparazione / validazione astdyn_interface | — | 0.5–1 gg |
| 1 | Costanti e tempo | — | 1–2 gg |
| 2 | astdyn_interface e propagatore | Fase 1 | 1 gg |
| 3 | Phase1 / Phase2 / occultation_engine | Fase 1 | 1–2 gg |
| 4 | Propagazione e orbital_elements | Fase 1, 2 | 2–3 gg |
| 5 | Ephemeris e time_utils | Fase 1 | 1 gg |
| 6 | Pulizia e checklist | Fasi 1–5 | 0.5–1 gg |

Ordine di esecuzione suggerito: **0 → 1 → 2 → 3** in parallelo a **5**, poi **4**, infine **6**.

---

## 5. Riferimenti

- [Protocollo di integrazione AstDyn](PROTOCOLLO_INTEGRAZIONE_ASTDYN.md) – regole, principi, riferimenti API.
- Repository AstDyn: **https://github.com/ITALOccult/AstDyn.git**
- Build: C++20; submodule o clone in `external/ITALOccultLibrary`.
