# Protocollo di Integrazione AstDyn (C++20)

Ruolo: integrare la libreria scientifica **AstDyn** (ITALOccult/AstDyn) nel software IOccultCalc, migrando la logica di calcolo orbitale verso questa architettura e seguendo i principi **"Code That Fits in Your Head"**.

---

## 0. Principio guida: uso diretto della libreria (nessun wrapper)

**Non si costruisce alcun wrapper**: il programma usa AstDyn in modo **diretto**. I tipi della libreria sono i tipi del programma per tutto ciò che è orbitale e temporale: precisione e sicurezza arrivano dall’uso nativo di AstDyn, non da un layer intermedio.

| Obiettivo | Descrizione |
|-----------|-------------|
| **Precisione** | Un’unica implementazione (quella AstDyn) per costanti, conversioni e propagazione; niente copie o adattatori che introducano errori. |
| **Sicurezza** | Il compilatore verifica unità e frame grazie ai tipi AstDyn (es. non sommare Meter e Kilometer); nessun “traduttore” proprio. |
| **Come fare** | Includere gli header AstDyn e usare **direttamente** `astdyn::Vector3d`, `astdyn::MJD`, `astdyn::propagation::KeplerianElements`, `astdyn::propagation::HighPrecisionPropagator`, ecc. come tipi e API delle variabili e delle funzioni del programma. Nessuna struct o classe “adapter” che avvolga la libreria. |

**In pratica**: il codice dichiara ad es. `astdyn::propagation::KeplerianElements kep` e `astdyn::MJD t`, chiama le funzioni AstDyn passando questi tipi, e riceve risultati ancora in tipi AstDyn. Dove serve I/O (file, rete), si converte **solo al confine** tra formato esterno e tipi AstDyn; all’interno del calcolo si usano solo tipi AstDyn.

---

## 1. Regole di utilizzo della libreria (mandatorie)

### Zero raw types
- **Obiettivo**: evitare `double`/`float` nudi per distanze, angoli e tempi.
- **Stato attuale AstDyn**: la libreria espone **type alias** (`astdyn::MJD`, `astdyn::Radians`, `astdyn::AU_Distance`, `astdyn::Degrees`, ecc.) in `astdyn/core/Types.hpp`; in futuro possono diventare strong type. Il client li usa **direttamente**.
- **Azione client**: usare questi alias nelle firme e nelle variabili locali dove ha senso (es. `astdyn::MJD epoch`, `astdyn::Radians angle`). In questo modo il codice è “onesto” e pronto a eventuali strong type futuri.

### Frame enforcement
- **Obiettivo**: ogni operazione vettoriale tramite tipi che portano il frame; non sommare vettori di frame diversi senza conversione esplicita.
- **Stato attuale AstDyn**: `Eigen::Vector3d` + metadato `OrbitContext` (frame, center, model). Non esiste ancora `Vector3<Frame, Unit>`.
- **Azione client**: usare `astdyn::coordinates` per ogni trasformazione di frame (es. eclittico ↔ equatoriale). Non introdurre matrici di rotazione manuali; usare le API AstDyn (es. `HighPrecisionPropagator::InputFrame`, conversioni da modulo coordinates).

### Precisione temporale
- **Obiettivo**: ogni calcolo dipendente dal tempo usa un tipo tempo esplicito; verificare la time scale (UTC, TAI, TT, TDB) richiesta da ogni funzione.
- **Stato attuale AstDyn**: tempo come `double` (MJD o JD). Enum `astdyn::TimeScale` e funzioni in `astdyn/time/TimeScale.hpp` (es. `utc_to_tdb`, `mjd_to_jd`, `jd_to_mjd`).
- **Azione client**: usare `astdyn::time::mjd_to_jd` / `jd_to_mjd` invece di `± 2400000.5` sparso; annotare in commento la scale (MJD TDB vs UTC) dove necessario.

### Immutabilità
- Gli oggetti restituiti dalla libreria (stati, vettori) sono da considerare immutabili. Non modificare membri; creare nuovi stati tramite propagatori o funzioni di trasformazione.

---

## 2. Principi "Code That Fits in Your Head" (applicati al client)

| Regola | Target |
|--------|--------|
| Complessità ciclomatica | < 6 |
| Lunghezza metodi | < 15 righe |
| Indentazione massima | 2 (guard clause per errori) |
| Onestà dei tipi | Firma esplicita: es. `void f(astdyn::MJD t)`, `void g(astdyn::Radians x)` invece di `double` quando il significato è tempo/angolo |

---

## 3. Workflow di aggiornamento

1. **Analisi**: individuare nel sorgente dove si usano calcoli orbitali manuali o tipi primitivi per grandezze fisiche.
2. **Sostituzione**: usare i moduli AstDyn:
   - `astdyn/core/Constants.hpp` per costanti fisiche (GMS, DEG_TO_RAD, JD2000, ecc.).
   - `astdyn/coordinates/` e `astdyn/propagation/OrbitalElements.hpp` per trasformazioni (Kepleriano ↔ Cartesian, frame).
   - `astdyn/propagation/` per evoluzione temporale (propagatori).
   - `astdyn/time/TimeScale.hpp` per conversioni tempo e scale.
3. **Eliminazione**: rimuovere duplicazioni di logica già presente in AstDyn (es. equazione di Kepler, rotazioni eclittica ↔ equatoriale).

---

## 4. Installazione e aggiornamento

- Repository ufficiale: **https://github.com/ITALOccult/AstDyn.git**
- Inclusione header e namespace: `astdyn::`, `astdyn::propagation::`, `astdyn::constants::`, `astdyn::time::`.
- Compilazione: **C++20** abilitato (per eventuali Concepts e codice moderno).

---

## 5. Piano di migrazione modulare

Eseguire **modulo per modulo**, in questo ordine:

| Fase | Modulo | Azioni |
|------|--------|--------|
| **1** | Costanti e tipi base | Sostituire `DEG_TO_RAD`, `2400000.5`, `0.01720209895` con `astdyn::constants::*` e `astdyn::time::mjd_to_jd`; usare type alias AstDyn (MJD, Radians) nelle nuove firme. |
| **2** | `astdyn_interface` | Rimuovere `keplerianToCartesianElem` / `cartesianToKeplerianElem` duplicati; usare `astdyn::propagation::keplerian_to_cartesian` e `cartesian_to_keplerian`; conversione eclittico↔equatoriale tramite coordinates/obliquità AstDyn. |
| **3** | Phase1 / Phase2 | Epoch e tempo in MJD con alias; uso esclusivo di HighPrecisionPropagator e tipi AstDyn per elementi; nessuna rotazione manuale. |
| **4** | Propagazione orbitale | Sostituire `orbit_propagator` / `gauss_asteroid_position` con propagatori AstDyn dove possibile; eliminare duplicati (Kepler, conversioni). |
| **5** | Ephemeris e time | Centralizzare scale e conversioni in `astdyn::time`; annotare TDB vs UTC dove necessario. |

---

## 6. Checklist di validazione

Prima di considerare conclusa l’integrazione, rispondere **Sì** a:

- [ ] Sono stati rimossi i `double` nudi dalle firme che trattano dati astronomici (sostituiti con alias AstDyn o tipi espliciti)?
- [ ] Tutte le rotazioni di frame passano da `astdyn::coordinates` (o API AstDyn documentate)?
- [ ] Il codice è leggibile e ogni funzione è sotto le 15 righe (o spezzata in sottofunzioni)?
- [ ] Si usa `std::expected`, `std::optional` o `astdyn::Result` per i fallimenti dei calcoli fisici/parse?

---

## 7. Riferimenti rapidi

- **Tipi da usare in modo diretto** (nessun wrapper): usare i tipi AstDyn come tipi propri del programma. Attualmente: `astdyn::Vector3d`, `astdyn::MJD`, `astdyn::Radians`, `astdyn::propagation::KeplerianElements`, `astdyn::propagation::CartesianElements` (e quando presenti: `astdyn::types::Vector3`, `astdyn::utils::Instant`).
- **Costanti**: `astdyn::constants::GMS`, `DEG_TO_RAD`, `RAD_TO_DEG`, `JD2000`, `MJD2000`, `K_GAUSS`, `PI`, `TWO_PI`.
- **Tempo**: `astdyn::time::mjd_to_jd`, `jd_to_mjd`, `utc_to_tdb`, `tt_to_tdb`.
- **Elementi**: `astdyn::propagation::KeplerianElements`, `CartesianElements`; conversioni `keplerian_to_cartesian`, `cartesian_to_keplerian`, `mean_to_osculating`, `osculating_to_mean`.
- **Risultati**: `astdyn::Result<T>` in `astdyn/core/Types.hpp` per fallimenti con messaggio.
