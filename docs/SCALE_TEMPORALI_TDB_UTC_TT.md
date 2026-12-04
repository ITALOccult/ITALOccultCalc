# Scale temporali nei flussi IOccultCalc / AstDyn

Breve nota su dove si usano **TDB**, **UTC** e **TT** nei moduli principali, per coerenza con le effemeridi (JPL DE441, Horizons) e con AstDyn.

---

## Scale di riferimento

| Scala | Uso principale |
|-------|----------------|
| **TDB** (Barycentric Dynamical Time) | Effemeridi JPL (DE441, Horizons), elementi orbitali osculanti, propagazione N-body. È il tempo delle equazioni del moto nel sistema solare. |
| **TT** (Terrestrial Time) | Tempo sulla Terra senza leap second (TT = TAI + 32.184 s). Usato come intermediario UTC ↔ TDB. |
| **UTC** | Osservazioni (date/orari in tempo civile), output per l’utente. |

Conversioni: `TimeUtils::utcToTT`, `TimeUtils::ttToTDB`, `TimeUtils::utcToTDB`; inverse dove servono.

---

## Dove si usa cosa

| Modulo | Scala input | Scala output / interna |
|--------|-------------|-------------------------|
| **Phase1** (`phase1_candidate_screening`) | Config in MJD TDB (`start_mjd_tdb`, `end_mjd_tdb`) | HighPrecisionPropagator e `calculateGeocentricObservation` usano JD TDB. |
| **Phase2** (`phase2_occultation_geometry`) | Elementi e epoca in MJD TDB; osservazioni in UTC | AstDynWrapper/HighPrecisionPropagator in TDB; conversioni light-time in TDB. |
| **Ephemeris** (`ephemeris.cpp`) | JD/MJD per posizione asteroide | Effemeridi pianeti (JPL/DE) in TDB; tempo di propagazione in TDB. |
| **Propagatori** (AstDyn `HighPrecisionPropagator`, `Propagator`) | Epoch e target in **MJD TDB** | Integrazione e stati in TDB. |
| **time_utils** | JD in qualsiasi scala (ISO/UTC in input per `isoToJD`) | GMST/LST in radianti; `mjdToUtcString` assume MJD UTC in input. |
| **Osservazioni RWO / MPC** | Date in **UTC** (MJD UTC) | Per fit orbitale si converte a TDB dove richiesto da AstDyn/OrbitFitAPI. |

---

## Conversioni MJD/JD

- **JD ↔ MJD**: `astdyn::time::mjd_to_jd`, `astdyn::time::jd_to_mjd` (offset 2400000.5).
- **J2000**: `astdyn::constants::JD2000` = 2451545.0; `MJD2000` = 51544.5.

In `time_utils.cpp` le costanti angolari e la conversione MJD→JD sono allineate a `astdyn::constants` e `astdyn::time` (Fase 5).
