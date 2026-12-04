# Pipeline calcolo asteroide e confronto con JPL

## Schema della pipeline (test_jpl_consistency_full)

```
┌─────────────────────────────────────────────────────────────────────────────┐
│  INPUT                                                                       │
│  • asteroid_elements_2026mar10.txt                                          │
│    epoch_jd, a_au, h, k, p, q, lambda_rad (equinoctial, frame ECLITTICO J2000)│
│  • JD target = 2461109.5 (2026-Mar-10 00:00 TDB)                             │
└─────────────────────────────────────────────────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────────┐
│  OrbitPropagator::elementsToState(elem)  [orbit_propagator.cpp]             │
│  • Legge elementi equinoziali (eclittica J2000)                              │
│  • Propaga 2-body a epoca elem.epoch (stato iniziale) → pos_ecl, vel_ecl    │
│  • Converte stato ECLITTICO → EQUATORIALE (rotazione obliquità ε)            │
│  • Restituisce OrbitState(epoch, position_equ, velocity_equ)                │
└─────────────────────────────────────────────────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────────┐
│  OrbitPropagator::propagate(initialState, targetEpoch)                       │
│  • Integrazione numerica (RKF78) da epoch a JD 2461109.5                     │
│  • computeAcceleration(jd, pos, vel): Sole + pianeti + asteroidi massivi    │
│  • Pianeti da SPICE (getPlanetPosition) → frame ICRF (equatoriale)           │
│  • Tutto in frame EQUATORIALE → stato finale in EQUATORIALE                  │
└─────────────────────────────────────────────────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────────┐
│  OUTPUT OrbitPropagator                                                      │
│  • state.position, state.velocity in frame EQUATORIALE (ICRF/J2000)          │
└─────────────────────────────────────────────────────────────────────────────┘
                                      │
                    ┌─────────────────┴─────────────────┐
                    ▼                                   ▼
┌──────────────────────────────┐     ┌──────────────────────────────────────────┐
│  Confronto con GOLDEN        │     │  Confronto con JPL Horizons               │
│  (regressione)               │     │  jpl_horizons_asteroid_2026mar10.txt      │
│  • Golden salvato in         │     │  • Riferimento in ECLITTICO J2000          │
│    EQUATORIALE (come output  │     │  • Se confrontiamo senza conversione      │
│    del propagator)           │     │    → ERRORE: equatoriale vs eclittico      │
│  • OK confronto diretto     │     │  • FIX: convertire nostro stato           │
│                              │     │    Equatoriale → Eclittico prima del     │
│                              │     │    confronto (Coordinates::equatorialTo  │
│                              │     │    Ecliptic)                             │
└──────────────────────────────┘     └──────────────────────────────────────────┘
```

## Problema principale: frame di confronto

| Fonte    | Frame stato      | Note                          |
|----------|------------------|-------------------------------|
| Nostro   | **Equatoriale**  | Output di `prop.propagate()`  |
| JPL ref  | **Eclittico**    | Horizons "Ecliptic J2000"     |
| Golden   | **Equatoriale**  | Salvato da nostro output (stato del propagator) |

Confrontare direttamente nostro stato con JPL (entrambi in AU, AU/day) **senza convertire** il nostro in eclittica produce differenze enormi (soprattutto in Z e nelle componenti Y/Z), perché l’obliquità è ~23.4°.

**Correzione**: prima del confronto con JPL, convertire `state.position` e `state.velocity` da equatoriale a eclittica con `Coordinates::equatorialToEcliptic(..., jdRef)` (e la stessa rotazione per la velocità).

## Altri possibili fattori di discrepanza

1. **Epoca elementi**  
   Elementi a epoch 2460760.5 (2025-May-05); propagazione ~349 giorni. Se gli elementi sono poco aggiornati o da fonte diversa (MPC vs JPL), la differenza può crescere.

2. **Conversione Keplerian → equinoctial**  
   Il file `asteroid_elements_2026mar10.txt` riporta h,k,p,q,lambda “convertiti” da Keplerian. Verificare che le convenzioni (es. segno di p,q, lambda = mean longitude) coincidano con `elementsToState` (stile OrbFit prop2b).

3. **Tempo**  
   JD 2461109.5 come TDB. Horizons può usare TDB o UT; confermare che il riferimento JPL sia nello stesso sistema temporale.

4. **Effetti fisici**  
   Modello: Sole + perturbazioni planetarie (DE440/441) + asteroidi massivi (AST17). JPL può usare un set diverso (es. più asteroidi, Luna, relatività). Differenze tipiche da aspettarsi: ordine 1e-5–1e-4 AU dopo ~1 anno.

5. **Ephemeris**  
   Pianeti da SPICE (es. de440.bsp) vs DE441 su Horizons: piccole differenze sulle posizioni planetarie e quindi sulle perturbazioni.

## Riepilogo azioni

| Azione | Dove | Descrizione |
|--------|------|-------------|
| **Obbligatorio** | `test_jpl_consistency_full.cpp` | Convertire stato asteroide da equatoriale a eclittica prima del confronto con JPL (solo quando `hasJplRef`). |
| Opzionale | Report test | Scrivere in report se il confronto è in Eclittica (JPL) o Equatoriale (golden). |
| Verifica | `orbit_propagator.cpp` | Documentare in commento che `propagate()` restituisce stato in **EQUATORIALE** (ICRF J2000). |
