# Test posizione asteroide con API AstDyn

## Eseguibile

`tests/test_astdyn_asteroid_position` (da `build/`: `./tests/test_astdyn_asteroid_position`).

## Scopo

Verifica il calcolo della posizione dell’asteroide usando l’API AstDyn come da guida per **calcoli scientifici, occultazioni e previsioni a lungo termine** (perturbazioni planetarie).

## Workflow implementato

1. **PropagatorSettings**: `include_planets = true`, `include_relativity = true`, perturbatori attivi per i pianeti principali.
2. **PlanetaryEphemeris** con **DE441Provider** (file SPK DE440/DE441).
3. **Integratore**: di default **RKF78** (veloce); opzionale **GaussIntegrator** (symplectic, più lento).
4. **Propagator** con `propagate_cartesian(initial_state, target_mjd)`.
5. **Metodo 2**: **AstDynEngine** con `set_initial_orbit`, `propagate_to` (confronto con Metodo 1).

## Utilizzo

```bash
# Da build/ (cerca automaticamente ../tests/reference_data)
./tests/test_astdyn_asteroid_position [path/to/de441.bsp]

# Con directory riferimenti esplicita
./tests/test_astdyn_asteroid_position [bsp_path] <ref_dir>
# es: ./tests/test_astdyn_asteroid_position ../tests/reference_data
#     ./tests/test_astdyn_asteroid_position /path/to/de440.bsp ../tests/reference_data
```

- **Elementi**: letti da `asteroid_elements_2026mar10.txt` in `ref_dir` (formato key=value: epoch_jd, a_au, h, k, p, q, lambda_rad, number). Se il file non si trova il test termina con errore.
- **ref_dir**: se omesso viene cercato in `tests/reference_data`, `reference_data`, `../tests/reference_data`; oppure impostare `IOCCULTCALC_REFERENCE_DATA`.

- **Path SPK**: se omesso usa `$HOME/.ioccultcalc/ephemerides/de440.bsp` oppure la variabile `DE441_BSP`.
- **GaussIntegrator**: per usare Gauss (implicito, symplectic) invece di RKF78:
  ```bash
  ASTDYN_USE_GAUSS=1 ./tests/test_astdyn_asteroid_position
  ```
  Nota: la propagazione con Gauss può richiedere molto più tempo (349 giorni con step impliciti).

## Dati di test

- **Elementi**: da `tests/reference_data/asteroid_elements_2026mar10.txt` (equinoctial: epoch_jd, a_au, h, k, p, q, lambda_rad). Convertiti in Keplerian con `equinoctial_to_keplerian` per la propagazione.
- **Asteroide**: 433 Eros (number=433 nel file).
- **Epoca target**: JD 2461109.5 (2026-Mar-10 00:00 TDB).

## Riferimenti

- Costanti: `astdyn/include/astdyn/core/Constants.hpp` (GMS, AU, ecc.).
- Coordinate: il propagator AstDyn integra nel frame delle effemeridi (DE441 restituisce equatoriale J2000).
- Per output in eclittica si può applicare la rotazione di obliquità (es. come in `test_jpl_consistency_full`).
