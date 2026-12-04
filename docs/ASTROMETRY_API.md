# Astrometry API: Guida all'uso

**Regole di integrazione (IOccultCalc):**
- **Divieto assoluto** di utilizzare il wrapper (AstDynWrapper / italoccultlibrary) per l’astrometria.
- **Non modificare la libreria** (submodule `external/ITALOccultLibrary`).
- L’**API Astrometry** (AstrometryReducer / modulo astrometrico) **verrà fornita** dalla libreria; usarla quando disponibile, senza sostituirla con altri layer.

---

L'API **AstrometryReducer** è progettata per calcolare le posizioni apparenti (osservate) di un asteroide applicando tutte le correzioni fisiche necessarie per ottenere una precisione sub-milliarcosecondo (mas).

---

## 1. Includi gli header necessari

Per utilizzare l'API, includi il modulo astrometrico e le configurazioni dell'engine:

```cpp
#include "astdyn/astrometry/Astrometry.hpp"
#include "astdyn/AstDynEngine.hpp"
#include "src/utils/time_types.hpp"
#include "src/types/orbital_state.hpp"
```

---

## 2. Configura le impostazioni

Puoi personalizzare quali correzioni applicare tramite **AstrometricSettings**:

```cpp
using namespace astdyn::astrometry;

AstrometricSettings settings;
settings.light_time_correction = true;           // Correzione tempo di luce (iterativa)
settings.stellar_aberration = true;               // Aberrazione stellare annuale
settings.frame_conversion_to_equatorial = true;   // Output in GCRF (RA/Dec J2000)
```

---

## 3. Esempio di calcolo

L'API utilizza `std::expected` per gestire i risultati in modo moderno e sicuro.

```cpp
// 1. Definisci l'orbita iniziale (Kepleriana in Eclittica J2000)
astdyn::types::OrbitalState<astdyn::core::ECLIPJ2000, astdyn::types::KeplerianTag> initial_orbit({
    2.76,  // a [AU]
    0.07,  // e
    10.59, // i [rad]
    1.39,  // RAAN [rad]
    1.27,  // Arg. Peri [rad]
    0.0    // Mean Anomaly [rad]
});

// 2. Imposta l'epoca e la configurazione dell'engine (per la propagazione e DE441)
auto t_obs = astdyn::utils::Instant::from_mjd(astdyn::utils::ModifiedJulianDate(60000.0));

astdyn::AstDynConfig config;
config.ephemeris_file = "path/to/de441.bsp";   // Obbligatorio per correzioni accurate

// Integratore: "RK4", "RKF78", "SABA4", "GAUSS", "RADAU"
config.integrator_type = "RKF78";
config.initial_step_size = 0.1;   // giorni
config.tolerance = 1e-12;

// Modello di forze (propagator_settings)
config.propagator_settings.include_planets = true;
config.propagator_settings.include_relativity = true;
config.propagator_settings.perturb_mercury = false;
config.propagator_settings.perturb_venus = true;
config.propagator_settings.perturb_earth = true;
config.propagator_settings.perturb_mars = true;
config.propagator_settings.perturb_jupiter = true;
config.propagator_settings.perturb_saturn = true;
config.propagator_settings.perturb_uranus = true;
config.propagator_settings.perturb_neptune = true;
config.propagator_settings.include_asteroids = false;

// 3. Esegui il calcolo
auto result = AstrometryReducer::compute_observation(
    initial_orbit,
    t_obs,
    config,
    settings
);

// 4. Gestisci il risultato
if (result) {
    const auto& obs = *result;
    std::cout << "RA: " << obs.ra.value << " rad" << std::endl;
    std::cout << "Dec: " << obs.dec.value << " rad" << std::endl;
    std::cout << "Distanza: " << obs.distance.value << " m" << std::endl;
} else {
    // Gestione errore (esempio: file effemeridi non trovato)
    std::cerr << "Errore nel calcolo astrometrico!" << std::endl;
}
```

---

## 3.1 Integratore e modello di forze (AstDynConfig)

**Sì:** l’API Astrometry permette di scegliere integratore e modello di forze tramite **AstDynConfig** passato a `compute_observation`. L’engine usa questa config per costruire il propagatore usato nella correzione di light-time.

| Campo | Ruolo | Valori tipici |
|-------|--------|----------------|
| **integrator_type** | Integratore numerico | `"RK4"`, `"RKF78"`, `"SABA4"`, `"GAUSS"`, `"RADAU"` |
| **initial_step_size** | Passo iniziale [giorni] | 0.1, 0.5, 1.0 |
| **tolerance** | Tolleranza integrazione | 1e-12 |
| **propagator_settings.include_planets** | Perturbazioni planetarie | true/false |
| **propagator_settings.include_relativity** | Correzione relativistica | true/false |
| **propagator_settings.perturb_venus** … **perturb_neptune** | Singoli pianeti | true/false |
| **propagator_settings.include_asteroids** | Asteroidi massivi | true/false |

Esempio: solo Sole (Kepler) si ottiene con `include_planets = false`; modello completo con `include_planets = true`, `include_relativity = true` e integratore `"RKF78"` o `"SABA4"`.

---

## Protocollo CTFYH e precisione

- **Correzione tempo di luce**: l'algoritmo esegue internamente 3 iterazioni  
  \(\tau_{i+1} = \frac{|\vec{r}_{\mathrm{ast}}(t - \tau_i) - \vec{r}_{\mathrm{earth}}(t)|}{c}\).  
  La posizione della Terra è fissa al tempo di ricezione \(t\), mentre l'asteroide viene propagato indietro fino all'istante di emissione della luce.

- **Aberrazione stellare**: viene applicata la formula relativistica completa (Lorentz-invariant), che considera sia la velocità vettoriale della Terra che il tempo di propagazione verso l'osservatore.

- **Frame mapping**: se `frame_conversion_to_equatorial` è attivo, il risultato (RA, Dec) è garantito nel sistema **GCRF (Equatoriale J2000)**, anche se l'orbita iniziale e la propagazione sono in Eclittica.

---

## Note importanti

| Aspetto | Dettaglio |
|--------|-----------|
| **DE441** | È indispensabile che il path del file DE441 sia corretto in `AstDynConfig::ephemeris_file`. Senza di esso, la posizione della Terra non può essere calcolata e la funzione restituirà un errore `EphemerisUnavailable`. |
| **Tipi forti** | Si usano `core::Radian`, `core::Meter` e `core::MilliArcSecond` per evitare errori tra gradi, radianti, metri e AU. |

---

## Riferimenti nel codebase attuale

- **AstDynConfig**: `external/ITALOccultLibrary/astdyn/include/astdyn/AstDynEngine.hpp` — già espone `ephemeris_file`, `integrator_type`, `light_time_correction`, `aberration_correction`.
- **Tipi angolari**: `astdyn::Radians`, `astdyn::MilliArcSecond`, `astdyn::ArcSecond` in `astdyn/core/Types.hpp`.
- **Conversione eclittica → equatoriale**: `astdyn::coordinates::ReferenceFrame::ecliptic_to_j2000()` in `astdyn/coordinates/ReferenceFrame.hpp`.
- **Light-time e confronto con JPL**: logica analoga in `astdyn/benchmarks/compare_jpl_horizons.cpp` (Terra a \(t\), asteroide a \(t-\tau\), \(\tau = \mathrm{distanza}/c\)).

---

*Documento di specifica e guida all’uso per l’API AstrometryReducer. L’implementazione può essere aggiunta in `astdyn/astrometry/` quando prevista dal piano di integrazione.*
