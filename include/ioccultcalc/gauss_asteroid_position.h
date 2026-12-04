/**
 * @file gauss_asteroid_position.h
 * @brief Calcolo posizione asteroide con integratore di Gauss (DE441, perturbazioni complete).
 *
 * Segue la guida per massima precisione:
 * - Efemeridi JPL DE441 (stati cartesiani)
 * - PropagatorSettings: tutti i pianeti, relatività (PPN), Luna, asteroidi (AST17)
 * - GaussIntegrator con tolleranza ~1e-15, step 0.05–20 giorni
 * - Epoche in TDB (MJD o JD); frame ICRF/J2000 centrato sul Sole.
 */

#ifndef IOCCULTCALC_GAUSS_ASTEROID_POSITION_H
#define IOCCULTCALC_GAUSS_ASTEROID_POSITION_H

#include "ioccultcalc/orbital_elements.h"
#include "ioccultcalc/orbit_propagator.h"
#include "ioccultcalc/types.h"
#include <memory>
#include <string>

namespace ioccultcalc {

/**
 * @brief Calcolatore di posizione asteroide con metodo di Gauss (AstDyn).
 *
 * Utilizza:
 * - DE441Provider per efemeridi planetarie
 * - GaussIntegrator (implicito, symplectic)
 * - PropagatorSettings con perturbazioni planetarie, relatività, Luna, AST17
 *
 * Input: stato iniziale (cartesiano o equinoziali) e epoca target (JD TDB).
 * Output: OrbitState (posizione e velocità in AU, AU/day, frame ICRF J2000).
 *
 * @note Richiede il file .bsp JPL DE441 (es. de440.bsp / lnxf8000.441).
 * @note Per close approaches ridurre step_max nei parametri dell'integratore.
 */
class GaussAsteroidPositionCalculator {
public:
    /**
     * @brief Parametri per l'integratore di Gauss (massima precisione).
     */
    struct GaussParams {
        double initial_step = 1.0;    ///< Passo iniziale [giorni]
        double tolerance = 1e-6;     ///< Tolleranza errore (SABA4: 1e-12 troppo stretta, blocca)
        double min_step = 1e-6;      ///< Passo minimo [giorni]
        double max_step = 20.0;      ///< Passo massimo [giorni] (ridurre per close approaches)
        int max_newton_iter = 5;     ///< Iterazioni Newton per sistema implicito
    };

    /**
     * @brief Costruttore.
     * @param de441_bsp_path Path al file .bsp JPL DE441 (preferito) o DE440 (es. de441.bsp, de440.bsp in $HOME/.ioccultcalc/ephemerides/).
     * @param asteroid_spk_path Path opzionale al kernel SPK asteroidi (es. codes_300ast.bsp) per AST17.
     */
    explicit GaussAsteroidPositionCalculator(const std::string& de441_bsp_path,
                                            const std::string& asteroid_spk_path = "");

    /**
     * @brief Distruttore (default).
     */
    ~GaussAsteroidPositionCalculator();

    // Non copiabile
    GaussAsteroidPositionCalculator(const GaussAsteroidPositionCalculator&) = delete;
    GaussAsteroidPositionCalculator& operator=(const GaussAsteroidPositionCalculator&) = delete;

    /**
     * @brief Calcola posizione e velocità a epoca target partendo da stato cartesiano iniziale.
     * @param initial_state Stato iniziale (posizione/velocità in AU, AU/day; epoca in JD TDB).
     * @param target_jd_tdb Epoca target (Julian Date TDB).
     * @return Stato orbitale all'epoca target (ICRF J2000, eliocentrico).
     */
    OrbitState computePosition(const OrbitState& initial_state, double target_jd_tdb) const;

    /**
     * @brief Calcola posizione e velocità a epoca target partendo da elementi equinoziali.
     * Converte equinoziali → kepleriani → cartesiani all'epoca degli elementi, poi propaga.
     * @param elements Elementi equinoziali (epoca in elements.epoch; frame ECLITTICO J2000).
     * @param target_jd_tdb Epoca target (Julian Date TDB).
     * @return Stato orbitale all'epoca target (ICRF J2000, eliocentrico).
     */
    OrbitState computePositionFromEquinoctial(const AstDynEquinoctialElements& elements,
                                              double target_jd_tdb) const;

    /**
     * @brief Abilita Yarkovsky e imposta parametro A2 [AU/day² a 1 AU].
     */
    void setYarkovskyA2(double a2);

    /**
     * @brief Imposta parametri dell'integratore di Gauss (prima della prima propagazione).
     */
    void setGaussParams(const GaussParams& params);

    /**
     * @brief Ritorna statistiche dell'ultima propagazione (passi accettati, valutazioni funzione).
     */
    struct Statistics {
        int steps_accepted = 0;
        int function_evaluations = 0;
    };
    Statistics lastStatistics() const;

private:
    struct Impl;
    std::unique_ptr<Impl> impl_;
};

} // namespace ioccultcalc

#endif // IOCCULTCALC_GAUSS_ASTEROID_POSITION_H
