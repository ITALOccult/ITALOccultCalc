/**
 * @file asteroid_perturbations_spk.h
 * @brief Perturbazioni asteroidali da effemeridi SPK (posizioni da kernel CSPICE)
 *
 * Carica dinamicamente gli asteroidi da un file SPK (es. codes_300ast_20100725.bsp),
 * filtra solo corpi asteroidali, e calcola l'accelerazione gravitazionale
 * (termine diretto + indiretto) usando masse da tabella (Baer et al., JPL).
 */

#ifndef IOCCULTCALC_ASTEROID_PERTURBATIONS_SPK_H
#define IOCCULTCALC_ASTEROID_PERTURBATIONS_SPK_H

#include "ioccultcalc/types.h"
#include <memory>
#include <string>
#include <vector>

namespace ioccultcalc {

class SPICESPKReader;

/**
 * @brief Modello perturbazioni asteroidi da SPK
 *
 * Usa posizioni da kernel SPK e masse da tabella per calcolare
 * l'accelerazione su un target (eliocentrica). Supporta selezione
 * intelligente (massa/distanza, top-N) per performance.
 */
class AsteroidPerturbationsSPK {
public:
    AsteroidPerturbationsSPK();
    ~AsteroidPerturbationsSPK();

    /**
     * @brief Carica kernel SPK asteroidi ed estrae lista corpi
     * @param spk_path Path al file SPK (es. codes_300ast_20100725.bsp)
     * @return true se caricato con successo
     */
    bool loadFromSPK(const std::string& spk_path);

    /**
     * @brief Accelerazione gravitazionale su target (eliocentrico)
     * @param target_pos Posizione target in AU (eliocentrica)
     * @param jd Julian Date (TDB)
     * @return Accelerazione in AU/day² (termine diretto + indiretto)
     */
    Vector3D getAcceleration(const Vector3D& target_pos, double jd) const;

    /**
     * @brief Come getAcceleration ma considerando solo asteroidi "rilevanti"
     * (massa > soglia, distanza < max_distance, top max_asteroids per influenza)
     */
    Vector3D getAccelerationSelected(const Vector3D& target_pos, double jd,
                                     double min_mass_solar,
                                     double max_distance_au,
                                     int max_asteroids) const;

    bool isLoaded() const;
    /** Numero di asteroidi disponibili nello SPK (dopo filtro esclusione pianeti/Luna) */
    size_t asteroidCount() const;

    /** Massa in masse solari (0 se sconosciuta). NAIF ID es. 2000001 = Ceres. */
    static double getAsteroidMassSolar(int naif_id);

private:
    class Impl;
    std::unique_ptr<Impl> pImpl;
};

/**
 * @brief Configurazione modello perturbazioni asteroidi per alta precisione
 */
struct AsteroidPerturbationConfig {
    enum Model {
        NONE,            /// Nessuna perturbazione asteroidale
        AST17_ANALYTIC,  /// 17 asteroidi massivi (lista fissa, come OrbFit)
        SPK_FULL         /// Ephemeris completa da SPK (tutti i corpi nel kernel)
    };
    Model model = SPK_FULL;
    std::string asteroid_spk_path = "codes_300ast_20100725.bsp";
    /** Soglia massa minima (masse solari) per includere asteroide */
    double min_perturbation_mass_solar = 1e-12;
    /** Distanza massima (AU) target-asteroide per includere */
    double max_perturbation_distance_au = 10.0;
    /** Limite numero asteroidi per step (0 = nessun limite) */
    int max_asteroids_per_step = 50;
};

} // namespace ioccultcalc

#endif // IOCCULTCALC_ASTEROID_PERTURBATIONS_SPK_H
