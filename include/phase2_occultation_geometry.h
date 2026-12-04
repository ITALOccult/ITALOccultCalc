/**
 * @file phase2_occultation_geometry.h
 * @brief Header per FASE 2: Geometria precisa e calcolo ombra
 */

#pragma once

#include <memory>
#include <vector>
#include "phase1_candidate_screening.h" // Per CandidateStar
#include "ioccultcalc/geocentric_state_provider.h"

namespace ioccultcalc {
class AstDynWrapper; // forward decl (setAstDynWrapper is no-op; implementation uses Phase2AstDynAdapter)

struct ShadowPoint {
    double mjd_tdb;
    double lat_deg;
    double lon_deg;
    double star_alt_deg;
    
    // Limiti Nord/Sud 1-sigma (incertezza orbitale)
    double north_lat_deg, north_lon_deg;
    double south_lat_deg, south_lon_deg;
    
    // Margini geometrici (raggio asteroide)
    double geonorth_lat_deg, geonorth_lon_deg;
    double geosouth_lat_deg, geosouth_lon_deg;
};

struct Phase2OccultationEvent {
    long long star_id;
    /** Tempo del Closest Approach in MJD TDB (stessa scala di closest_approach_mjd in CandidateStar). */
    double t_ca_mjd;      // Tempo del Closest Approach
    double min_dist_mas;  // Distanza minima in milliarcosecondi
    double duration_sec;  // Durata stimata occultazione
    std::vector<ShadowPoint> shadow_path;
    bool is_valid = false;
    
    // Additional fields for CA report
    std::string utc_string;
    double mjd_tdb;
    double star_ra_deg;
    double star_dec_deg;
    double asteroid_ra_deg;
    double asteroid_dec_deg;
    double closest_approach_arcsec;
    double asteroid_distance_au;
    
    // Besselian elements at CA
    double besselian_x;
    double besselian_y;
    double besselian_dx;
    double besselian_dy;
    
    // Substellar/Subsolar points
    double substellar_lon_deg;
    double substellar_lat_deg;
    double subsolar_lon_deg;
    double subsolar_lat_deg;
    
    // Apparent positions
    double star_app_ra_deg;
    double star_app_dec_deg;
};

struct Phase2Config {
    double search_window_sec = 600.0; // +/- 10 minuti intorno al CA di Fase 1
    double precision_goal_mas = 0.1;
    bool compute_shadow = true;
    bool refine_orbit = false;   // Se vero, esegue il fit con le ultime N osservazioni
    int last_n_obs = 50;         // Numero di osservazioni da usare per il fit
    /** Se vero, scarica elementi osculanti da JPL Horizons all'epoca CA.
     *  Ordine: se entrambi refine_orbit e use_horizons sono true, viene eseguito prima
     *  refine_orbit, poi fetch Horizons (orbita finale = Horizons). */
    bool use_horizons = false;
};

class Phase2OccultationGeometry {
public:
    Phase2OccultationGeometry();
    ~Phase2OccultationGeometry();

    /**
     * @brief Processa i candidati di Fase 1 per trovare la geometria esatta
     */
    std::vector<Phase2OccultationEvent> calculatePreciseGeometry(
        const std::vector<CandidateStar>& candidates,
        const Phase2Config& config);

    // Compatibilità API
    /**
     * @brief Carica elementi orbitali dal database JSON locale
     */
    bool loadAsteroidFromJSON(int asteroid_number, const std::string& json_path = "");
    bool loadAsteroidFromDB(int asteroid_number);
    bool loadAsteroidFromEQ1(int asteroid_number, const std::string& eq1_path);
    bool setAsteroidElements(const class AstDynEquinoctialElements& elements);

    void setAstDynWrapper(std::shared_ptr<AstDynWrapper> wrapper);
    void setSPKReader(std::shared_ptr<class ISPReader> reader);

private:
    class Impl;
    std::unique_ptr<Impl> pimpl_;
};

} // namespace ioccultcalc
