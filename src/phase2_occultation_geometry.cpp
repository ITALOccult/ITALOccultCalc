/**
 * @file phase2_occultation_geometry.cpp
 * @brief Implementazione FASE 2 - AstDyn Native & GSS Optimization
 */

#include "phase2_occultation_geometry.h"
#include "topocentric.h"
#include "ioccultcalc/phase2_astdyn_adapter.h"
#include "ioccultcalc/geocentric_state_provider.h"
#include <astdyn/api/OrbitFitAPI.hpp>
#include <astdyn/propagation/OrbitalElements.hpp>
#include <astdyn/core/Constants.hpp>
// Forward declare OccultationAnalyzer to avoid ShadowPoint redefinition conflict
namespace ioccultcalc { class OccultationAnalyzer; }
#include <cmath>
#include <iostream>
#include <iomanip>
#include <algorithm>
#include <chrono>
#include <functional>
#include <nlohmann/json.hpp>
#include <fstream>
#include "ioccultcalc/types.h"
#include "ioccultcalc/mpc_client.h"
#include "ioccultcalc/astdyn_interface.h"
#include "ioccultcalc/orbital_elements.h"
#include "ioccultcalc/asteroid_sqlite_db.h"
#include "ioccultcalc/jpl_horizons_client.h"

// Include OccultationAnalyzer implementation after Phase2 structures
#include "ioccultcalc/occultation_analyzer.h"

namespace ioccultcalc {

namespace ac = astdyn::constants;

// Distanza angolare tra due punti (RA/Dec in gradi)
double angularDistanceDeg(double ra1, double dec1, double ra2, double dec2) {
    double r1 = ra1 * ac::DEG_TO_RAD;
    double d1 = dec1 * ac::DEG_TO_RAD;
    double r2 = ra2 * ac::DEG_TO_RAD;
    double d2 = dec2 * ac::DEG_TO_RAD;
    double cos_dist = std::sin(d1) * std::sin(d2) + std::cos(d1) * std::cos(d2) * std::cos(r1 - r2);
    if (cos_dist > 1.0) cos_dist = 1.0;
    if (cos_dist < -1.0) cos_dist = -1.0;
    return std::acos(cos_dist) * ac::RAD_TO_DEG;
}

class Phase2OccultationGeometry::Impl {
public:
    std::shared_ptr<Phase2AstDynAdapter> provider;
    std::string object_name;
    double H_ = 0, G_ = 0.15, diameter_km_ = 0;
    double last_a_ = 0, last_e_ = 0, last_i_ = 0, last_Omega_ = 0, last_omega_ = 0, last_M_ = 0, last_epoch_mjd_ = 0;

    Impl() {
        std::cout << "[Phase2OccultationGeometry] Constructor started." << std::endl;
        provider = std::make_shared<Phase2AstDynAdapter>();
        std::cout << "[Phase2OccultationGeometry] Constructor finished." << std::endl;
    }

    void refineOrbit(const Phase2Config& config) {
        if (!config.refine_orbit) return;
        if (object_name.empty()) return;
        std::string designation = object_name;

        std::cout << "[PHASE2] Refining orbit for asteroid " << designation 
                  << " using last " << config.last_n_obs << " observations..." << std::endl;

        try {
            MPCClient mpc;
            ObservationSet obsSet = mpc.getRecentObservations(designation, config.last_n_obs);
            
            if (obsSet.observations.empty()) {
                std::cerr << "[PHASE2] No observations found for refinement." << std::endl;
                return;
            }

            std::cout << "[PHASE2] Retrieved " << obsSet.observations.size() << " observations. "
                      << "Time range: MJD " << (obsSet.observations.front().epoch.jd - 2400000.5)
                      << " to " << (obsSet.observations.back().epoch.jd - 2400000.5) << std::endl;

            std::vector<RWOObservation> rwoList;
            for (const auto& obs : obsSet.observations) {
                RWOObservation rwo;
                rwo.designation = designation;
                rwo.mjd_utc = obs.epoch.jd - 2400000.5;
                rwo.ra_deg = obs.obs.ra * ac::RAD_TO_DEG;
                rwo.dec_deg = obs.obs.dec * ac::RAD_TO_DEG;
                rwo.ra_sigma_arcsec = 0.5; // Default if not available
                rwo.dec_sigma_arcsec = 0.5;
                rwo.obs_code = obs.observatoryCode;
                rwoList.push_back(rwo);
            }

            AstDySElements initial;
            initial.name = designation;
            initial.a = last_a_;
            initial.e = last_e_;
            initial.i = last_i_ * ac::RAD_TO_DEG;
            initial.Omega = last_Omega_ * ac::RAD_TO_DEG;
            initial.omega = last_omega_ * ac::RAD_TO_DEG;
            initial.M = last_M_ * ac::RAD_TO_DEG;
            initial.epoch_mjd = last_epoch_mjd_;
            initial.H = H_;
            initial.G = G_;

            AstDynOrbitFitter fitter;
            fitter.setConvergenceTolerance(1e-10); // Better balance for 50 observations
            fitter.setVerbose(true); // Enable detailed convergence logging
            std::cout << "[PHASE2] Starting refined orbital fit (verbose mode)..." << std::endl;
            
            auto fitRes = fitter.fit(initial, rwoList);
            
            std::cout << "[PHASE2] Orbit fit completed. RMS=" << fitRes.rms_total_arcsec 
                      << " arcsec (" << fitRes.n_used << " obs used)" << std::endl;
            
            if (fitRes.n_used > 0) {
                const auto& fe = fitRes.fitted_elements;
                provider->setOrbit(fe.a, fe.e, fe.i * ac::DEG_TO_RAD, fe.Omega * ac::DEG_TO_RAD,
                                   fe.omega * ac::DEG_TO_RAD, fe.M * ac::DEG_TO_RAD, fe.epoch_mjd);
                last_a_ = fe.a; last_e_ = fe.e; last_i_ = fe.i * ac::DEG_TO_RAD;
                last_Omega_ = fe.Omega * ac::DEG_TO_RAD; last_omega_ = fe.omega * ac::DEG_TO_RAD;
                last_M_ = fe.M * ac::DEG_TO_RAD; last_epoch_mjd_ = fe.epoch_mjd;
                H_ = fe.H; G_ = fe.G;
            } else {
                std::cerr << "[PHASE2] WARNING: Orbit fit did not use any observations. Keeping initial orbit." << std::endl;
            }

        } catch (const std::exception& e) {
            std::cerr << "[PHASE2] Error during orbit refinement: " << e.what() << std::endl;
        }
    }

    void fetchHorizons(const std::vector<CandidateStar>& candidates, const Phase2Config& config) {
        if (!config.use_horizons || candidates.empty() || object_name.empty()) return;
        double target_mjd = candidates[0].closest_approach_mjd;
        double jd = target_mjd + 2400000.5;
        std::cout << "[PHASE2] Fetching osculating elements from JPL Horizons for " << object_name
                  << " at MJD " << std::fixed << std::setprecision(5) << target_mjd << "..." << std::endl;
        try {
            JPLHorizonsClient horizons;
            OrbitalElements oe = horizons.getOsculatingElements(object_name, JulianDate(jd));
            provider->setOrbit(oe.a, oe.e, oe.i, oe.Omega, oe.omega, oe.M, oe.epoch.jd - 2400000.5);
            last_a_ = oe.a; last_e_ = oe.e; last_i_ = oe.i; last_Omega_ = oe.Omega;
            last_omega_ = oe.omega; last_M_ = oe.M; last_epoch_mjd_ = oe.epoch.jd - 2400000.5;
            H_ = oe.H; G_ = oe.G;
            std::cout << "[PHASE2] Successfully initialized orbit from JPL Horizons." << std::endl;
        } catch (const std::exception& e) {
            std::cerr << "[PHASE2] WARNING: Failed to fetch JPL Horizons: " << e.what() << std::endl;
        }
    }

    Phase2OccultationEvent processSingleCandidate(const CandidateStar& star, const Phase2Config& config) {
        Phase2OccultationEvent event;
        event.star_id = star.source_id;

        // 0. REFINEMENT
        // Note: Refinement is now called once per session in calculatePreciseGeometry

        // 1. OTTIMIZZAZIONE GSS (Golden Section Search)
        // Cerchiamo il minimo della distanza angolare ICRF
        // Se star.closest_approach_mjd non è impostato da Phase 1, cerchiamo in tutto l'intervallo?
        // Assumiamo che star.closest_approach_mjd sia una stima valida (es. dal checkInitialCA)
        
        double t_ref = star.closest_approach_mjd;
        if (t_ref == 0) {
            // Candidato senza epoca CA valida (es. non da Phase1 o inserito a mano).
            // Evitare finestra intorno a MJD 0: segnalare evento non valido.
            event.is_valid = false;
            event.t_ca_mjd = 0;
            event.min_dist_mas = 0;
            std::cerr << "[PHASE2] Skip candidate star " << star.source_id
                      << ": closest_approach_mjd not set (t_ref==0). Set from Phase1 or provide valid MJD TDB." << std::endl;
            return event;
        }

        double t_start = t_ref - (config.search_window_sec / 86400.0);
        double t_end = t_ref + (config.search_window_sec / 86400.0);
        
        auto computeDist = [&](double mjd) {
            auto state = provider->getApparentStateGeocentric(mjd);
            return angularDistanceDeg(state.ra_deg, state.dec_deg, star.ra_deg, star.dec_deg);
        };

        // Algoritmo GSS per trovare il tempo esatto del CA
        double t_ca = findMinimumGSS(computeDist, t_start, t_end, 1e-9); // Precisione 
        double min_dist_deg = computeDist(t_ca);
        double min_dist_mas = min_dist_deg * 3600000.0;

        if (min_dist_mas < 10000.0) { // Log any CA within 10 arcsec
            std::cout << "[PHASE2] Candidate Star: " << star.source_id 
                      << " CA MJD: " << std::fixed << std::setprecision(5) << t_ca
                      << " Min Dist: " << std::fixed << std::setprecision(2) << min_dist_mas << " mas" << std::endl;
        } else {
             // Debug for large distance
             auto st = provider->getApparentStateGeocentric(t_ca);
             std::cout << "[PHASE2-DEBUG] Star ID: " << star.source_id 
                       << "\n   Star:     RA=" << star.ra_deg << " Dec=" << star.dec_deg
                       << "\n   Asteroid: RA=" << st.ra_deg << " Dec=" << st.dec_deg
                       << "\n   Dist:     " << min_dist_deg << " deg (" << min_dist_deg*3600.0 << " arcsec)" << std::endl;
        }

        // Fill results
        event.t_ca_mjd = t_ca;
        event.min_dist_mas = min_dist_deg * 3600000.0;
        event.star_id = star.source_id;
        event.mjd_tdb = t_ca;
        
        auto final_state = provider->getApparentStateGeocentric(t_ca);
        event.star_ra_deg = star.ra_deg;
        event.star_dec_deg = star.dec_deg;
        event.asteroid_ra_deg = final_state.ra_deg;
        event.asteroid_dec_deg = final_state.dec_deg;
        event.closest_approach_arcsec = min_dist_deg * 3600.0;

        // UTC conversion (simple format for now)
        event.utc_string = "MJD " + std::to_string(t_ca);

        // 2. VERIFICA E CALCOLO OMBRA
        if (event.min_dist_mas < 300000.0) { // Allarga la soglia per calcolare l'ombra per TUTTI gli eventi cercati (300")
            event.is_valid = (event.min_dist_mas < 1000.0);
            
            // Calcolo parametri ombra
            calculateShadowDetails(star, event, config);

            if (event.is_valid) {
                std::cout << "[PHASE2] Event Found! Star: " << star.source_id 
                          << " Min Dist: " << std::fixed << std::setprecision(2) 
                          << event.min_dist_mas << " mas" << std::endl;
            }
        }

        return event;
    }

    void calculateShadowDetails(const CandidateStar& star, Phase2OccultationEvent& event, const Phase2Config& config) {
        std::cout << "[PHASE2] Entering calculateShadowDetails for star " << star.source_id << std::endl;
        if (!config.compute_shadow) {
            std::cout << "[PHASE2] WARNING: compute_shadow is false!" << std::endl;
            return;
        }

        // Use OccultationAnalyzer for Besselian shadow path
        std::cout << "[PHASE2] Using Besselian elements for shadow path calculation" << std::endl;
        
        double diameter_km = diameter_km_;
        if (diameter_km <= 0) {
            double albedo = (std::abs(G_ - 0.15) < 0.001) ? 0.15 : std::pow(10.0, -(1.139 * G_ + 0.52));
            diameter_km = (1329.0 / std::sqrt(albedo)) * std::pow(10.0, -0.2 * H_);
        }
        
        // 2. Create OccultationAnalyzer
        OccultationAnalyzer::Config analyzer_config;
        analyzer_config.shadow_points = 21;
        analyzer_config.shadow_time_span_min = 10.0;
        analyzer_config.compute_geometric_limits = true;
        analyzer_config.compute_sigma_limits = false;  // TODO: enable when covariance available
        analyzer_config.verbose = true;
        
        OccultationAnalyzer analyzer(analyzer_config);
        
        // 3. Analyze occultation to get parameters
        double search_window = 0.1;  // ±0.1 days around CA
        auto params = analyzer.analyzeOccultation(
            star.ra_deg, star.dec_deg, star.phot_g_mean_mag, star.source_id,
            std::static_pointer_cast<IGeocentricStateProvider>(provider),
            event.t_ca_mjd - search_window,
            event.t_ca_mjd + search_window,
            H_, diameter_km
        );
        
        auto shadow_result = analyzer.calculateShadowPath(params, std::static_pointer_cast<IGeocentricStateProvider>(provider));
        
        if (shadow_result.shadow_computed && !shadow_result.shadow_path.empty()) {
            std::cout << "[PHASE2] ✅ Shadow path computed: " << shadow_result.shadow_path.size() 
                      << " points in " << shadow_result.calculation_time_sec << " sec" << std::endl;
            std::cout << "[PHASE2]    Propagations: " << shadow_result.num_propagations 
                      << " (Besselian vs 21 with Kepler)" << std::endl;
            
            // 5. Convert to Phase2 format
            event.shadow_path.clear();
            event.shadow_path.reserve(shadow_result.shadow_path.size());
            
            for (const auto& bessel_point : shadow_result.shadow_path) {
                ShadowPoint pt;  // Use Phase2's ShadowPoint structure
                pt.mjd_tdb = bessel_point.mjd_tdb;
                pt.lat_deg = bessel_point.lat_deg;
                pt.lon_deg = bessel_point.lon_deg;
                
                // Geometric limits
                pt.geonorth_lat_deg = bessel_point.geonorth_lat_deg;
                pt.geonorth_lon_deg = bessel_point.geonorth_lon_deg;
                pt.geosouth_lat_deg = bessel_point.geosouth_lat_deg;
                pt.geosouth_lon_deg = bessel_point.geosouth_lon_deg;
                
                // Sigma limits (if available)
                pt.north_lat_deg = bessel_point.north_lat_deg;
                pt.north_lon_deg = bessel_point.north_lon_deg;
                pt.south_lat_deg = bessel_point.south_lat_deg;
                pt.south_lon_deg = bessel_point.south_lon_deg;
                
                pt.star_alt_deg = bessel_point.star_alt_deg;
                
                event.shadow_path.push_back(pt);
            }
            
            // Store Bessel elements info
            event.asteroid_distance_au = params.asteroid_distance_au;
            
            std::cout << "[PHASE2] Shadow path integrated successfully" << std::endl;
            
        } else {
            std::cout << "[PHASE2] ❌ Shadow path calculation failed: " 
                      << shadow_result.error_message << std::endl;
        }
    }

    double findMinimumGSS(std::function<double(double)> f, double a, double b, double tol) {
        const double invphi = (std::sqrt(5.0) - 1.0) / 2.0;
        const double invphi2 = (3.0 - std::sqrt(5.0)) / 2.0;
        
        double h = b - a;
        if (h <= tol) return (a + b) / 2.0;

        int n = std::ceil(std::log(tol / h) / std::log(invphi));
        
        double x1 = a + invphi2 * h;
        double x2 = a + invphi * h;
        double f1 = f(x1);
        double f2 = f(x2);
        
        for (int i = 0; i < n; i++) {
            if (f1 < f2) {
                b = x2;
                x2 = x1;
                f2 = f1;
                h = invphi * h;
                x1 = a + invphi2 * h;
                f1 = f(x1);
            } else {
                a = x1;
                x1 = x2;
                f1 = f2;
                h = invphi * h;
                x2 = a + invphi * h;
                f2 = f(x2);
            }
        }
        return (f1 < f2) ? x1 : x2;
    }
};

Phase2OccultationGeometry::Phase2OccultationGeometry() : pimpl_(std::make_unique<Impl>()) {}
Phase2OccultationGeometry::~Phase2OccultationGeometry() = default;

void Phase2OccultationGeometry::setAstDynWrapper(std::shared_ptr<AstDynWrapper>) {
    // Phase2 uses Phase2AstDynAdapter (AstDyn as first source). Legacy wrapper ignored.
}

void Phase2OccultationGeometry::setSPKReader(std::shared_ptr<ISPReader> reader) {
    (void)reader; // Ephemeris path is in the adapter.
}

bool Phase2OccultationGeometry::loadAsteroidFromJSON(int number, const std::string& path) {
    std::string searchPath = path;
    if (searchPath.empty()) {
        const char* home = getenv("HOME");
        if (home) {
            searchPath = std::string(home) + "/.ioccultcalc/data/all_numbered_asteroids.json";
        }
    }

    std::ifstream f(searchPath);
    if (!f.is_open()) return false;

    try {
        nlohmann::json j;
        f >> j;

        std::string s_num = std::to_string(number);
        if (!j.contains(s_num)) return false;

        auto data = j[s_num];
        double epoch = data["epoch"];
        if (epoch > 2400000.5) epoch = epoch - 2400000.5; // JD -> MJD
        double i_rad = (double)data["i"] * ac::DEG_TO_RAD;
        double om_rad = (double)data["om"] * ac::DEG_TO_RAD;
        double w_rad = (double)data["w"] * ac::DEG_TO_RAD;
        double ma_rad = (double)data["ma"] * ac::DEG_TO_RAD;
        pimpl_->provider->setOrbit(data["a"], data["e"], i_rad, om_rad, w_rad, ma_rad, epoch);
        pimpl_->object_name = s_num;
        pimpl_->H_ = data.value("H", 0.0);
        pimpl_->G_ = data.value("G", 0.15);
        pimpl_->diameter_km_ = data.value("diameter", 0.0);
        pimpl_->last_a_ = data["a"]; pimpl_->last_e_ = data["e"];
        pimpl_->last_i_ = i_rad; pimpl_->last_Omega_ = om_rad; pimpl_->last_omega_ = w_rad; pimpl_->last_M_ = ma_rad;
        pimpl_->last_epoch_mjd_ = epoch;
        return true;
    } catch (const std::exception& e) {
        std::cerr << "Error loading asteroid from JSON: " << e.what() << "\n";
        return false;
    }
}

bool Phase2OccultationGeometry::loadAsteroidFromDB(int number) {
    try {
        AsteroidSqliteDatabase db;
        auto orbital = db.getOrbitalElements(number);
        if (orbital) {
            double mjd = orbital->epoch.jd - 2400000.5;
            pimpl_->provider->setOrbit(orbital->a, orbital->e, orbital->i, orbital->Omega, orbital->omega, orbital->M, mjd);
            pimpl_->object_name = std::to_string(number);
            pimpl_->H_ = orbital->H; pimpl_->G_ = orbital->G; pimpl_->diameter_km_ = orbital->diameter;
            pimpl_->last_a_ = orbital->a; pimpl_->last_e_ = orbital->e;
            pimpl_->last_i_ = orbital->i; pimpl_->last_Omega_ = orbital->Omega;
            pimpl_->last_omega_ = orbital->omega; pimpl_->last_M_ = orbital->M;
            pimpl_->last_epoch_mjd_ = mjd;
            return true;
        }
    } catch (const std::exception& e) {
        std::cerr << "Error loading asteroid from DB: " << e.what() << "\n";
        return false;
    }
    return false;
}

bool Phase2OccultationGeometry::loadAsteroidFromEQ1(int asteroid_number, const std::string& eq1_path) {
    (void)asteroid_number;
    try {
        auto equ = astdyn::api::OrbitFitAPI::parse_eq1(eq1_path);
        auto kep = astdyn::propagation::equinoctial_to_keplerian(equ);
        double mjd = kep.epoch.mjd();
        pimpl_->provider->setOrbit(kep.semi_major_axis, kep.eccentricity, kep.inclination, kep.longitude_ascending_node,
                                  kep.argument_perihelion, kep.mean_anomaly, mjd);
        pimpl_->last_a_ = kep.semi_major_axis; pimpl_->last_e_ = kep.eccentricity;
        pimpl_->last_i_ = kep.inclination; pimpl_->last_Omega_ = kep.longitude_ascending_node;
        pimpl_->last_omega_ = kep.argument_perihelion; pimpl_->last_M_ = kep.mean_anomaly;
        pimpl_->last_epoch_mjd_ = mjd;
        return true;
    } catch (const std::exception& e) {
        std::cerr << "Phase2: Failed to load from EQ1 " << eq1_path << ": " << e.what() << "\n";
        return false;
    }
}

bool Phase2OccultationGeometry::setAsteroidElements(const AstDynEquinoctialElements& elements) {
    auto kep = elements.toOsculatingKeplerian();
    double mjd = kep.epoch.jd - 2400000.5;
    pimpl_->provider->setOrbit(kep.a, kep.e, kep.i, kep.Omega, kep.omega, kep.M, mjd);
    pimpl_->H_ = kep.H; pimpl_->G_ = kep.G; pimpl_->diameter_km_ = kep.diameter;
    pimpl_->last_a_ = kep.a; pimpl_->last_e_ = kep.e; pimpl_->last_i_ = kep.i;
    pimpl_->last_Omega_ = kep.Omega; pimpl_->last_omega_ = kep.omega; pimpl_->last_M_ = kep.M;
    pimpl_->last_epoch_mjd_ = mjd;
    return true;
}

std::vector<Phase2OccultationEvent> Phase2OccultationGeometry::calculatePreciseGeometry(
    const std::vector<CandidateStar>& candidates,
    const Phase2Config& config) {
    
    std::vector<Phase2OccultationEvent> events;
    std::cout << "[PHASE2] calculatePreciseGeometry using AstDyn adapter." << std::endl;
    if (config.refine_orbit) {
        pimpl_->refineOrbit(config);
    }
    if (config.use_horizons) {
       pimpl_->fetchHorizons(candidates, config);
    }
    for (const auto& star : candidates) {
        events.push_back(pimpl_->processSingleCandidate(star, config));
    }
    return events;
}

} // namespace ioccultcalc
