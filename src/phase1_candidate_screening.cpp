/**
 * @file phase1_candidate_screening.cpp
 * @brief Fase 1 – Screening stelle candidate (AstDyn come prima fonte)
 *
 * Usa esclusivamente la libreria AstDyn per:
 * - Parsing elementi (.eq1 via OrbitFitAPI)
 * - Propagazione e posizione apparente (AstrometryReducer + AstDynConfig)
 * - Conversione equinoziali → kepleriani (propagation::equinoctial_to_keplerian)
 * GaiaLib resta per catalogo e query corridoio.
 */

#include "phase1_candidate_screening.h"
#include <astdyn/AstDyn.hpp>
#include <astdyn/astrometry/Astrometry.hpp>
#include <astdyn/api/OrbitFitAPI.hpp>
#include <astdyn/propagation/OrbitalElements.hpp>
#include <astdyn/core/Constants.hpp>
#include <astdyn/core/Enums.hpp>
#include "ioc_gaialib/unified_gaia_catalog.h"
#include "ioc_gaialib/types.h"
#include "ioccultcalc/orbital_elements.h"
#include "ioccultcalc/asteroid_sqlite_db.h"
#include <iostream>
#include <vector>
#include <fstream>
#include <iomanip>
#include <nlohmann/json.hpp>

namespace ioccultcalc {

namespace ac = astdyn::constants;
namespace at = astdyn::time;

using astdyn::EphemerisType;
using astdyn::IntegratorType;
using astdyn::physics::KeplerianStateTyped;
using astdyn::physics::GravitationalParameter;
using astdyn::core::ECLIPJ2000;
using astdyn::astrometry::AstrometryReducer;
using astdyn::astrometry::AstrometricSettings;
using astdyn::astrometry::AstrometricObservation;

// Da KeplerianElements (AstDyn propagation) a KeplerianStateTyped<ECLIPJ2000>
static KeplerianStateTyped<ECLIPJ2000> to_keplerian_state(const astdyn::propagation::KeplerianElements& kep) {
    return KeplerianStateTyped<ECLIPJ2000>::from_traditional(
        kep.epoch,
        kep.semi_major_axis,
        kep.eccentricity,
        kep.inclination * ac::RAD_TO_DEG,
        kep.longitude_ascending_node * ac::RAD_TO_DEG,
        kep.argument_perihelion * ac::RAD_TO_DEG,
        kep.mean_anomaly * ac::RAD_TO_DEG,
        GravitationalParameter::sun()
    );
}

class Phase1CandidateScreening::Impl {
public:
    astdyn::AstDynConfig config;
    KeplerianStateTyped<ECLIPJ2000> orbit_ecl;
    bool has_orbit = false;
    ioc::gaia::UnifiedGaiaCatalog* catalog = nullptr;
    int verbose_level = 0;

    Impl() {
        std::cout << "[Phase1CandidateScreening] Constructor started." << std::endl;
        const char* home = getenv("HOME");
        std::string cacheDir = home ? (std::string(home) + "/.ioccultcalc/ephemerides/") : "";
        std::vector<std::string> tryPaths = {
            cacheDir + "de441_part-2.bsp",
            cacheDir + "de440.bsp",
            cacheDir + "de441.bsp"
        };
        config.ephemeris_file = "";
        for (const auto& p : tryPaths) {
            if (p.empty()) continue;
            std::ifstream f(p);
            if (f.good()) {
                config.ephemeris_file = p;
                break;
            }
        }
        if (config.ephemeris_file.empty() && !cacheDir.empty()) {
            std::cerr << "[Phase1CandidateScreening] WARNING: No DE441/DE440 SPK in " << cacheDir
                      << ". Using analytical ephemeris (lower precision)." << std::endl;
        }
        config.ephemeris_type = config.ephemeris_file.empty() ? EphemerisType::Analytical : EphemerisType::DE441;
        config.integrator_type = IntegratorType::RKF78;
        config.initial_step_size = 0.2;
        config.tolerance = 1e-9;
        config.aberration_correction = true;
        config.light_time_correction = true;
        if (!config.ephemeris_file.empty()) {
            if (config.ephemeris_file.find("de441.bsp") != std::string::npos && config.ephemeris_file.find("part-2") == std::string::npos)
                std::cout << "[Phase1CandidateScreening] Loading full de441.bsp (~3 GB)... " << std::flush;
            else
                std::cout << "[Phase1CandidateScreening] Loading DE ephemeris... " << std::flush;
        }
        if (!config.ephemeris_file.empty())
            std::cout << "done." << std::endl;
        std::cout << "[Phase1CandidateScreening] Constructor finished." << std::endl;
    }

    ioc::gaia::CelestialPoint getApparentPoint(double mjd_tdb) {
        if (!has_orbit) {
            if (verbose_level >= 1)
                std::cerr << "[Phase1] getApparentPoint: no orbit set." << std::endl;
            return ioc::gaia::CelestialPoint(0.0, 0.0);
        }
        astdyn::time::EpochTDB t_obs = astdyn::time::EpochTDB::from_mjd(mjd_tdb);
        AstrometricSettings a_cfg;
        a_cfg.light_time_correction = config.light_time_correction;
        a_cfg.stellar_aberration = config.aberration_correction;
        a_cfg.frame_conversion_to_equatorial = true;
        auto result = AstrometryReducer::compute_observation(
            orbit_ecl, orbit_ecl.epoch, t_obs, config, a_cfg);
        if (!result) {
            if (verbose_level >= 1)
                std::cerr << "[Phase1] AstrometryReducer failed at MJD " << mjd_tdb << std::endl;
            return ioc::gaia::CelestialPoint(0.0, 0.0);
        }
        double ra_deg = result->ra.value * ac::RAD_TO_DEG;
        double dec_deg = result->dec.value * ac::RAD_TO_DEG;
        if (verbose_level >= 2)
            std::cout << "[Phase1] MJD=" << mjd_tdb << " RA=" << ra_deg << " Dec=" << dec_deg << std::endl;
        return ioc::gaia::CelestialPoint(ra_deg, dec_deg);
    }
};

Phase1CandidateScreening::Phase1CandidateScreening() : pimpl_(std::make_unique<Impl>()) {}
Phase1CandidateScreening::~Phase1CandidateScreening() = default;

void Phase1CandidateScreening::setCatalog(ioc::gaia::UnifiedGaiaCatalog* catalog) {
    pimpl_->catalog = catalog;
}

void Phase1CandidateScreening::setSPKReader(std::shared_ptr<ioccultcalc::ISPReader>) {
    // AstDyn usa config.ephemeris_file; eventuale bridge qui se necessario.
}

void Phase1CandidateScreening::setVerbose(int level) {
    pimpl_->verbose_level = level;
}

bool Phase1CandidateScreening::loadAsteroidFromJSON(int number, const std::string& path) {
    std::string searchPath = path;
    if (searchPath.empty()) {
        const char* home = getenv("HOME");
        if (home) searchPath = std::string(home) + "/.ioccultcalc/data/all_numbered_asteroids.json";
    }
    std::ifstream f(searchPath);
    if (!f.is_open()) return false;
    try {
        nlohmann::json j;
        f >> j;
        nlohmann::json data;
        bool found = false;
        if (j.is_array()) {
            for (const auto& item : j) {
                if (item.value("number", 0) == number) { data = item; found = true; break; }
            }
        } else if (j.is_object() && j.contains("asteroids")) {
            for (const auto& item : j["asteroids"]) {
                if (item.value("number", 0) == number) { data = item; found = true; break; }
            }
        } else if (j.is_object() && j.contains(std::to_string(number))) {
            data = j[std::to_string(number)]; found = true;
        }
        if (!found) return false;
        double epoch = data["epoch"];
        if (epoch > 2400000.5) epoch = epoch - 2400000.5; // JD -> MJD
        pimpl_->orbit_ecl = KeplerianStateTyped<ECLIPJ2000>::from_traditional(
            astdyn::time::EpochTDB::from_mjd(epoch),
            data["a"], data["e"],
            data["i"], data["om"], data["w"], data["ma"],
            GravitationalParameter::sun()
        );
        pimpl_->has_orbit = true;
        return true;
    } catch (...) {
        return false;
    }
}

bool Phase1CandidateScreening::loadAsteroidFromDB(int number) {
    try {
        AsteroidSqliteDatabase db;
        auto orbital = db.getOrbitalElements(number);
        if (!orbital) return false;
        double mjd = orbital->epoch.jd - 2400000.5;
        if (mjd < 0) mjd = orbital->epoch.jd; // già MJD
        std::cout << "[Phase1] Elements from asteroids.db (asteroid " << number << "): a="
                  << std::fixed << std::setprecision(8) << orbital->a << " e=" << orbital->e
                  << " i=" << (orbital->i * ac::RAD_TO_DEG) << " deg epoch MJD=" << mjd << "\n";
        pimpl_->orbit_ecl = KeplerianStateTyped<ECLIPJ2000>::from_traditional(
            astdyn::time::EpochTDB::from_mjd(mjd),
            orbital->a, orbital->e,
            orbital->i * ac::RAD_TO_DEG,
            orbital->Omega * ac::RAD_TO_DEG,
            orbital->omega * ac::RAD_TO_DEG,
            orbital->M * ac::RAD_TO_DEG,
            GravitationalParameter::sun()
        );
        pimpl_->has_orbit = true;
        return true;
    } catch (...) {
        return false;
    }
}

bool Phase1CandidateScreening::loadAsteroidFromEQ1(int number, const std::string& eq1_path) {
    (void)number;
    try {
        auto equ = astdyn::api::OrbitFitAPI::parse_eq1(eq1_path);
        auto kep = astdyn::propagation::equinoctial_to_keplerian(equ);
        pimpl_->orbit_ecl = to_keplerian_state(kep);
        pimpl_->has_orbit = true;
        return true;
    } catch (const std::exception& e) {
        std::cerr << "Phase1: Failed to load from EQ1 " << eq1_path << " - " << e.what() << "\n";
        return false;
    }
}

bool Phase1CandidateScreening::setAsteroidElements(const AstDynEquinoctialElements& elements) {
    auto kep = elements.toOsculatingKeplerian();
    double mjd = kep.epoch.jd - 2400000.5;
    if (mjd < 0) mjd = kep.epoch.jd;
    pimpl_->orbit_ecl = KeplerianStateTyped<ECLIPJ2000>::from_traditional(
        astdyn::time::EpochTDB::from_mjd(mjd),
        kep.a, kep.e,
        kep.i * ac::RAD_TO_DEG,
        kep.Omega * ac::RAD_TO_DEG,
        kep.omega * ac::RAD_TO_DEG,
        kep.M * ac::RAD_TO_DEG,
        GravitationalParameter::sun()
    );
    pimpl_->has_orbit = true;
    return true;
}

Phase1Results Phase1CandidateScreening::screenCandidates(const Phase1Config& config) {
    Phase1Results results;
    if (!pimpl_->catalog)
        pimpl_->catalog = &ioc::gaia::UnifiedGaiaCatalog::getInstance();

    std::cout << "[PHASE1] Screening for " << config.asteroid_name << " (MJD "
              << config.start_mjd_tdb << " to " << config.end_mjd_tdb << ")..." << std::endl;

    auto start_time = std::chrono::high_resolution_clock::now();

    double duration = config.end_mjd_tdb - config.start_mjd_tdb;
    int num_steps = std::max(20, static_cast<int>(duration * 24));
    std::vector<ioc::gaia::CelestialPoint> corridor_points;
    for (int i = 0; i <= num_steps; ++i) {
        double mjd = config.start_mjd_tdb + (duration * i / num_steps);
        corridor_points.push_back(pimpl_->getApparentPoint(mjd));
    }

    std::cout << "[PHASE1] Path start: RA=" << corridor_points.front().ra << " Dec=" << corridor_points.front().dec
              << " end: RA=" << corridor_points.back().ra << " Dec=" << corridor_points.back().dec << std::endl;

    ioc::gaia::CorridorQueryParams query_params;
    query_params.path = corridor_points;
    query_params.width = config.corridor_width_deg;
    query_params.max_magnitude = config.max_magnitude;
    std::cout << "[PHASE1] Querying Gaia with " << corridor_points.size() << " points..." << std::endl;
    auto gaia_stars = pimpl_->catalog->queryCorridor(query_params);
    results.num_stars_in_corridor = static_cast<int>(gaia_stars.size());

    double mid_mjd = (config.start_mjd_tdb + config.end_mjd_tdb) / 2.0;
    double step_days = duration / num_steps;

    for (const auto& star : gaia_stars) {
        auto star_at_epoch = star.propagateToEpoch(mid_mjd);
        CandidateStar candidate;
        candidate.source_id = star.source_id;
        candidate.ra_deg = star_at_epoch.ra;
        candidate.dec_deg = star_at_epoch.dec;
        candidate.phot_g_mean_mag = star.phot_g_mean_mag;
        candidate.pmra = star.pmra;
        candidate.pmdec = star.pmdec;
        candidate.parallax = star.parallax;
        if (checkInitialCA(candidate, corridor_points, config.threshold_arcsec, config.start_mjd_tdb, step_days))
            results.candidates.push_back(candidate);
    }

    auto end_time = std::chrono::high_resolution_clock::now();
    results.propagation_time_ms = std::chrono::duration_cast<std::chrono::milliseconds>(end_time - start_time).count();
    std::cout << "[PHASE1] Done. " << results.candidates.size() << " candidates (" << results.num_stars_in_corridor << " in corridor)." << std::endl;
    return results;
}

bool Phase1CandidateScreening::checkInitialCA(CandidateStar& star,
                                             const std::vector<ioc::gaia::CelestialPoint>& path,
                                             double threshold, double start_mjd, double step_days) {
    ioc::gaia::EquatorialCoordinates star_coord(star.ra_deg, star.dec_deg);
    double min_dist_deg = 1e9;
    double best_mjd = 0;
    bool found = false;
    for (size_t i = 0; i < path.size(); ++i) {
        ioc::gaia::EquatorialCoordinates path_coord(path[i].ra, path[i].dec);
        double dist = ioc::gaia::angularDistance(star_coord, path_coord);
        if (dist < min_dist_deg) {
            min_dist_deg = dist;
            best_mjd = start_mjd + (i * step_days);
        }
        if (dist * 3600.0 <= threshold) found = true;
    }
    if (found) {
        star.closest_approach_mjd = best_mjd;
        star.closest_approach_arcsec = min_dist_deg * 3600.0;
        return true;
    }
    return false;
}

} // namespace ioccultcalc
