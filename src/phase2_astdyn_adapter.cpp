/**
 * @file phase2_astdyn_adapter.cpp
 * @brief Adapter che implementa IGeocentricStateProvider usando AstDyn (AstrometryReducer).
 */

#include "ioccultcalc/phase2_astdyn_adapter.h"
#include <astdyn/AstDyn.hpp>
#include <astdyn/astrometry/Astrometry.hpp>
#include <astdyn/core/Constants.hpp>
#include <astdyn/core/Enums.hpp>
#include <fstream>

namespace ioccultcalc {

namespace ac = astdyn::constants;
using astdyn::EphemerisType;
using astdyn::IntegratorType;
using astdyn::physics::KeplerianStateTyped;
using astdyn::physics::GravitationalParameter;
using astdyn::core::ECLIPJ2000;
using astdyn::astrometry::AstrometryReducer;
using astdyn::astrometry::AstrometricSettings;

struct Phase2AstDynAdapter::Impl {
    astdyn::AstDynConfig config;
    KeplerianStateTyped<ECLIPJ2000> orbit_ecl;
    bool has_orbit = false;

    Impl() {
        const char* home = getenv("HOME");
        std::string cacheDir = home ? (std::string(home) + "/.ioccultcalc/ephemerides/") : "";
        std::vector<std::string> tryPaths = { cacheDir + "de441_part-2.bsp", cacheDir + "de440.bsp", cacheDir + "de441.bsp" };
        config.ephemeris_file = "";
        for (const auto& p : tryPaths) {
            if (p.empty()) continue;
            std::ifstream f(p);
            if (f.good()) { config.ephemeris_file = p; break; }
        }
        config.ephemeris_type = config.ephemeris_file.empty() ? EphemerisType::Analytical : EphemerisType::DE441;
        config.integrator_type = IntegratorType::RKF78;
        config.initial_step_size = 0.2;
        config.tolerance = 1e-9;
        config.aberration_correction = true;
        config.light_time_correction = true;
    }
};

Phase2AstDynAdapter::Phase2AstDynAdapter() : impl_(std::make_unique<Impl>()) {}
Phase2AstDynAdapter::~Phase2AstDynAdapter() = default;

void Phase2AstDynAdapter::setOrbit(double a_au, double e, double i_rad, double node_rad, double omega_rad, double M_rad, double epoch_mjd) {
    impl_->orbit_ecl = KeplerianStateTyped<ECLIPJ2000>::from_traditional(
        astdyn::time::EpochTDB::from_mjd(epoch_mjd),
        a_au, e,
        i_rad * ac::RAD_TO_DEG,
        node_rad * ac::RAD_TO_DEG,
        omega_rad * ac::RAD_TO_DEG,
        M_rad * ac::RAD_TO_DEG,
        GravitationalParameter::sun()
    );
    impl_->has_orbit = true;
}

ApparentStateGeocentric Phase2AstDynAdapter::getApparentStateGeocentric(double mjd_tdb) {
    ApparentStateGeocentric out;
    if (!impl_->has_orbit) return out;
    astdyn::time::EpochTDB t_obs = astdyn::time::EpochTDB::from_mjd(mjd_tdb);
    AstrometricSettings a_cfg;
    a_cfg.light_time_correction = impl_->config.light_time_correction;
    a_cfg.stellar_aberration = impl_->config.aberration_correction;
    a_cfg.frame_conversion_to_equatorial = true;
    auto result = AstrometryReducer::compute_observation(
        impl_->orbit_ecl, impl_->orbit_ecl.epoch, t_obs, impl_->config, a_cfg);
    if (!result) return out;
    out.ra_deg = result->ra.value * ac::RAD_TO_DEG;
    out.dec_deg = result->dec.value * ac::RAD_TO_DEG;
    out.distance_au = result->distance.value / (ac::AU * 1000.0);
    return out;
}

} // namespace ioccultcalc
