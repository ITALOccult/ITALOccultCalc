/**
 * @file gauss_asteroid_position.cpp
 * @brief Implementazione calcolo posizione asteroide con Gauss + DE441 (guida massima precisione).
 */

#include "ioccultcalc/gauss_asteroid_position.h"
#include "ioccultcalc/coordinates.h"
#include "astdyn/propagation/Propagator.hpp"
#include "astdyn/propagation/Integrator.hpp"
#include "astdyn/propagation/OrbitalElements.hpp"
#include "astdyn/ephemeris/PlanetaryEphemeris.hpp"
#include "astdyn/ephemeris/DE441Provider.hpp"
#include "astdyn/core/Constants.hpp"
#include "astdyn/time/TimeScale.hpp"
#include <Eigen/Dense>
#include <stdexcept>

namespace ioccultcalc {

using namespace astdyn::propagation;
using namespace astdyn::ephemeris;
using namespace astdyn::constants;
namespace at = astdyn::time;

struct GaussAsteroidPositionCalculator::Impl {
    std::string de441_bsp_path;
    std::string asteroid_spk_path;
    GaussAsteroidPositionCalculator::GaussParams gauss_params;
    bool yarkovsky_enabled = false;
    double yarkovsky_a2 = 0.0;
    std::shared_ptr<EphemerisProvider> de441_provider;
    std::shared_ptr<PlanetaryEphemeris> ephem;
    std::unique_ptr<Propagator> propagator;
    mutable IntegrationStatistics last_stats;

    Impl(const std::string& de441_path, const std::string& asteroid_path)
        : de441_bsp_path(de441_path)
        , asteroid_spk_path(asteroid_path)
    {}

    void buildPropagator() {
        PropagatorSettings settings;
        settings.include_planets = true;
        settings.perturb_mercury = true;
        settings.perturb_venus = true;
        settings.perturb_earth = true;
        settings.perturb_mars = true;
        settings.perturb_jupiter = true;
        settings.perturb_saturn = true;
        settings.perturb_uranus = true;
        settings.perturb_neptune = true;
        settings.include_relativity = true;
        settings.include_moon = true;
        settings.include_asteroids = true;
        settings.ppn_beta = 1.0;
        settings.ppn_gamma = 1.0;
        settings.asteroid_ephemeris_file = asteroid_spk_path;
        if (yarkovsky_enabled) {
            settings.include_yarkovsky = true;
            settings.yarkovsky_a2 = yarkovsky_a2;
        }

        de441_provider = std::make_shared<DE441Provider>(de441_bsp_path);
        PlanetaryEphemeris::setProvider(de441_provider);
        ephem = std::make_shared<PlanetaryEphemeris>();

        auto integrator = std::make_shared<RKF78Integrator>(
            gauss_params.initial_step,
            gauss_params.tolerance,
            gauss_params.min_step,
            gauss_params.max_step
        );
        propagator = std::make_unique<Propagator>(integrator, ephem, settings);
    }

    void ensurePropagator() {
        if (!propagator)
            buildPropagator();
    }
};

GaussAsteroidPositionCalculator::GaussAsteroidPositionCalculator(const std::string& de441_bsp_path,
                                                                 const std::string& asteroid_spk_path)
    : impl_(std::make_unique<Impl>(de441_bsp_path, asteroid_spk_path))
{
    impl_->buildPropagator();
}

GaussAsteroidPositionCalculator::~GaussAsteroidPositionCalculator() = default;

namespace pc = astdyn::core;
namespace pp = astdyn::physics;

static constexpr double kAuToM = astdyn::constants::AU * 1000.0;
static constexpr double AUd_TO_MS = kAuToM / 86400.0;
static constexpr double MS_TO_AUd = 86400.0 / kAuToM;

static astdyn::physics::CartesianStateTyped<pc::GCRF> toTyped(const OrbitState& s) {
    double px_m = s.position.x * kAuToM;
    double py_m = s.position.y * kAuToM;
    double pz_m = s.position.z * kAuToM;
    double vx_ms = s.velocity.x * AUd_TO_MS;
    double vy_ms = s.velocity.y * AUd_TO_MS;
    double vz_ms = s.velocity.z * AUd_TO_MS;
    return pp::CartesianStateTyped<pc::GCRF>::from_si(
        at::EpochTDB::from_jd(s.epoch.jd),
        px_m, py_m, pz_m, vx_ms, vy_ms, vz_ms,
        astdyn::constants::GM_SUN * 1e9
    );
}

static OrbitState fromTyped(const astdyn::physics::CartesianStateTyped<pc::GCRF>& c, double target_jd_tdb) {
    OrbitState s;
    s.epoch = JulianDate(target_jd_tdb);
    s.position.x = c.position.x_si() / kAuToM;
    s.position.y = c.position.y_si() / kAuToM;
    s.position.z = c.position.z_si() / kAuToM;
    s.velocity.x = c.velocity.x_si() * MS_TO_AUd;
    s.velocity.y = c.velocity.y_si() * MS_TO_AUd;
    s.velocity.z = c.velocity.z_si() * MS_TO_AUd;
    return s;
}

OrbitState GaussAsteroidPositionCalculator::computePosition(const OrbitState& initial_state,
                                                           double target_jd_tdb) const {
    impl_->ensurePropagator();
    auto typed_init = toTyped(initial_state);
    auto target_epoch = at::EpochTDB::from_mjd(at::jd_to_mjd(target_jd_tdb));
    auto typed_result = impl_->propagator->propagate_cartesian<pc::GCRF>(typed_init, target_epoch);
    impl_->last_stats = impl_->propagator->statistics();
    return fromTyped(typed_result, target_jd_tdb);
}

OrbitState GaussAsteroidPositionCalculator::computePositionFromEquinoctial(
    const AstDynEquinoctialElements& elements, double target_jd_tdb) const {
    EquinoctialElements eq;
    eq.epoch = at::EpochTDB::from_jd(elements.epoch.jd);
    eq.a = elements.a;
    eq.h = elements.h;
    eq.k = elements.k;
    eq.p = elements.p;
    eq.q = elements.q;
    eq.lambda = elements.lambda;
    eq.gravitational_parameter = GMS;

    KeplerianElements kep = equinoctial_to_keplerian(eq);
    CartesianElements cart_init = keplerian_to_cartesian(kep);

    double jd_epoch = elements.epoch.jd;
    Vector3D pos_ecl(cart_init.position.x_si() / kAuToM, cart_init.position.y_si() / kAuToM, cart_init.position.z_si() / kAuToM);
    Vector3D vel_ecl(cart_init.velocity.x_si() * MS_TO_AUd, cart_init.velocity.y_si() * MS_TO_AUd, cart_init.velocity.z_si() * MS_TO_AUd);
    Vector3D pos_eq = Coordinates::eclipticToEquatorial(pos_ecl, jd_epoch);
    Vector3D vel_eq = Coordinates::eclipticToEquatorial(vel_ecl, jd_epoch);

    auto typed_init = pp::CartesianStateTyped<pc::GCRF>::from_si(
        eq.epoch,
        pos_eq.x * kAuToM, pos_eq.y * kAuToM, pos_eq.z * kAuToM,
        vel_eq.x * AUd_TO_MS, vel_eq.y * AUd_TO_MS, vel_eq.z * AUd_TO_MS,
        astdyn::constants::GM_SUN * 1e9
    );

    impl_->ensurePropagator();
    auto target_epoch = at::EpochTDB::from_mjd(at::jd_to_mjd(target_jd_tdb));
    auto typed_result = impl_->propagator->propagate_cartesian<pc::GCRF>(typed_init, target_epoch);
    impl_->last_stats = impl_->propagator->statistics();
    return fromTyped(typed_result, target_jd_tdb);
}

void GaussAsteroidPositionCalculator::setYarkovskyA2(double a2) {
    impl_->yarkovsky_enabled = true;
    impl_->yarkovsky_a2 = a2;
    if (impl_->propagator) {
        impl_->propagator->settings().include_yarkovsky = true;
        impl_->propagator->settings().yarkovsky_a2 = a2;
    }
}

void GaussAsteroidPositionCalculator::setGaussParams(const GaussParams& params) {
    impl_->gauss_params = params;
    impl_->propagator.reset();
    impl_->buildPropagator();
}

GaussAsteroidPositionCalculator::Statistics GaussAsteroidPositionCalculator::lastStatistics() const {
    Statistics s;
    s.steps_accepted = impl_->last_stats.num_steps;
    s.function_evaluations = impl_->last_stats.num_function_evals;
    return s;
}

} // namespace ioccultcalc
