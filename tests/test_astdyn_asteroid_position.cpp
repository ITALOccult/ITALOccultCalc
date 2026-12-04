/**
 * @file test_astdyn_asteroid_position.cpp
 * @brief Test calcolo posizione asteroide con API AstDyn: Propagator + GaussIntegrator + DE441.
 *
 * Segue la guida per calcoli scientifici/occultazioni con perturbazioni planetarie:
 * - PropagatorSettings (include_planets, include_relativity)
 * - GaussIntegrator (o RadauIntegrator)
 * - PlanetaryEphemeris con DE441Provider
 * - propagate_cartesian(initial_state, target_mjd)
 *
 * Di default usa RKF78 (esecuzione veloce). Per usare GaussIntegrator (symplectic,
 * più lento): ASTDYN_USE_GAUSS=1 ./test_astdyn_asteroid_position [path_de441.bsp]
 *
 * Opzionale: confronto con AstDynEngine (set_initial_orbit, propagate_to).
 *
 * Coordinate: il sistema usa preferibilmente Eclittica J2000; DE441Provider restituisce
 * posizioni in equatoriale e il Propagator integra in quel frame.
 * Costanti: astdyn/core/Constants.hpp (GMS, AU, ecc.).
 */

#include <cmath>
#include <cstdlib>
#include <fstream>
#include <iostream>
#include <map>
#include <memory>
#include <string>

#include "astdyn/propagation/Propagator.hpp"
#include "astdyn/propagation/GaussIntegrator.hpp"
#include "astdyn/propagation/Integrator.hpp"
#include "astdyn/propagation/OrbitalElements.hpp"
#include "astdyn/ephemeris/PlanetaryEphemeris.hpp"
#include "astdyn/ephemeris/DE441Provider.hpp"
#include "astdyn/AstDynEngine.hpp"
#include "astdyn/core/Constants.hpp"

using namespace astdyn;
using namespace astdyn::propagation;
using namespace astdyn::ephemeris;
using namespace astdyn::constants;

static const double JD_EPOCH = 2460760.5;   // 2025-May-05 (elementi 433 Eros)
static const double JD_TARGET = 2461109.5;  // 2026-Mar-10 00:00 TDB
static const double MJD_EPOCH = JD_EPOCH - 2400000.5;
static const double MJD_TARGET = JD_TARGET - 2400000.5;

// Parse file key=value (skip # e righe vuote)
static bool parseRefFile(const std::string& path, std::map<std::string, double>& out) {
    std::ifstream f(path);
    if (!f) return false;
    std::string line;
    while (std::getline(f, line)) {
        if (line.empty() || line[0] == '#') continue;
        size_t eq = line.find('=');
        if (eq == std::string::npos) continue;
        std::string key = line.substr(0, eq);
        std::string val = line.substr(eq + 1);
        while (!key.empty() && (key.back() == ' ' || key.back() == '\t')) key.pop_back();
        while (!key.empty() && (key.front() == ' ' || key.front() == '\t')) key.erase(0, 1);
        while (!val.empty() && (val.front() == ' ' || val.front() == '\t')) val.erase(0, 1);
        try {
            out[key] = std::stod(val);
        } catch (...) { continue; }
    }
    return !out.empty();
}

// Trova directory reference_data (argv o path tipici se eseguito da build/)
static std::string findReferenceDir(const std::string& fromArg) {
    if (!fromArg.empty()) return fromArg;
    const char* env = std::getenv("IOCCULTCALC_REFERENCE_DATA");
    if (env && env[0]) return env;
    const char* tries[] = { "tests/reference_data", "reference_data", "../tests/reference_data", "../../tests/reference_data" };
    for (const char* p : tries) {
        std::string path = p;
        std::ifstream t(path + "/asteroid_elements_2026mar10.txt");
        if (t) return path;
    }
    return "";
}

// Carica elementi da asteroid_elements_2026mar10.txt (equinoctial) e converte in Keplerian
static bool loadElementsFromFile(const std::string& refDir, KeplerianElements& kep) {
    std::string path = refDir + "/asteroid_elements_2026mar10.txt";
    std::map<std::string, double> m;
    if (!parseRefFile(path, m)) return false;
    auto get = [&m](const std::string& key, double def) -> double {
        auto it = m.find(key);
        return it != m.end() ? it->second : def;
    };
    double epoch_jd = get("epoch_jd", 2460760.5);
    if (get("a_au", 0) <= 0) return false;

    EquinoctialElements eq;
    eq.epoch_mjd_tdb = epoch_jd - 2400000.5;
    eq.a = get("a_au", 0);
    eq.h = get("h", 0);
    eq.k = get("k", 0);
    eq.p = get("p", 0);
    eq.q = get("q", 0);
    eq.lambda = get("lambda_rad", 0);
    eq.gravitational_parameter = GMS;

    kep = equinoctial_to_keplerian(eq);
    return true;
}

// Fallback: 433 Eros Keplerian (se file non disponibile)
static KeplerianElements make_eros_elements() {
    KeplerianElements kep;
    kep.epoch_mjd_tdb = MJD_EPOCH;
    kep.semi_major_axis = 1.4581590;                          // AU
    kep.eccentricity = 0.2227480;
    kep.inclination = 10.82831 * DEG_TO_RAD;                  // rad
    kep.longitude_ascending_node = 304.27189 * DEG_TO_RAD;
    kep.argument_perihelion = 178.92258 * DEG_TO_RAD;
    kep.mean_anomaly = 198.59804 * DEG_TO_RAD;
    kep.gravitational_parameter = GMS;
    return kep;
}

static std::string default_de441_path() {
    const char* env = std::getenv("DE441_BSP");
    if (env && env[0]) return env;
    const char* home = std::getenv("HOME");
    if (home) return std::string(home) + "/.ioccultcalc/ephemerides/de440.bsp";
    return "de440.bsp";
}

int main(int argc, char** argv) {
    std::string bsp_path = argc > 1 ? argv[1] : default_de441_path();
    std::string ref_dir = argc > 2 ? argv[2] : findReferenceDir("");

    std::cout << "=== Test posizione asteroide (AstDyn API) ===\n";
    std::cout << "Elementi:      asteroid_elements_2026mar10.txt (da " << (ref_dir.empty() ? "?" : ref_dir) << ")\n";
    std::cout << "Target:        JD " << JD_TARGET << " (MJD " << MJD_TARGET << ")\n";
    std::cout << "DE441/SPK:     " << bsp_path << "\n\n";

    KeplerianElements kep_init;
    if (ref_dir.empty() || !loadElementsFromFile(ref_dir, kep_init)) {
        std::cerr << "Errore: non trovo asteroid_elements_2026mar10.txt.\n";
        std::cerr << "Eseguire da build/ oppure: " << argv[0] << " [bsp_path] <ref_dir>\n";
        std::cerr << "ref_dir es: ../tests/reference_data oppure IOCCULTCALC_REFERENCE_DATA.\n";
        return 1;
    }
    std::cout << "Epoca elementi: JD " << (kep_init.epoch_mjd_tdb + 2400000.5) << " (MJD " << kep_init.epoch_mjd_tdb << ")\n\n";

    // -------------------------------------------------------------------------
    // Metodo 1: Propagator + GaussIntegrator + DE441 (workflow guida)
    // -------------------------------------------------------------------------
    std::cout << "--- Metodo 1: Propagator + GaussIntegrator + DE441 ---\n";

    PropagatorSettings settings;
    settings.include_planets = true;
    settings.include_relativity = true;
    settings.perturb_mercury = true;
    settings.perturb_venus = true;
    settings.perturb_earth = true;
    settings.perturb_mars = true;
    settings.perturb_jupiter = true;
    settings.perturb_saturn = true;
    settings.perturb_uranus = true;
    settings.perturb_neptune = true;

    std::shared_ptr<EphemerisProvider> de441;
    try {
        de441 = std::make_shared<DE441Provider>(bsp_path);
        PlanetaryEphemeris::setProvider(de441);
    } catch (const std::exception& e) {
        std::cerr << "Errore caricamento DE441: " << e.what() << "\n";
        std::cerr << "Impostare DE441_BSP o passare path come argomento.\n";
        return 1;
    }

    auto ephem = std::make_shared<PlanetaryEphemeris>();
    // Per test veloce usare RKF78; per massima precisione/symplectic usare GaussIntegrator (più lento).
    bool use_gauss = (std::getenv("ASTDYN_USE_GAUSS") != nullptr);
    std::unique_ptr<Integrator> integrator;
    if (use_gauss) {
        integrator = std::make_unique<GaussIntegrator>(0.1, 1e-12, 1e-8, 100.0, 10);
        std::cout << "Integratore: Gauss (implicito, symplectic)\n";
    } else {
        integrator = std::make_unique<RKF78Integrator>(0.1, 1e-12, 1e-6, 100.0);
        std::cout << "Integratore: RKF78 (adattivo). Per Gauss: ASTDYN_USE_GAUSS=1\n";
    }
    Propagator prop(std::move(integrator), ephem, settings);

    CartesianElements cart_init = keplerian_to_cartesian(kep_init);

    CartesianElements final_cart = prop.propagate_cartesian(cart_init, MJD_TARGET);

    std::cout << "Posizione (AU, frame integrator): "
              << final_cart.position.x() << " "
              << final_cart.position.y() << " "
              << final_cart.position.z() << "\n";
    std::cout << "Velocità (AU/day): "
              << final_cart.velocity.x() << " "
              << final_cart.velocity.y() << " "
              << final_cart.velocity.z() << "\n";
    if (prop.statistics().num_steps > 0) {
        std::cout << "Statistiche: steps=" << prop.statistics().num_steps
                  << " evals=" << prop.statistics().num_function_evals << "\n";
    }
    std::cout << "\n";

    // -------------------------------------------------------------------------
    // Metodo 2 (opzionale): AstDynEngine high-level
    // -------------------------------------------------------------------------
    std::cout << "--- Metodo 2: AstDynEngine (set_initial_orbit, propagate_to) ---\n";

    AstDynConfig config;
    config.ephemeris_type = "DE441";
    config.ephemeris_file = bsp_path;
    config.integrator_type = "RKF78";  // Engine non espone Gauss; usiamo RKF78
    config.initial_step_size = 0.1;
    config.tolerance = 1e-12;
    config.propagator_settings.include_planets = true;
    config.propagator_settings.include_relativity = true;
    config.propagator_settings.perturb_venus = true;
    config.propagator_settings.perturb_earth = true;
    config.propagator_settings.perturb_mars = true;
    config.propagator_settings.perturb_jupiter = true;
    config.propagator_settings.perturb_saturn = true;
    config.verbose = false;

    AstDynEngine engine(config);
    engine.set_initial_orbit(kep_init);

    propagation::KeplerianElements kep_at_target = engine.propagate_to(MJD_TARGET);
    CartesianElements cart_engine = keplerian_to_cartesian(kep_at_target);

    std::cout << "Posizione Engine (AU): "
              << cart_engine.position.x() << " "
              << cart_engine.position.y() << " "
              << cart_engine.position.z() << "\n";
    std::cout << "Velocità Engine (AU/day): "
              << cart_engine.velocity.x() << " "
              << cart_engine.velocity.y() << " "
              << cart_engine.velocity.z() << "\n";

    double dpos = (final_cart.position - cart_engine.position).norm();
    double dvel = (final_cart.velocity - cart_engine.velocity).norm();
    std::cout << "Delta vs Metodo 1: |dPos|=" << dpos << " AU, |dVel|=" << dvel << " AU/day\n\n";

    std::cout << "=== Fine test ===\n";
    return 0;
}
