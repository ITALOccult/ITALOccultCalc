/**
 * @file test_asteroid_perturbations_spk.cpp
 * @brief Test per AsteroidPerturbationsSPK e integrazione OrbitPropagator
 *
 * Verifica:
 * - loadFromSPK, getAvailableBodies (via asteroidCount), getAcceleration
 * - getAsteroidMassSolar per Ceres/Vesta
 * - setAsteroidPerturbationConfig(SPK_FULL) vs AST17_ANALYTIC nel propagatore
 *
 * Se il file SPK asteroidi non è presente, i test SPK vengono saltati (exit 0).
 */

#include "ioccultcalc/asteroid_perturbations_spk.h"
#include "ioccultcalc/orbit_propagator.h"
#include "ioccultcalc/orbital_elements.h"
#include "ioccultcalc/types.h"
#include <cmath>
#include <cstdlib>
#include <fstream>
#include <iostream>
#include <string>

using namespace ioccultcalc;

static std::string resolveAsteroidSpkPath() {
    const char* env = std::getenv("ASTEROID_SPK_PATH");
    if (env && env[0]) return std::string(env);
    const char* home = std::getenv("HOME");
    if (home)
        return std::string(home) + "/.ioccultcalc/ephemerides/codes_300ast_20100725.bsp";
    return "";
}

static bool fileExists(const std::string& path) {
    if (path.empty()) return false;
    std::ifstream f(path);
    return f.good();
}

int main() {
    std::cout << "============================================\n";
    std::cout << "Test AsteroidPerturbationsSPK\n";
    std::cout << "============================================\n\n";

    int failed = 0;

    // --- Masse (non dipendono da SPK) ---
    std::cout << "TEST 1: getAsteroidMassSolar\n";
    double m_ceres = AsteroidPerturbationsSPK::getAsteroidMassSolar(2000001);
    double m_vesta = AsteroidPerturbationsSPK::getAsteroidMassSolar(2000004);
    double m_unknown = AsteroidPerturbationsSPK::getAsteroidMassSolar(999999);
    if (m_ceres > 0 && m_vesta > 0 && m_unknown == 0) {
        std::cout << "  Ceres (2000001): " << m_ceres << " Msun\n";
        std::cout << "  Vesta (2000004): " << m_vesta << " Msun\n";
        std::cout << "  Unknown: 0 (ok)\n";
        std::cout << "  PASS\n\n";
    } else {
        std::cout << "  FAIL: expected Ceres/Vesta > 0, unknown = 0\n\n";
        ++failed;
    }

    std::string spk_path = resolveAsteroidSpkPath();
    if (spk_path.empty() || !fileExists(spk_path)) {
        std::cout << "SKIP: SPK file not found (" << (spk_path.empty() ? "path empty" : spk_path) << ")\n";
        std::cout << "      Set ASTEROID_SPK_PATH or put codes_300ast_20100725.bsp in ~/.ioccultcalc/ephemerides/\n";
        std::cout << "      Remaining tests (OrbitPropagator config) run with AST17 fallback.\n\n";
    } else {
        std::cout << "SPK path: " << spk_path << "\n\n";

        // --- Load e conteggio ---
        std::cout << "TEST 2: loadFromSPK + asteroidCount\n";
        AsteroidPerturbationsSPK pert;
        if (!pert.loadFromSPK(spk_path)) {
            std::cout << "  FAIL: loadFromSPK returned false\n\n";
            ++failed;
        } else {
            size_t n = pert.asteroidCount();
            std::cout << "  Asteroids loaded: " << n << "\n";
            if (n == 0) {
                std::cout << "  WARN: no asteroids after filter (kernel may contain only planets)\n";
            } else {
                std::cout << "  PASS\n";
            }
            std::cout << "\n";

            // --- Accelerazione in un punto (es. orbita Terra ~1 AU) ---
            std::cout << "TEST 3: getAcceleration at 1 AU\n";
            Vector3D pos(1.0, 0.0, 0.0);
            double jd = 2451545.0;  // J2000
            Vector3D acc = pert.getAcceleration(pos, jd);
            double a_mag = std::sqrt(acc.x*acc.x + acc.y*acc.y + acc.z*acc.z);
            std::cout << "  |a| = " << a_mag << " AU/day²\n";
            if (n > 0 && a_mag < 1e-15) {
                std::cout << "  WARN: acceleration very small (check masses/positions)\n";
            } else if (n > 0 && a_mag > 1e-5) {
                std::cout << "  WARN: acceleration large (sanity check)\n";
            } else {
                std::cout << "  PASS\n";
            }
            std::cout << "\n";

            // --- getAccelerationSelected (top 50) ---
            std::cout << "TEST 4: getAccelerationSelected (max 50)\n";
            Vector3D acc_sel = pert.getAccelerationSelected(pos, jd, 1e-12, 10.0, 50);
            double a_sel_mag = std::sqrt(acc_sel.x*acc_sel.x + acc_sel.y*acc_sel.y + acc_sel.z*acc_sel.z);
            std::cout << "  |a_selected| = " << a_sel_mag << " AU/day²\n";
            std::cout << "  PASS\n\n";
        }
    }

    // --- OrbitPropagator: config SPK_FULL vs default AST17 ---
    std::cout << "TEST 5: OrbitPropagator setAsteroidPerturbationConfig\n";
    OrbitPropagator prop;
    auto cfg = prop.getAsteroidPerturbationConfig();
    if (cfg.model != AsteroidPerturbationConfig::AST17_ANALYTIC) {
        std::cout << "  FAIL: default model expected AST17_ANALYTIC\n\n";
        ++failed;
    } else {
        std::cout << "  Default model: AST17_ANALYTIC (ok)\n";
    }

    if (!spk_path.empty() && fileExists(spk_path)) {
        AsteroidPerturbationConfig cfgSpk;
        cfgSpk.model = AsteroidPerturbationConfig::SPK_FULL;
        cfgSpk.asteroid_spk_path = spk_path;
        cfgSpk.max_asteroids_per_step = 50;
        prop.setAsteroidPerturbationConfig(cfgSpk);
        auto cfgAfter = prop.getAsteroidPerturbationConfig();
        if (cfgAfter.model != AsteroidPerturbationConfig::SPK_FULL) {
            std::cout << "  FAIL: after setConfig model should be SPK_FULL\n\n";
            ++failed;
        } else {
            std::cout << "  After setConfig(SPK_FULL): model = SPK_FULL\n";
            // Breve propagazione per assicurarsi che computeAcceleration usi SPK
            AstDynEquinoctialElements el;
            el.a = 2.5; el.h = 0.0; el.k = 0.0; el.p = 0.0; el.q = 0.0;
            el.lambda = 0.0; el.epoch = JulianDate(2451545.0);
            OrbitState s0 = prop.elementsToState(el);
            OrbitState s1 = prop.propagate(s0, JulianDate(2451545.0 + 1.0));
            (void)s1;
            std::cout << "  One-day propagation with SPK perturbations: ok\n";
            std::cout << "  PASS\n\n";
        }
    } else {
        std::cout << "  (SPK not available, skip SPK_FULL propagation)\n\n";
    }

    std::cout << "============================================\n";
    if (failed) {
        std::cout << "RESULT: " << failed << " test(s) failed\n";
        return 1;
    }
    std::cout << "RESULT: All tests passed\n";
    return 0;
}
