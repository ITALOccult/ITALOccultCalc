/**
 * @file benchmark_astrometry.cpp
 * @brief Benchmark Astrometry (IOccultCalc): usa l'API Astrometry della libreria, stessi dati di benchmark_79450.
 *
 * Allineato al test della libreria benchmark_79450 (asteroide 79450, data/79450.eq1):
 *   - Epoca: 2026-03-27 00:00 UT (MJD 61236)
 *   - JPL truth: RA = 41.9337917 deg, Dec = 14.3172778 deg
 *
 * Uso: benchmark_astrometry <eq1_file> [ref.csv] [de441.bsp] [out_report.csv]
 *  - eq1_file: es. external/ITALOccultLibrary/astdyn/tests/data/79450.eq1 (come in benchmark_79450)
 *  - ref.csv: se omesso, usa i dati di benchmark_79450 (incorporati).
 */

#include "astdyn/astrometry/Astrometry.hpp"
#include "astdyn/astrometry/AstrometricTypes.hpp"
#include "astdyn/io/parsers/OrbFitEQ1Parser.hpp"
#include "astdyn/AstDynEngine.hpp"
#include "astdyn/core/Constants.hpp"
#include <iostream>
#include <fstream>
#include <sstream>
#include <iomanip>
#include <chrono>
#include <vector>
#include <string>
#include <cstdlib>
#include <cmath>

using namespace astdyn;
using namespace astdyn::astrometry;
using namespace astdyn::io::parsers;

static std::string trim(const std::string& s) {
    auto start = s.find_first_not_of(" \t\r\n");
    if (start == std::string::npos) return "";
    auto end = s.find_last_not_of(" \t\r\n");
    return s.substr(start, end == std::string::npos ? std::string::npos : end - start + 1);
}

struct RefRow {
    double epoch_mjd = 0.0;
    double ra_deg = 0.0;
    double dec_deg = 0.0;
};

static std::vector<RefRow> load_ref_csv(const std::string& path) {
    std::ifstream f(path);
    if (!f.is_open()) return {};
    std::vector<RefRow> rows;
    std::string line;
    bool first = true;
    while (std::getline(f, line)) {
        line = trim(line);
        if (line.empty() || line[0] == '#') continue;
        if (first) { first = false; continue; }
        RefRow r;
        std::istringstream ss(line);
        std::string cell;
        if (!std::getline(ss, cell, ',') || !(std::istringstream(trim(cell)) >> r.epoch_mjd)) continue;
        if (!std::getline(ss, cell, ',') || !(std::istringstream(trim(cell)) >> r.ra_deg)) continue;
        if (!std::getline(ss, cell, ',') || !(std::istringstream(trim(cell)) >> r.dec_deg)) continue;
        rows.push_back(r);
    }
    return rows;
}

static double angular_separation_mas(double ra1_deg, double dec1_deg, double ra2_deg, double dec2_deg) {
    double ra1 = ra1_deg * constants::DEG_TO_RAD;
    double dec1 = dec1_deg * constants::DEG_TO_RAD;
    double ra2 = ra2_deg * constants::DEG_TO_RAD;
    double dec2 = dec2_deg * constants::DEG_TO_RAD;
    double dra = (ra1 - ra2) * std::cos(dec1);
    double ddec = dec1 - dec2;
    double dist_rad = std::sqrt(dra * dra + ddec * ddec);
    return dist_rad * (180.0 / M_PI) * 3600.0 * 1000.0; // mas
}

// Dati di benchmark_79450 (libreria): 2026-03-27 00:00 UT, JPL truth per asteroide 79450
static std::vector<RefRow> get_benchmark_79450_ref_data() {
    return {{ 61236.0, 41.9337917, 14.3172778 }};
}

int main(int argc, char* argv[]) {
    if (argc < 2) {
        std::cerr << "Usage: " << argv[0] << " <eq1_file> [ref.csv] [de441.bsp] [out_report.csv]\n";
        std::cerr << "  Same scenario as library benchmark_79450 (79450, 2026-03-27). ref.csv optional.\n";
        return 1;
    }
    std::string eq1_path = argv[1];
    std::string ref_path;
    std::string de441_path = std::getenv("DE441_PATH") ? std::getenv("DE441_PATH") : "";
    std::string out_path = "benchmark_astrometry_report.csv";
    if (argc >= 4) {
        ref_path = argv[2];
        de441_path = argv[3];
        if (argc >= 5) out_path = argv[4];
    } else if (argc >= 3) {
        if (std::string(argv[2]).size() >= 4 &&
            std::string(argv[2]).substr(std::string(argv[2]).size() - 4) == ".bsp") {
            de441_path = argv[2];
        } else {
            ref_path = argv[2];
            if (de441_path.empty()) { std::cerr << "ERROR: DE441 path required.\n"; return 1; }
        }
    }
    if (de441_path.empty() && std::getenv("DE441_PATH")) de441_path = std::getenv("DE441_PATH");

    if (de441_path.empty()) {
        std::cerr << "ERROR: DE441 path required (argv or DE441_PATH). Astrometry API needs ephemeris.\n";
        return 1;
    }

    OrbFitEQ1Parser parser;
    io::IOrbitParser::OrbitalElements eq1;
    try {
        eq1 = parser.parse(eq1_path);
    } catch (const std::exception& e) {
        std::cerr << "Failed to parse EQ1: " << e.what() << "\n";
        return 1;
    }

    types::OrbitalState<core::ECLIPJ2000, types::KeplerianTag> initial({
        eq1.semi_major_axis, eq1.eccentricity, eq1.inclination,
        eq1.longitude_asc_node, eq1.argument_perihelion, eq1.mean_anomaly
    });

    std::vector<RefRow> refs;
    if (!ref_path.empty()) {
        refs = load_ref_csv(ref_path);
    }
    if (refs.empty()) {
        refs = get_benchmark_79450_ref_data();
        std::cout << "Using benchmark_79450 reference data (79450, 2026-03-27, RA 41.934 deg, Dec 14.317 deg).\n";
    }

    AstDynConfig engine_cfg;
    engine_cfg.ephemeris_file = de441_path;
    engine_cfg.ephemeris_type = "DE441";
    engine_cfg.propagator_settings.include_planets = true;
    engine_cfg.integrator_type = "RKF78";

    AstrometricSettings a_settings;
    a_settings.light_time_correction = true;
    a_settings.stellar_aberration = true;
    a_settings.frame_conversion_to_equatorial = true;

    std::ofstream out(out_path);
    out << "Epoch_MJD,Delta_Angle_mas,Runtime_ms\n";

    for (const auto& ref : refs) {
        utils::Instant t_obs = utils::Instant::from_tt(utils::ModifiedJulianDate(ref.epoch_mjd));

        auto t0 = std::chrono::high_resolution_clock::now();
        auto result = AstrometryReducer::compute_observation(initial, t_obs, engine_cfg, a_settings);
        auto t1 = std::chrono::high_resolution_clock::now();
        double runtime_ms = std::chrono::duration<double, std::milli>(t1 - t0).count();

        if (!result) {
            std::cerr << "Epoch " << ref.epoch_mjd << ": AstrometryReducer failed.\n";
            out << std::fixed << std::setprecision(6) << ref.epoch_mjd << ",,"
                << std::setprecision(3) << runtime_ms << "\n";
            continue;
        }

        double ra_deg = result->ra.value * constants::RAD_TO_DEG;
        double dec_deg = result->dec.value * constants::RAD_TO_DEG;
        double delta_mas = angular_separation_mas(ref.ra_deg, ref.dec_deg, ra_deg, dec_deg);

        out << std::fixed << std::setprecision(6) << ref.epoch_mjd << ","
            << std::setprecision(4) << delta_mas << ","
            << std::setprecision(3) << runtime_ms << "\n";
    }

    std::cout << "Report written to " << out_path << " (" << refs.size() << " rows).\n";
    return 0;
}
