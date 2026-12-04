// Real test: occultations of asteroid 138716 on 2026-Mar-03
// Window MJD 61101–61103 (2–4 March 2026)

#include "ioccultcalc/config_manager.h"
#include "ioc_gaialib/unified_gaia_catalog.h"
#include "starmap/StarMap.h"
#include "phase1_candidate_screening.h"
#include "phase2_occultation_geometry.h"
#include "ioccultcalc/spice_spk_reader.h"
#include "astdyn_wrapper.h"
#include <iostream>
#include <iomanip>

using namespace ioccultcalc;

int main(int argc, char* argv[]) {
    starmap::config::LibraryConfig::CatalogPaths paths;
    paths.gaiaSaoDatabase = std::string(getenv("HOME")) + "/.catalog/crossreference/gaia_sao_xmatch.db";
    paths.iauCatalog = "/Users/michelebigi/Documents/Develop/ASTDYN/IOccultCalc/external/IOC_GaiaLib/data/IAU-CSN.json";
    paths.starNamesDatabase = "/Users/michelebigi/Documents/Develop/ASTDYN/IOccultCalc/external/IOC_GaiaLib/data/common_star_names.csv";
    starmap::initialize(paths);

    std::string homeDir = getenv("HOME");
    nlohmann::json gaiaConfJson;
    gaiaConfJson["catalog_type"] = "sqlite_dr3";
    gaiaConfJson["sqlite_file_path"] = homeDir + "/.catalog/crossreference/gaia_dr3_occult_pro.db";
    gaiaConfJson["log_level"] = "warning";
    ioc::gaia::UnifiedGaiaCatalog::initialize(gaiaConfJson.dump());

    std::cout << "=== Occultations of 138716 on 2026-Mar-03 (test reale) ===" << std::endl;

    try {
        Phase1Config p1Config;
        p1Config.asteroid_name = "138716";
        p1Config.max_magnitude = 14.0;
        p1Config.corridor_width_deg = 5.0;
        p1Config.start_mjd_tdb = 61101.0;  // 2026-03-02
        p1Config.end_mjd_tdb = 61103.0;    // 2026-03-04
        p1Config.threshold_arcsec = 600.0;

        auto spk = std::make_shared<SPICESPKReader>();
        std::string kernelsDir = homeDir + "/.ioccultcalc/ephemerides/";
        if (!spk->loadFile(kernelsDir + "de441_part-2.bsp") && !spk->loadFile(kernelsDir + "de440.bsp") && !spk->loadFile(kernelsDir + "de441.bsp")) {
            std::cerr << "Critical: Failed to load DE ephemeris.\n";
            std::cerr << "  Put de441_part-2.bsp, de440.bsp, or de441.bsp in:\n  " << kernelsDir << "\n";
            std::cerr << "  Download from: https://naif.jpl.nasa.gov/pub/naif/generic_kernels/spk/planets/\n";
            return 1;
        }
        std::cout << "Ephemeris loaded." << std::endl;

        auto shared_astdyn = std::make_shared<AstDynWrapper>(PropagationSettings::highAccuracy());
        Phase1CandidateScreening p1;
        p1.setSPKReader(spk);
        Phase2OccultationGeometry p2;
        p2.setAstDynWrapper(shared_astdyn);
        p2.setSPKReader(spk);

        std::cout << "Loading 138716 from SQLite DB..." << std::endl;
        bool p1_loaded = p1.loadAsteroidFromDB(138716);
        bool p2_loaded = p2.loadAsteroidFromDB(138716);
        if (!p1_loaded || !p2_loaded) {
            std::cerr << "Failed to load asteroid 138716 from database. Ensure elements exist in AsteroidSqliteDatabase." << std::endl;
            return 1;
        }
        std::cout << "Asteroid 138716 loaded." << std::endl;

        std::cout << "Running Phase 1 screening..." << std::endl;
        Phase1Results p1Results = p1.screenCandidates(p1Config);
        std::cout << "Phase 1 candidates: " << p1Results.candidates.size() << std::endl;

        if (p1Results.candidates.empty()) {
            std::cout << "No candidates in corridor for 2026-Mar-03." << std::endl;
            return 0;
        }

        Phase2Config p2Config;
        p2Config.refine_orbit = true;
        p2Config.use_horizons = false;
        std::cout << "Running Phase 2 precise geometry..." << std::endl;
        std::vector<Phase2OccultationEvent> events = p2.calculatePreciseGeometry(p1Results.candidates, p2Config);

        std::cout << "\n=== RISULTATI OCCULTAZIONI 138716 (2026-Mar-03) ===" << std::endl;
        for (size_t i = 0; i < events.size(); ++i) {
            const auto& evt = events[i];
            std::cout << "--- Evento " << (i + 1) << " ---\n";
            std::cout << "  Stella RA: " << std::fixed << std::setprecision(5) << evt.star_ra_deg << " Dec: " << evt.star_dec_deg << "\n";
            std::cout << "  CA: " << (evt.min_dist_mas / 1000.0) << " arcsec  MJD TDB: " << evt.mjd_tdb << "\n";
            if (evt.shadow_path.empty()) {
                std::cout << "  Ombra: NO (miss)\n";
            } else {
                size_t c = evt.shadow_path.size() / 2;
                const auto& pt = evt.shadow_path[c];
                std::cout << "  Ombra centro: Lat " << pt.lat_deg << " Lon " << pt.lon_deg << "  MJD " << pt.mjd_tdb << " (" << evt.shadow_path.size() << " punti)\n";
            }
            std::cout << std::endl;
        }
        std::cout << "Totale eventi Phase2: " << events.size() << std::endl;
        return 0;

    } catch (const std::exception& e) {
        std::cerr << "Error: " << e.what() << std::endl;
        return 1;
    }
}
