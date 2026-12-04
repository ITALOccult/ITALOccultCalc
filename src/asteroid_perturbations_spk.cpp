/**
 * @file asteroid_perturbations_spk.cpp
 * @brief Implementazione perturbazioni asteroidali da SPK
 */

#include "ioccultcalc/asteroid_perturbations_spk.h"
#include "ioccultcalc/spice_spk_reader.h"
#include <algorithm>
#include <cmath>
#include <iostream>
#include <map>

namespace ioccultcalc {

// GM Sole in AU³/day² (coerente con orbit_propagator.cpp)
static constexpr double AU_TO_KM = 149597870.7;
static constexpr double DAY_TO_SEC = 86400.0;
static constexpr double GM_SUN_KM = 1.32712440041279419e11;
static constexpr double GM_SUN_AU = GM_SUN_KM / (AU_TO_KM * AU_TO_KM * AU_TO_KM) * (DAY_TO_SEC * DAY_TO_SEC);

class AsteroidPerturbationsSPK::Impl {
public:
    std::shared_ptr<SPICESPKReader> spk_reader;
    std::vector<int> asteroid_ids;

    /** Filtra: solo asteroidi (escludi pianeti 1-10, Luna 301, etc.) */
    static std::vector<int> filterAsteroidIds(const std::vector<int>& all) {
        std::vector<int> out;
        for (int id : all) {
            if (id <= 10) continue;   // Mercurio-Sole
            if (id == 301) continue;   // Luna (alcuni kernel)
            if (id == 399) continue;   // Earth (se presente in SPK planetario)
            // Asteroidi numerati: NAIF = 2000000 + number
            if (id >= 2000001 && id <= 2009999) { out.push_back(id); continue; }
            // Pluto (opzionale, spesso in kernel asteroidi)
            if (id == 2134340) { out.push_back(id); continue; }
        }
        return out;
    }
};

AsteroidPerturbationsSPK::AsteroidPerturbationsSPK() : pImpl(std::make_unique<Impl>()) {}
AsteroidPerturbationsSPK::~AsteroidPerturbationsSPK() = default;

double AsteroidPerturbationsSPK::getAsteroidMassSolar(int naif_id) {
    // Masse in masse solari (Baer et al., JPL; Hilton; letteratura)
    // GM in AU³/day² = GM_SUN_AU * mass_solar => mass_solar = GM_ast / GM_SUN_AU
    static const std::map<int, double> masses = {
        {2000001, 4.72e-10},   // 1 Ceres
        {2000002, 1.03e-10},   // 2 Pallas
        {2000003, 1.49e-11},   // 3 Juno
        {2000004, 1.35e-10},   // 4 Vesta
        {2000006, 7.0e-12},    // 6 Hebe
        {2000007, 6.48e-12},  // 7 Iris
        {2000010, 4.39e-11},  // 10 Hygiea
        {2000015, 2.9e-12},   // 15 Eunomia
        {2000016, 2.7e-12},   // 16 Psyche
        {2000029, 1.0e-12},   // 29 Amphitrite
        {2000052, 2.6e-12},   // 52 Europa
        {2000065, 1.1e-12},   // 65 Cybele
        {2000087, 1.1e-12},   // 87 Sylvia
        {2000088, 1.2e-12},   // 88 Thisbe
        {2000511, 3.0e-12},   // 511 Davida
        {2000704, 2.6e-12},   // 704 Interamnia
        {2134340, 6.58e-9},   // Pluto
    };
    auto it = masses.find(naif_id);
    return it != masses.end() ? it->second : 0.0;
}

bool AsteroidPerturbationsSPK::loadFromSPK(const std::string& spk_path) {
    pImpl->spk_reader = std::make_shared<SPICESPKReader>();
    if (!pImpl->spk_reader->loadFile(spk_path)) {
        std::cerr << "[AsteroidPerturbationsSPK] Failed to load " << spk_path << std::endl;
        return false;
    }
    std::vector<int> all = pImpl->spk_reader->getAvailableBodies();
    pImpl->asteroid_ids = Impl::filterAsteroidIds(all);
    std::cout << "[AsteroidPerturbationsSPK] Loaded " << pImpl->asteroid_ids.size()
              << " asteroids from " << spk_path << std::endl;
    return true;
}

bool AsteroidPerturbationsSPK::isLoaded() const {
    return pImpl->spk_reader && pImpl->spk_reader->isLoaded();
}

size_t AsteroidPerturbationsSPK::asteroidCount() const {
    return pImpl->asteroid_ids.size();
}

Vector3D AsteroidPerturbationsSPK::getAcceleration(const Vector3D& target_pos, double jd) const {
    Vector3D acc(0, 0, 0);
    if (!pImpl->spk_reader || !pImpl->spk_reader->isLoaded())
        return acc;

    const double G = GM_SUN_AU;
    const int centerId = 10;  // Sole

    for (int ast_id : pImpl->asteroid_ids) {
        double mass = getAsteroidMassSolar(ast_id);
        if (mass <= 0.0) continue;

        try {
            Vector3D ast_pos = pImpl->spk_reader->getPosition(ast_id, jd, centerId);
            Vector3D d = ast_pos - target_pos;
            double d_mag = d.magnitude();
            if (d_mag < 1e-10) continue;

            double d3 = d_mag * d_mag * d_mag;
            double rp = ast_pos.magnitude();
            double rp3 = rp * rp * rp;
            double fac = G * mass;
            acc.x += fac * (d.x / d3 - ast_pos.x / rp3);
            acc.y += fac * (d.y / d3 - ast_pos.y / rp3);
            acc.z += fac * (d.z / d3 - ast_pos.z / rp3);
        } catch (const std::exception&) {
            continue;
        }
    }
    return acc;
}

Vector3D AsteroidPerturbationsSPK::getAccelerationSelected(const Vector3D& target_pos, double jd,
                                                         double min_mass_solar,
                                                         double max_distance_au,
                                                         int max_asteroids) const {
    Vector3D acc(0, 0, 0);
    if (!pImpl->spk_reader || !pImpl->spk_reader->isLoaded())
        return acc;

    struct Item { int id; double influence; };
    std::vector<Item> relevant;

    const int centerId = 10;
    for (int ast_id : pImpl->asteroid_ids) {
        double mass = getAsteroidMassSolar(ast_id);
        if (mass < min_mass_solar) continue;
        try {
            Vector3D ast_pos = pImpl->spk_reader->getPosition(ast_id, jd, centerId);
            Vector3D d = ast_pos - target_pos;
            double dist = d.magnitude();
            if (dist > max_distance_au) continue;
            if (dist < 1e-10) continue;
            double influence = mass / (dist * dist);
            relevant.push_back({ast_id, influence});
        } catch (const std::exception&) {
            continue;
        }
    }

    std::sort(relevant.begin(), relevant.end(),
              [](const Item& a, const Item& b) { return a.influence > b.influence; });
    if (max_asteroids > 0 && (int)relevant.size() > max_asteroids)
        relevant.resize(max_asteroids);

    const double G = GM_SUN_AU;
    for (const Item& it : relevant) {
        double mass = getAsteroidMassSolar(it.id);
        Vector3D ast_pos = pImpl->spk_reader->getPosition(it.id, jd, centerId);
        Vector3D d = ast_pos - target_pos;
        double d_mag = d.magnitude();
        double d3 = d_mag * d_mag * d_mag;
        double rp = ast_pos.magnitude();
        double rp3 = rp * rp * rp;
        double fac = G * mass;
        acc.x += fac * (d.x / d3 - ast_pos.x / rp3);
        acc.y += fac * (d.y / d3 - ast_pos.y / rp3);
        acc.z += fac * (d.z / d3 - ast_pos.z / rp3);
    }
    return acc;
}

} // namespace ioccultcalc
