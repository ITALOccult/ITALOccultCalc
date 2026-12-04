/**
 * @file geocentric_state_provider.h
 * @brief Interfaccia per fornire stato apparente geocentrico (RA/Dec, distanza).
 * Usata da Phase2 e OccultationAnalyzer; implementata con AstDyn (AstrometryReducer).
 */

#pragma once

#include <memory>
#include <Eigen/Dense>

namespace ioccultcalc {

struct ApparentStateGeocentric {
    double ra_deg = 0;
    double dec_deg = 0;
    double distance_au = 0;
    Eigen::Vector3d position = Eigen::Vector3d::Zero();
};

/** Implementazioni: Phase2 (AstDyn) o wrapper legacy. */
class IGeocentricStateProvider {
public:
    virtual ~IGeocentricStateProvider() = default;
    virtual ApparentStateGeocentric getApparentStateGeocentric(double mjd_tdb) = 0;
};

} // namespace ioccultcalc
