/**
 * @file phase2_astdyn_adapter.h
 * @brief Adapter AstDyn per Phase2 (IGeocentricStateProvider + setOrbit).
 */

#pragma once

#include "ioccultcalc/geocentric_state_provider.h"
#include <memory>

namespace ioccultcalc {

/** Adapter che usa AstrometryReducer; Phase2 può chiamare setOrbit e passare l’adapter all’OccultationAnalyzer. */
class Phase2AstDynAdapter : public IGeocentricStateProvider {
public:
    Phase2AstDynAdapter();
    void setOrbit(double a_au, double e, double i_rad, double node_rad, double omega_rad, double M_rad, double epoch_mjd);
    ApparentStateGeocentric getApparentStateGeocentric(double mjd_tdb) override;
    ~Phase2AstDynAdapter() override;

private:
    struct Impl;
    std::unique_ptr<Impl> impl_;
};

} // namespace ioccultcalc
