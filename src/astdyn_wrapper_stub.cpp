/**
 * Stub implementation of AstDynWrapper when building against AstDyn main
 * (HighPrecisionPropagator/STMPropagator removed). Phase1/Phase2 use Phase2AstDynAdapter.
 */
#include "astdyn_wrapper.h"
#include "ioccultcalc/orbital_elements.h"
#include <stdexcept>

namespace ioccultcalc {

AstDynWrapper::AstDynWrapper(const PropagationSettings&) : initialized_(false), current_epoch_mjd_(0.0) {}
AstDynWrapper::~AstDynWrapper() = default;

bool AstDynWrapper::loadFromEQ1File(const std::string&) { return false; }
bool AstDynWrapper::loadFromHorizons(const std::string&, double) { return false; }

void AstDynWrapper::setKeplerianElements(double, double, double, double, double, double, double,
    const std::string&, astdyn::propagation::HighPrecisionPropagator::InputFrame, double, double, double,
    const std::optional<Eigen::Matrix<double, 6, 6>>&) { initialized_ = true; }

void AstDynWrapper::setCartesianElements(const Eigen::Vector3d&, const Eigen::Vector3d&, double,
    const std::string&, astdyn::propagation::HighPrecisionPropagator::InputFrame) { initialized_ = true; }

void AstDynWrapper::setAsteroidElements(const AstDynEquinoctialElements&) { initialized_ = true; }

void AstDynWrapper::setEquinoctialElements(double, double, double, double, double, double, double,
    const std::string&, astdyn::propagation::HighPrecisionPropagator::InputFrame,
    const std::optional<Eigen::Matrix<double, 6, 6>>&) { initialized_ = true; }

void AstDynWrapper::setMeanEquinoctialElements(double, double, double, double, double, double, double, const std::string&) { initialized_ = true; }

CartesianStateICRF AstDynWrapper::propagateToEpoch(double target_mjd_tdb) {
    CartesianStateICRF out;
    out.epoch_mjd_tdb = target_mjd_tdb;
    if (!initialized_) throw std::runtime_error("AstDynWrapper stub: not initialized");
    return out;
}

FitResult AstDynWrapper::runFit(const std::string&, bool) { return {}; }

astdyn::propagation::HighPrecisionPropagator::ObservationResult AstDynWrapper::calculateObservation(double target_mjd_tdb) {
    astdyn::propagation::HighPrecisionPropagator::ObservationResult out;
    out.epoch_mjd_tdb = target_mjd_tdb;
    if (!initialized_) throw std::runtime_error("AstDynWrapper stub: not initialized");
    return out;
}

std::string AstDynWrapper::getObjectName() const { return object_name_; }

void AstDynWrapper::setSPKReader(std::shared_ptr<void>) {}

AstDynWrapper::ApparentState AstDynWrapper::getApparentStateGeocentric(double) {
    ApparentState s;
    if (!initialized_) return s;
    return s;
}

astdyn::io::IOrbitParser::OrbitalElements AstDynWrapper::getKeplerianElements() const { return current_elements_; }

std::string AstDynWrapper::extractObjectNameFromEQ1(const std::string& p) { (void)p; return ""; }

CartesianStateICRF AstDynWrapper::eclipticToICRF(const astdyn::propagation::CartesianElements&, double) {
    return CartesianStateICRF();
}

} // namespace ioccultcalc
