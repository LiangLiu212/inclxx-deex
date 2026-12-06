// Private to the INCLXXDeEx build.
//
// The de-excitation codes of INCL++ standalone read their settings from G4INCL::Config
// (data paths, ABLA++ parameters, Fermi break-up limits). In Geant4's INCL++ those members and
// their getters are compiled out (#ifdef INCL_DEEXCITATION_*), and they cannot be switched
// back on from outside: that would change the layout of G4INCL::Config and break binary
// compatibility with Geant4's library.
//
// BridgeConfig is an untouched Geant4 Config (as its base class, copied from the client's)
// plus exactly those getters, under the names the de-excitation sources already call.
#ifndef INCLXXDEEX_BRIDGECONFIG_HH
#define INCLXXDEEX_BRIDGECONFIG_HH 1

#include "G4INCLConfig.hh"               // Geant4's header; must be parsed before any INCL_DEEXCITATION_* macro exists
#include "INCLXXDeEx/DeExcitation.hh"

#include <string>

namespace inclxxdeex {

  class BridgeConfig : public G4INCL::Config {
  public:
    BridgeConfig(const G4INCL::Config &inclConfig, const Settings &settings)
      : G4INCL::Config(inclConfig), fSettings(settings) {}

    // --- ABLA++ (G4AblaDataFile.cc, G4Abla::SetParameters) ---
    std::string const &getABLAXXDataFilePath() const { return fSettings.ablaxxDataFilePath; }
    double getFissionDispCoeff() const { return fSettings.fissionDispCoeff; }
    double getLevDensAv() const { return fSettings.levDensAv; }
    double getLevDensAs() const { return fSettings.levDensAs; }
    double getLevDensAk() const { return fSettings.levDensAk; }
    double getTempFreezeOut() const { return fSettings.tempFreezeOut; }
    float getEmissionBarrierFactorH2() const { return fSettings.emissionBarrierFactorH2; }
    float getEmissionBarrierFactorH3() const { return fSettings.emissionBarrierFactorH3; }
    float getEmissionBarrierFactorHe3() const { return fSettings.emissionBarrierFactorHe3; }
    float getEmissionBarrierFactorHe4() const { return fSettings.emissionBarrierFactorHe4; }
    float getEmissionBarrierFactorHe6() const { return fSettings.emissionBarrierFactorHe6; }

    // --- ABLA07 (G4INCLAbla07Interface.cc) ---
    std::string const &getABLA07DataFilePath() const { return fSettings.abla07DataFilePath; }

    // --- GEMINI++ (G4INCLGEMINIXXInterface.cc) ---
    std::string const &getGEMINIXXDataFilePath() const { return fSettings.geminixxDataFilePath; }

    // --- Fermi break-up hand-over (G4INCLIDeExcitation.cc) ---
    int getMaxMassFermiBreakUp() const { return fSettings.maxMassFermiBreakUp; }
    int getMaxChargeFermiBreakUp() const { return fSettings.maxChargeFermiBreakUp; }

  private:
    Settings fSettings;
  };

}

#endif
