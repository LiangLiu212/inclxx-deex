// INCLXXDeEx -- the de-excitation codes of the INCL++ standalone distribution (ABLA++, ABLA07,
// GEMINI++, SMM and Fermi break-up), made usable with the INCL++ that ships inside Geant4.
//
// This is the only header a client needs. It deliberately includes no INCL++ header: the
// two INCL++ types that appear in the interface are forward-declared, so a client keeps
// seeing Geant4's INCL++ exactly as Geant4 compiled it.
//
// Typical use, once per event (the codes read the target nucleus from the Config when they are
// constructed, as they do in the INCL++ standalone program):
//
//     inclxxdeex::Settings settings = inclxxdeex::Settings::fromDataDir(dataDir);
//     inclxxdeex::DeExcitation deex(inclxxdeex::Model::ABLAXX, *theINCLConfig, settings);
//     deex.deExcite(&theEventInfo);   // remnants in, de-excitation products appended
#ifndef INCLXXDEEX_DEEXCITATION_HH
#define INCLXXDEEX_DEEXCITATION_HH 1

#include <memory>
#include <string>

namespace G4INCL {
  class Config;        // Geant4's G4INCLConfig.hh
  struct EventInfo;    // Geant4's G4INCLEventInfo.hh
}

namespace inclxxdeex {

  /// The de-excitation codes of the INCL++ standalone distribution.
  enum class Model { None, ABLAXX, ABLA07, GEMINIXX, SMM };

  /// De-excitation settings. In INCL++ standalone these are members of G4INCL::Config; Geant4
  /// compiles its INCL++ without them, so they travel separately here. The default values are
  /// the defaults of the INCL++ standalone program.
  struct Settings {
    // --- where the tables are -------------------------------------------------------------
    std::string ablaxxDataFilePath;     ///< ABLA++ : directory with frldm.dat, mass2020.dat, ...
    std::string abla07DataFilePath;     ///< ABLA07 : directory with the *.tab files, WITH a trailing '/'
    std::string geminixxDataFilePath;   ///< GEMINI++: directory containing tbl/ and tl/, WITH a trailing '/'

    // --- ABLA++ parameters ----------------------------------------------------------------
    double fissionDispCoeff = 4.5;          ///< fission dissipation coefficient
    double levDensAv = 0.073;               ///< volume level-density parameter
    double levDensAs = 0.095;               ///< surface level-density parameter
    double levDensAk = 0.0;                 ///< curvature level-density parameter
    double tempFreezeOut = -6.5;            ///< freeze-out temperature parameter
    float emissionBarrierFactorH2 = 1.1f;   ///< emission-barrier correction factors
    float emissionBarrierFactorH3 = 1.1f;
    float emissionBarrierFactorHe3 = 1.3f;
    float emissionBarrierFactorHe4 = 1.1f;
    float emissionBarrierFactorHe6 = 1.5f;

    // --- Fermi break-up: used instead of the chosen code for remnants with A <= maxMass and Z <= maxCharge
    int maxMassFermiBreakUp = 16;
    int maxChargeFermiBreakUp = 8;

    /// Settings with the three table paths filled in for the layout this package installs under
    /// <prefix>/share (the directory printed by `inclxx-deex-config --datadir`).
    static Settings fromDataDir(const std::string &dataDir);
  };

  /// Was this code compiled into the library?
  bool isAvailable(Model model);

  /// "ABLAXX", "ABLA07", "GEMINIXX", "SMM" or "none".
  const char *modelName(Model model);

  /// Inverse of modelName (exact match). Throws std::invalid_argument for an unknown name.
  Model modelFromName(const std::string &name);

  /// Version of this package.
  const char *version();

  /// Identification of the INCL++ source tree the de-excitation codes were built from.
  const char *inclxxSourceId();

  /// One de-excitation code, set up for one target nucleus.
  class DeExcitation {
  public:
    /// \param model       which code to run; Model::None gives an object whose deExcite() does nothing
    /// \param inclConfig  the INCL++ configuration of the cascade (target, projectile); it is copied
    /// \param settings    table paths and parameters; copied
    /// \throws std::invalid_argument if the code was not compiled into the library
    DeExcitation(Model model, const G4INCL::Config &inclConfig, const Settings &settings);
    ~DeExcitation();
    DeExcitation(const DeExcitation &) = delete;
    DeExcitation &operator=(const DeExcitation &) = delete;

    /// De-excite every remnant listed in the event (ARem, ZRem, EStarRem, ...) and append the
    /// products to its particle arrays -- what G4INCL::IDeExcitation::deExcite does in INCL++
    /// standalone, including the hand-over of light remnants to Fermi break-up.
    void deExcite(G4INCL::EventInfo *eventInfo);

    Model model() const;

  private:
    struct Impl;
    std::unique_ptr<Impl> fImpl;
  };

}

#endif
