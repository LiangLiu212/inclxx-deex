// INCLXXDeEx facade: the only translation unit of this package that is not INCL++ code.
#include "INCLXXDeEx/DeExcitation.hh"

#include "INCLXXDeExBuildInfo.hh"   // generated: which codes are compiled in, version strings

// The prelude parses Geant4's INCL++ headers as Geant4 compiled them, defines the bridge
// (Geant4's Config + the de-excitation settings) and maps "Config" to it, so that the INCL++
// de-excitation headers below are seen exactly as their own sources see them.
#include "deex_prelude.hh"

#include "G4INCLIDeExcitation.hh"
#ifdef INCLXXDEEX_HAVE_ABLAXX
#include "G4INCLAblaInterface.hh"
#endif
#ifdef INCLXXDEEX_HAVE_ABLA07
#include "G4INCLAbla07Interface.hh"
#endif
#ifdef INCLXXDEEX_HAVE_GEMINIXX
#include "G4INCLGEMINIXXInterface.hh"
#endif
#ifdef INCLXXDEEX_HAVE_SMM
#include "G4INCLSMMInterface.hh"
#endif

#undef Config   // from here on "G4INCL::Config" is Geant4's class again

#include <stdexcept>

namespace inclxxdeex {

  Settings Settings::fromDataDir(const std::string &dataDir) {
    Settings s;
    s.ablaxxDataFilePath = dataDir + "/de-excitation/ablaxx/upstream/data/G4ABLA3.0/";
    s.abla07DataFilePath = dataDir + "/de-excitation/abla07/upstream/tables/";
    s.geminixxDataFilePath = dataDir + "/de-excitation/geminixx/upstream/";
    return s;
  }

  bool isAvailable(Model model) {
    switch(model) {
      case Model::None:
        return true;
      case Model::ABLAXX:
#ifdef INCLXXDEEX_HAVE_ABLAXX
        return true;
#else
        return false;
#endif
      case Model::ABLA07:
#ifdef INCLXXDEEX_HAVE_ABLA07
        return true;
#else
        return false;
#endif
      case Model::GEMINIXX:
#ifdef INCLXXDEEX_HAVE_GEMINIXX
        return true;
#else
        return false;
#endif
      case Model::SMM:
#ifdef INCLXXDEEX_HAVE_SMM
        return true;
#else
        return false;
#endif
    }
    return false;
  }

  const char *modelName(Model model) {
    switch(model) {
      case Model::None:     return "none";
      case Model::ABLAXX:   return "ABLAXX";
      case Model::ABLA07:   return "ABLA07";
      case Model::GEMINIXX: return "GEMINIXX";
      case Model::SMM:      return "SMM";
    }
    return "unknown";
  }

  Model modelFromName(const std::string &name) {
    for(Model m : {Model::None, Model::ABLAXX, Model::ABLA07, Model::GEMINIXX, Model::SMM})
      if(name == modelName(m)) return m;
    throw std::invalid_argument("inclxxdeex: unknown de-excitation code '" + name + "' (known: ABLAXX, ABLA07, GEMINIXX, SMM, none)");
  }

  const char *version() { return INCLXXDEEX_VERSION; }

  const char *inclxxSourceId() { return INCLXXDEEX_INCLXX_SOURCE_ID; }

  struct DeExcitation::Impl {
    Impl(Model m, const G4INCL::Config &inclConfig, const Settings &settings) : model(m), config(inclConfig, settings) {}
    Model model;
    BridgeConfig config;                              // the adapter keeps a pointer to it: declared first, destroyed last
    std::unique_ptr<G4INCL::IDeExcitation> adapter;   // the INCL++ standalone interface class of the chosen code
  };

  DeExcitation::DeExcitation(Model model, const G4INCL::Config &inclConfig, const Settings &settings)
    : fImpl(new Impl(model, inclConfig, settings)) {
    BridgeConfig *config = &fImpl->config;
    switch(model) {
      case Model::None:
        return;
#ifdef INCLXXDEEX_HAVE_ABLAXX
      case Model::ABLAXX:
        fImpl->adapter.reset(new G4INCLAblaInterface(config));
        return;
#endif
#ifdef INCLXXDEEX_HAVE_ABLA07
      case Model::ABLA07:
        fImpl->adapter.reset(new ABLA07CXX::Abla07Interface(config));
        return;
#endif
#ifdef INCLXXDEEX_HAVE_GEMINIXX
      case Model::GEMINIXX:
        fImpl->adapter.reset(new G4INCLGEMINIXXInterface(config));
        return;
#endif
#ifdef INCLXXDEEX_HAVE_SMM
      case Model::SMM:
        fImpl->adapter.reset(new SMMCXX::SMMInterface(config));
        return;
#endif
      default:
        break;
    }
    throw std::invalid_argument(std::string("inclxxdeex: the de-excitation code ") + modelName(model)
                                + " was not compiled into this library");
  }

  DeExcitation::~DeExcitation() = default;

  void DeExcitation::deExcite(G4INCL::EventInfo *eventInfo) {
    if(fImpl->adapter) fImpl->adapter->deExcite(eventInfo);
  }

  Model DeExcitation::model() const { return fImpl->model; }

}
