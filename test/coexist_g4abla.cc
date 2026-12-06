// Coexistence test: the ABLA++ of INCL++ standalone (inside libINCLXXDeEx, symbols private) and
// Geant4's own ABLA (G4AblaInterface, same global class names, different revision) in ONE
// process. Without the symbol hiding done at link time, one copy would call into the other.
//
// Order: this library's ABLA++, then Geant4's G4Abla and Geant4's default de-excitation
// handler, then this library's ABLA++ again. Fails if anything does not conserve A and Z or
// if the two runs of this library's ABLA++ disagree.
#include "INCLXXDeEx/DeExcitation.hh"

#include "G4INCLConfig.hh"
#include "G4INCLEventInfo.hh"
#include "G4INCLParticleTable.hh"
#include "G4INCLRandom.hh"

#include "G4AblaInterface.hh"   // Geant4's ABLA
#include "G4BaryonConstructor.hh"
#include "G4BosonConstructor.hh"
#include "G4ExcitationHandler.hh"
#include "G4Fragment.hh"
#include "G4GenericIon.hh"
#include "G4IonConstructor.hh"
#include "G4LeptonConstructor.hh"
#include "G4LorentzVector.hh"
#include "G4MesonConstructor.hh"
#include "G4NucleiProperties.hh"
#include "G4ParticleTable.hh"
#include "G4PhysicsModelCatalog.hh"
#include "G4ProcessManager.hh"
#include "G4ReactionProduct.hh"
#include "G4ReactionProductVector.hh"
#include "G4ShortLivedConstructor.hh"
#include "G4SystemOfUnits.hh"
#include "Randomize.hh"

#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <functional>
#include <string>

namespace {
  const int A0 = 39, Z0 = 18;
  const double eStar = 60.;

  struct Stat {
    double n = 0, n2 = 0;
    long events = 0, bad = 0;
    double mean() const { return n / events; }
    double err() const { const double m = mean(); return std::sqrt(std::max(0., n2 / events - m * m) / events); }
  };

  Stat runStandaloneAbla(const G4INCL::Config &config, const inclxxdeex::Settings &settings, int nEvents) {
    static G4INCL::EventInfo ei;
    Stat s;
    inclxxdeex::DeExcitation deex(inclxxdeex::Model::ABLAXX, config, settings);
    for(int iev = 0; iev < nEvents; ++iev) {
      ei.reset();
      G4INCL::EventInfo::eventNumber = iev;
      ei.At = 40; ei.Zt = 18; ei.St = 0;
      ei.nRemnants = 1;
      ei.ARem[0] = A0; ei.ZRem[0] = Z0; ei.SRem[0] = 0;
      ei.EStarRem[0] = eStar;
      ei.JRem[0] = 2.; ei.jzRem[0] = 2.;
      ei.pxRem[0] = 30.; ei.pyRem[0] = -20.; ei.pzRem[0] = 150.;
      deex.deExcite(&ei);
      int sumA = 0, sumZ = 0, nNeutrons = 0;
      for(int j = 0; j < ei.nParticles; ++j) {
        sumA += ei.A[j]; sumZ += ei.Z[j];
        if(ei.A[j] == 1 && ei.Z[j] == 0) ++nNeutrons;
      }
      if(sumA != A0 || sumZ != Z0) ++s.bad;
      s.n += nNeutrons; s.n2 += nNeutrons * nNeutrons; ++s.events;
    }
    return s;
  }

  Stat runGeant4(const std::function<G4ReactionProductVector *(G4Fragment &)> &deExcite, int nEvents) {
    Stat s;
    const double mass = G4NucleiProperties::GetNuclearMass(A0, Z0) + eStar;
    const double px = 30., py = -20., pz = 150.;
    const G4LorentzVector p4(px, py, pz, std::sqrt(px * px + py * py + pz * pz + mass * mass));
    for(int iev = 0; iev < nEvents; ++iev) {
      G4Fragment fragment(A0, Z0, p4);
      G4ReactionProductVector *products = deExcite(fragment);
      int sumA = 0, sumZ = 0, nNeutrons = 0;
      for(G4ReactionProduct *p : *products) {
        const int a = p->GetDefinition()->GetBaryonNumber();
        const int z = (int)std::lround(p->GetDefinition()->GetPDGCharge() / eplus);
        if(a > 0) { sumA += a; sumZ += z; }
        if(a == 1 && z == 0) ++nNeutrons;
        delete p;
      }
      delete products;
      if(sumA != A0 || sumZ != Z0) ++s.bad;
      s.n += nNeutrons; s.n2 += nNeutrons * nNeutrons; ++s.events;
    }
    return s;
  }
}

int main(int argc, char **argv) {
  if(argc < 2) { std::fprintf(stderr, "usage: %s <ABLA++ table directory> [events]\n", argv[0]); return 2; }
  inclxxdeex::Settings settings;
  settings.ablaxxDataFilePath = argv[1];
  const int nEvents = argc > 2 ? std::atoi(argv[2]) : 5000;

  G4LeptonConstructor::ConstructParticle();
  G4MesonConstructor::ConstructParticle();
  G4BaryonConstructor::ConstructParticle();
  G4BosonConstructor::ConstructParticle();
  G4IonConstructor::ConstructParticle();
  { G4ShortLivedConstructor shortLived; shortLived.ConstructParticle(); }
  G4ParticleTable::GetParticleTable()->SetReadiness(true);
  G4GenericIon *genericIon = G4GenericIon::Definition();
  if(!genericIon->GetProcessManager()) genericIon->SetProcessManager(new G4ProcessManager(genericIon));   // lets Geant4 create ions on the fly
  G4PhysicsModelCatalog::Initialize();
  G4Random::setTheSeed(20261125);

  G4INCL::Config config;
  config.setTargetA(40); config.setTargetZ(18); config.setTargetS(0);
  G4INCL::Random::initialize(&config);
  G4INCL::ParticleTable::initialize(&config);

  const Stat first = runStandaloneAbla(config, settings, nEvents);
  G4AblaInterface g4abla;                 // Geant4's ABLA (tables from $G4ABLADATA)
  G4ExcitationHandler g4handler;          // Geant4's default de-excitation chain
  g4handler.Initialise();
  const Stat g4a = runGeant4([&](G4Fragment &f) { return g4abla.DeExcite(f); }, nEvents);
  const Stat g4h = runGeant4([&](G4Fragment &f) { return g4handler.BreakItUp(f); }, nEvents);
  const Stat second = runStandaloneAbla(config, settings, nEvents);

  std::printf("\nAr39* at %.0f MeV, %d events each: neutrons per event\n", eStar, nEvents);
  std::printf("  INCL++ standalone ABLA++ (this library), before : %.3f +- %.3f   A,Z not conserved: %ld\n", first.mean(), first.err(), first.bad);
  std::printf("  Geant4 G4Abla                                   : %.3f +- %.3f   A,Z not conserved: %ld\n", g4a.mean(), g4a.err(), g4a.bad);
  std::printf("  Geant4 G4ExcitationHandler                      : %.3f +- %.3f   A,Z not conserved: %ld\n", g4h.mean(), g4h.err(), g4h.bad);
  std::printf("  INCL++ standalone ABLA++ (this library), after  : %.3f +- %.3f   A,Z not conserved: %ld\n", second.mean(), second.err(), second.bad);

  const double pull = (first.mean() - second.mean()) / std::hypot(first.err(), second.err());
  const bool ok = first.bad == 0 && second.bad == 0 && g4a.bad == 0 && g4h.bad == 0 && std::fabs(pull) < 5.;
  std::printf("  before/after difference: %+.1f standard errors\n%s\n", pull, ok ? "coexistence ok" : "COEXISTENCE FAILED");
  return ok ? 0 : 1;
}
