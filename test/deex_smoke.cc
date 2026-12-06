// Smoke test and usage example for INCLXXDeEx.
//
// Sets up Geant4's particle tables without a run manager, initialises the two INCL++ services
// the de-excitation codes use (random numbers, particle table), then pushes excited remnants
// through every code compiled into the library. An excited Ar39 goes to the chosen code; a
// C11 goes to Fermi break-up (A <= 16, Z <= 8), whichever code is chosen.
//
// Fails (exit status 1) if any event does not conserve A and Z, or if nothing is emitted.
#include "INCLXXDeEx/DeExcitation.hh"

// INCL++ as shipped in Geant4
#include "G4INCLConfig.hh"
#include "G4INCLEventInfo.hh"
#include "G4INCLParticleTable.hh"
#include "G4INCLRandom.hh"

// Geant4
#include "G4BaryonConstructor.hh"
#include "G4BosonConstructor.hh"
#include "G4GenericIon.hh"
#include "G4IonConstructor.hh"
#include "G4LeptonConstructor.hh"
#include "G4MesonConstructor.hh"
#include "G4ParticleTable.hh"
#include "G4ShortLivedConstructor.hh"
#include "Randomize.hh"

#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <string>

namespace {

  struct Remnant { const char *name; int A, Z; double eStar; };

  struct Result {
    double n = 0, p = 0, alpha = 0, gamma = 0, other = 0, aMax = 0;
    long events = 0, notConserved = 0;
  };

  void fillRemnant(G4INCL::EventInfo &ei, const Remnant &r, int iev) {
    const double px = 30., py = -20., pz = 150.;   // MeV/c
    const double mass = G4INCL::ParticleTable::getTableMass(r.A, r.Z, 0) + r.eStar;
    const double pTot = std::sqrt(px * px + py * py + pz * pz);
    ei.reset();
    G4INCL::EventInfo::eventNumber = iev;
    ei.At = 40; ei.Zt = 18; ei.St = 0;
    ei.nCascadeParticles = 0;
    ei.nRemnants = 1;
    ei.ARem[0] = r.A; ei.ZRem[0] = r.Z; ei.SRem[0] = 0;
    ei.EStarRem[0] = r.eStar;
    ei.JRem[0] = 2.; ei.jxRem[0] = 0.; ei.jyRem[0] = 0.; ei.jzRem[0] = 2.;
    ei.EKinRem[0] = std::sqrt(pTot * pTot + mass * mass) - mass;
    ei.pxRem[0] = px; ei.pyRem[0] = py; ei.pzRem[0] = pz;
    ei.thetaRem[0] = std::acos(pz / pTot) * 180. / M_PI;
    ei.phiRem[0] = std::atan2(py, px) * 180. / M_PI;
  }

  void tally(const G4INCL::EventInfo &ei, const Remnant &r, Result &res) {
    int sumA = 0, sumZ = 0, aMax = 0;
    for(int j = 0; j < ei.nParticles; ++j) {
      const int a = ei.A[j], z = ei.Z[j];
      sumA += a; sumZ += z;
      if(a > aMax) aMax = a;
      if(a == 0) res.gamma += 1;
      else if(a == 1 && z == 0) res.n += 1;
      else if(a == 1 && z == 1) res.p += 1;
      else if(a == 4 && z == 2) res.alpha += 1;
      else if(a <= 4) res.other += 1;
    }
    res.aMax += aMax;
    if(sumA != r.A || sumZ != r.Z) ++res.notConserved;
    ++res.events;
  }

  // nPerEvent events build a fresh DeExcitation each time (what a generator does when the
  // target changes from event to event); the rest reuse one object.
  Result run(inclxxdeex::Model model, const G4INCL::Config &config, const inclxxdeex::Settings &settings,
             const Remnant &r, int nEvents, int nPerEvent) {
    static G4INCL::EventInfo ei;   // large arrays: keep it off the stack
    Result res;
    for(int iev = 0; iev < nPerEvent && iev < nEvents; ++iev) {
      fillRemnant(ei, r, iev);
      inclxxdeex::DeExcitation deex(model, config, settings);
      deex.deExcite(&ei);
      tally(ei, r, res);
    }
    inclxxdeex::DeExcitation deex(model, config, settings);
    for(int iev = nPerEvent; iev < nEvents; ++iev) {
      fillRemnant(ei, r, iev);
      deex.deExcite(&ei);
      tally(ei, r, res);
    }
    return res;
  }

}

int main(int argc, char **argv) {
  inclxxdeex::Settings settings;
  int nEvents = 2000;
  for(int i = 1; i < argc; ++i) {
    const std::string a = argv[i];
    auto next = [&]() -> std::string { if(i + 1 >= argc) { std::fprintf(stderr, "missing value after %s\n", a.c_str()); std::exit(2); } return argv[++i]; };
    if(a == "--datadir") settings = inclxxdeex::Settings::fromDataDir(next());
    else if(a == "--ablaxx") settings.ablaxxDataFilePath = next();
    else if(a == "--abla07") settings.abla07DataFilePath = next();
    else if(a == "--geminixx") settings.geminixxDataFilePath = next();
    else if(a == "--events") nEvents = std::atoi(next().c_str());
    else {
      std::fprintf(stderr, "usage: %s (--datadir <dir> | --ablaxx <dir> --abla07 <dir/> --geminixx <dir/>) [--events N]\n", argv[0]);
      return 2;
    }
  }

  // Geant4 particle tables, no run manager. INCL++'s particle table looks up "omega", which
  // Geant4 creates with the short-lived particles.
  G4LeptonConstructor::ConstructParticle();
  G4MesonConstructor::ConstructParticle();
  G4BaryonConstructor::ConstructParticle();
  G4BosonConstructor::ConstructParticle();
  G4IonConstructor::ConstructParticle();
  { G4ShortLivedConstructor shortLived; shortLived.ConstructParticle(); }
  G4ParticleTable::GetParticleTable()->SetReadiness(true);
  G4GenericIon::Definition();
  G4Random::setTheSeed(20261125);   // in Geant4, INCL++ draws its random numbers from Geant4's engine

  // The cascade's configuration: here just a target; the de-excitation codes read it at construction.
  G4INCL::Config config;
  config.setTargetA(40); config.setTargetZ(18); config.setTargetS(0);
  G4INCL::Random::initialize(&config);
  G4INCL::ParticleTable::initialize(&config);

  std::printf("INCLXXDeEx %s | INCL++ source: %s\n", inclxxdeex::version(), inclxxdeex::inclxxSourceId());
  std::printf("%d events per line; the first 200 of each build a new DeExcitation object per event\n\n", nEvents);

  const Remnant remnants[] = {{"Ar39* 40 MeV", 39, 18, 40.}, {"C11* 25 MeV (Fermi break-up)", 11, 6, 25.}};
  const inclxxdeex::Model models[] = {inclxxdeex::Model::ABLAXX, inclxxdeex::Model::ABLA07, inclxxdeex::Model::GEMINIXX, inclxxdeex::Model::SMM};

  int failures = 0, nRun = 0;
  for(inclxxdeex::Model model : models) {
    if(!inclxxdeex::isAvailable(model)) {
      std::printf("%-9s not compiled into this library, skipped\n", inclxxdeex::modelName(model));
      continue;
    }
    for(const Remnant &r : remnants) {
      const Result res = run(model, config, settings, r, nEvents, 200);
      const double N = res.events;
      const double emitted = (res.n + res.p + res.alpha + res.other) / N;
      const bool ok = res.notConserved == 0 && emitted > 0.;
      std::printf("%-9s %-29s n %5.2f  p %5.2f  alpha %5.3f  gamma %5.2f  <Amax> %5.2f | A,Z not conserved in %ld of %ld events  %s\n",
                  inclxxdeex::modelName(model), r.name, res.n / N, res.p / N, res.alpha / N, res.gamma / N, res.aMax / N,
                  res.notConserved, res.events, ok ? "ok" : "FAILED");
      if(!ok) ++failures;
      ++nRun;
    }
  }

  // Model::None must be accepted and do nothing.
  {
    static G4INCL::EventInfo ei;
    fillRemnant(ei, remnants[0], 0);
    inclxxdeex::DeExcitation none(inclxxdeex::Model::None, config, settings);
    none.deExcite(&ei);
    if(ei.nParticles != 0 || ei.nRemnants != 1) { std::printf("Model::None changed the event  FAILED\n"); ++failures; }
  }

  if(nRun == 0) { std::printf("no de-excitation code available  FAILED\n"); return 1; }
  std::printf("\n%s\n", failures == 0 ? "all checks passed" : "SOME CHECKS FAILED");
  return failures == 0 ? 0 : 1;
}
