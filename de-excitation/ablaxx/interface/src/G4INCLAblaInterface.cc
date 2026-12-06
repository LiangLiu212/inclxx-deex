#include "G4INCLAblaInterface.hh"
#include "G4INCLGlobals.hh"
#include "G4INCLParticle.hh"
#include "G4INCLParticleSpecies.hh"
#include "G4INCLParticleTable.hh"
#include <cmath>
#include <iostream>

G4INCLAblaInterface::G4INCLAblaInterface(G4INCL::Config *config)
    : IDeExcitation(config), theConfig(config), ablaResult(new G4AblaOutput),
      theABLAModel(new G4Abla(theConfig, ablaResult)) {
  theABLAModel->initEvapora();

  const G4int Zt = theConfig->getTargetZ();
  G4int At;
  if (theConfig->isNaturalTarget()) {
    At = G4INCL::ParticleTable::getNaturalIsotopicDistribution(Zt)
             .getIsotopes()
             .back()
             .theA;
  } else {
    At = theConfig->getTargetA();
  }

  theABLAModel->SetParameters(At, Zt);
}

G4INCLAblaInterface::~G4INCLAblaInterface() {
  delete ablaResult;
  delete theABLAModel;
}

void G4INCLAblaInterface::deExciteRemnant(G4INCL::EventInfo *eventInfo,
                                          const G4int i) {
  G4int particleIndex = eventInfo->nParticles;
  
 // if (eventInfo->ZRem[i]>7)
 // std::cout<<eventInfo->ZRem[i]<<" "<<eventInfo->ARem[i]<<" "<<eventInfo->EStarRem[i]<<std::endl;
  
  
  theABLAModel->DeexcitationAblaxx(eventInfo->ARem[i], eventInfo->ZRem[i],
                                   eventInfo->EStarRem[i], eventInfo->JRem[i],
                                   eventInfo->pxRem[i], eventInfo->pyRem[i],
                                   eventInfo->pzRem[i], eventInfo->eventNumber,
                                   eventInfo->SRem[i], eventInfo->At);

  for (G4int j = 0; j < ablaResult->ntrack; ++j) 
  { // Copy ABLAXX result to the EventInfo
    eventInfo->A[particleIndex] = ablaResult->avv[j];
    eventInfo->Z[particleIndex] = ablaResult->zvv[j];
    eventInfo->S[particleIndex] = ablaResult->svv[j];
    eventInfo->J[particleIndex] = ablaResult->jvv[j];
    eventInfo->emissionTime[particleIndex] = -1.0;
    eventInfo->EKin[particleIndex] = ablaResult->enerj[j];
    const G4double px = ablaResult->pxlab[j];
    const G4double py = ablaResult->pylab[j];
    const G4double pz = ablaResult->pzlab[j];
    const G4double plab = std::sqrt(px * px + py * py + pz * pz);
    eventInfo->px[particleIndex] = px;
    eventInfo->py[particleIndex] = py;
    eventInfo->pz[particleIndex] = pz;
    G4double pznorm = 0.;
    if (plab > 0.)
      pznorm = pz / plab;
    eventInfo->theta[particleIndex] =
        G4INCL::Math::toDegrees(G4INCL::Math::arcCos(pznorm));
    eventInfo->phi[particleIndex] = G4INCL::Math::toDegrees(std::atan2(py, px));
    eventInfo->origin[particleIndex] =
        i * 100 + ablaResult->kfis;      // Origin: De-excitation
  
    eventInfo->ParticleBias[particleIndex] = G4INCL::Particle::getTotalBias();
    if (eventInfo->origin[particleIndex] == 1 ||
        eventInfo->origin[particleIndex] == 101) {
      eventInfo->fission = true;
      eventInfo->EStarFis = ablaResult->estfis;
      eventInfo->fissmode = ablaResult->fissmode;
      eventInfo->ASad = ablaResult->iafis;
      eventInfo->ZSad = ablaResult->izfis;
      eventInfo->ASci.assign(ablaResult->iasci.begin(), ablaResult->iasci.end());
      eventInfo->ZSci.assign(ablaResult->izsci.begin(), ablaResult->izsci.end()); 
      eventInfo->history.push_back("f");
    } else {
      eventInfo->EStarFis = std::nan("1");
      eventInfo->history.push_back("e");
    }
    //
    if (ablaResult->avv[j] <= 1 && ablaResult->svv[j] == 0) {
      G4INCL::ParticleType ptype;
      if (ablaResult->avv[j] == 1 && ablaResult->zvv[j] == 0)
        ptype = G4INCL::Neutron;
      else if (ablaResult->avv[j] == 1 && ablaResult->zvv[j] == 1)
        ptype = G4INCL::Proton;
      else
        ptype = G4INCL::Photon;
      G4INCL::ParticleSpecies pt(ptype);
      eventInfo->PDGCode[particleIndex] = pt.ParticleSpecies::getPDGCode();
    } else if (ablaResult->avv[j] == 1 && ablaResult->svv[j] == -1) {
      G4INCL::ParticleType ptype;
      ptype = G4INCL::Lambda;
      G4INCL::ParticleSpecies pt(ptype);
      eventInfo->PDGCode[particleIndex] = pt.ParticleSpecies::getPDGCode();
    } else {
      G4INCL::ParticleSpecies pt(ablaResult->avv[j], ablaResult->zvv[j],
                                 ablaResult->svv[j]);
      eventInfo->PDGCode[particleIndex] = pt.ParticleSpecies::getPDGCode();
    }
    particleIndex++;
  }
  eventInfo->nParticles = particleIndex;
}
