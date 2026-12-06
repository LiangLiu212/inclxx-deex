//
// ********************************************************************
// * License and Disclaimer                                           *
// *                                                                  *
// * The  Geant4 software  is  copyright of the Copyright Holders  of *
// * the Geant4 Collaboration.  It is provided  under  the terms  and *
// * conditions of the Geant4 Software License,  included in the file *
// * LICENSE and available at  http://cern.ch/geant4/license .  These *
// * include a list of copyright holders.                             *
// *                                                                  *
// * Neither the authors of this software system, nor their employing *
// * institutes,nor the agencies providing financial support for this *
// * work  make  any representation or  warranty, express or implied, *
// * regarding  this  software system or assume any liability for its *
// * use.  Please see the license in the file  LICENSE  and URL above *
// * for the full disclaimer and the limitation of liability.         *
// *                                                                  *
// * This  code  implementation is the result of  the  scientific and *
// * technical work of the GEANT4 collaboration.                      *
// * By using,  copying,  modifying or  distributing the software (or *
// * any work based  on the software)  you  agree  to acknowledge its *
// * use  in  resulting  scientific  publications,  and indicate your *
// * acceptance of all terms of the Geant4 Software license.          *
// ********************************************************************
//
// $Id: G4INCLStableFermiFragment.cc 67983 2013-03-13 10:42:03Z gcosmo $
//
// Hadronic Process: Nuclear De-excitations
// by V. Lara (Nov 1998)
//
// Modifications:
// 01.04.2011 General cleanup by V.Ivanchenko

#include "G4INCLStableFermiFragment.hh"
#include "G4INCLParticleTable.hh"

G4INCLStableFermiFragment::G4INCLStableFermiFragment(int anA, int aZ, int Pol, double ExE)
  : G4INCLVFermiFragment(anA,aZ,Pol,ExE) 
{
  if(ExE>1e-10) {
    decayMasses.push_back(G4INCL::ParticleTable::getTableMass(anA, aZ, 0));
    decayMasses.push_back(0.);
  }
}

G4INCLStableFermiFragment::~G4INCLStableFermiFragment()
{}

G4INCL::ParticleVector * 
G4INCLStableFermiFragment::GetFragment(const G4INCL::LorentzVector & aMomentum) const
{
  G4INCL::ParticleVector * theResult = new G4INCL::ParticleVector;

  if(decayMasses.empty()) {
    G4INCL::Cluster * const aCluster = new G4INCL::Cluster(Z, A, 0, false);
    aCluster->setRealMass();
    aCluster->setEnergy(aMomentum.e());
    aCluster->setMomentum(aMomentum.momentum());
    theResult->push_back(aCluster);
  } else {
    std::vector<G4INCL::LorentzVector*> * P = thePhaseSpace.Decay(aMomentum.m(), decayMasses);
    G4INCL::ThreeVector Beta = aMomentum.boostVector();
    assert(P->size()==2);

    G4INCL::LorentzVector* v = (*P)[0];
    v->boost(Beta);
    G4INCL::Cluster * const aCluster = new G4INCL::Cluster(Z, A, 0, false);
    aCluster->setRealMass();
    aCluster->setEnergy(v->e());
    aCluster->setMomentum(v->momentum());
    theResult->push_back(aCluster);
    delete v;

    v = (*P)[1];
    v->boost(Beta);
    G4INCL::Cluster * const aGamma = new G4INCL::Cluster(0, 0, 0, false);
    aGamma->setMass(0.0);
    aGamma->setEnergy(v->e());
    aGamma->setMomentum(v->momentum());
    theResult->push_back(aGamma);
    delete v;

    delete P;
  }

  return theResult;
}
