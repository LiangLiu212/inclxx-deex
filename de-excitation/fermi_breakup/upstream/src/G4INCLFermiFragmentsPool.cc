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
// $Id: G4INCLVFermiBreakUp.cc,v 1.5 2006-06-29 20:13:13 gunter Exp $
//
// Hadronic Process: Nuclear De-excitations
// by V. Lara
//
// Modifications:
// J.M.Quesada,  July 2009, bug fixed in excitation energies: 
// ALL of them are in MeV instead of keV (as they were expressed previously)
// source:  http://www.nndc.bnl.gov/chart
// Unknown excitation energies in He5  and Li5 have been suppressed
// Long lived levels (half-lives of the order ps-fs have been included)   
//
// J. M. Quesada,  April 2010: excitation energies according to tabulated values 
// in PhotonEvaporatoion2.0. Fake photons eliminated. 
//
// 01.04.2011 General cleanup by V.Ivanchenko - more clean usage of static
//
// 04.05.2011 J. M. Quesada: added detailed printout for testing

#include "G4INCLFermiFragmentsPool.hh"
#include "G4INCLStableFermiFragment.hh"
#include "G4INCLB9FermiFragment.hh"
#include "G4INCLBe8FermiFragment.hh"
#include "G4INCLHe5FermiFragment.hh"
#include "G4INCLLi5FermiFragment.hh"

G4ThreadLocal G4INCLFermiFragmentsPool* G4INCLFermiFragmentsPool::theInstance = 0;
 
G4INCLFermiFragmentsPool* G4INCLFermiFragmentsPool::Instance()
{
  if(0 == theInstance) {
    static G4ThreadLocal G4INCLFermiFragmentsPool *pool_G4MT_TLS_ = 0 ; if (!pool_G4MT_TLS_) pool_G4MT_TLS_ = new  G4INCLFermiFragmentsPool  ;  G4INCLFermiFragmentsPool &pool = *pool_G4MT_TLS_;
    theInstance = &pool;
  }
  return theInstance;
}

G4INCLFermiFragmentsPool::G4INCLFermiFragmentsPool()
{
  maxZ = 9;
  maxA = 17;
  verbose = 0;
  Initialise();
}

G4INCLFermiFragmentsPool::~G4INCLFermiFragmentsPool()
{
  for(size_t i=0; i<17; ++i) {
    size_t nn = list1[i].size();
    if(0 < nn) { for(size_t j=0; j<nn; ++j) { delete (list1[i])[j]; }}
    nn = list2[i].size();
    if(0 < nn) { for(size_t j=0; j<nn; ++j) { delete (list2[i])[j]; }}
    nn = list3[i].size();
    if(0 < nn) { for(size_t j=0; j<nn; ++j) { delete (list3[i])[j]; }}
    nn = list4[i].size();
    if(0 < nn) { for(size_t j=0; j<nn; ++j) { delete (list4[i])[j]; }}
  }
  size_t nn = listextra.size();
  if(0 < nn) { for(size_t j=0; j<nn; ++j) { delete listextra[j]; }}
  nn = fragment_pool.size();
  if(0 < nn) { for(size_t j=0; j<nn; ++j) { delete fragment_pool[j]; }}
}

void G4INCLFermiFragmentsPool::Initialise()
{
  // JMQ 30/06/09 unknown levels have been supressed
  // JMQ 01/07/09 corrected excitation energies for 64-66, according to 
  // http://www.nndc.bnl.gov/chart
  // JMQ 19/04/10 new level, fragment numbering shifted accordingly from here onwards
  //                                                 A  Z  Pol  ExcitE
  fragment_pool.push_back(new G4INCLStableFermiFragment(  1, 0,  2,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  1, 1,  2,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  2, 1,  3,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  3, 1,  2,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  3, 2,  2,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  4, 2,  1,  0.00 )); 
  fragment_pool.push_back(new G4INCLHe5FermiFragment   (  5, 2,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLLi5FermiFragment   (  5, 3,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  6, 2,  1,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  6, 3,  3,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  6, 3,  1,  3.562880 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  7, 3,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  7, 3,  2,  0.4776120 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  7, 4,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  7, 4,  2,  0.4290800 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  8, 3,  5,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  8, 3,  3,  0.9808000 )); 
  fragment_pool.push_back(new G4INCLBe8FermiFragment   (  8, 4,  1,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment(  9, 4,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLB9FermiFragment    (  9, 5,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 4,  1,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 4,  5,  3.368030 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 4,  8,  5.958390 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 4,  1,  6.179300 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 4,  5,  6.263300 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 5,  7,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 5,  3,  0.7183500 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 5,  1,  1.740150 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 5,  3,  2.154300 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 5,  5,  3.587100 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 6,  3,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 10, 6,  5,  3.353600 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5,  2,  2.124693 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5,  6,  4.444890 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5,  4,  5.020310 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5, 8,  6.742900 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5, 2,  6.791800 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5,  6,  7.285510 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5,  4,  7.977840 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 5,  6,  8.560300 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  4,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  2,  2.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  6,  4.318800 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  4,  4.804200 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  2,  6.339200 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  8,  6.478200 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  6,  6.904800 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  4,  7.499700 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  4,  8.104500 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 11, 6,  6,  8.420000 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 12, 5,  3,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 12, 5,  5,  0.9531400 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 12, 5,  5,  1.673650 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 12, 5,  3,  2.620800 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 12, 6,  1,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 12, 6,  5,  4.438910 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 13, 6,  2,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 13, 6,  2,  3.089443 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 13, 6,  4,  3.684507 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 13, 6,  6,  3.853807 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 13, 7,  2,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 6,  1,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 6,  3,  6.093800 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 6,  1,  6.589400 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 6,  7,  6.728200 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 6,  1,  6.902600 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 6,  5,  7.012000 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 6,  5,  7.341000 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  3,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  1,  2.312798 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  3,  3.948100 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  1,  4.915100 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  5,  5.105890 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  3,  5.691440 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  7,  5.834250 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  3,  6.203500 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  7,  6.446170 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 14, 7,  5,  7.029120 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  2,  0.00 )); 
  // JMQ 010709 two very close levels instead of only one, with their own spins
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  6,  5.270155 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  2,  5.298822 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  4,  6.323780 )); 
  //JMQ 010709 new level and corrected energy and spins
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  6,  7.155050 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  4,  7.300830 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  8,  7.567100 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  2,  8.312620 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  4,  8.571400 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  2,  9.049710 )); 
  //JMQ 010709 new levels for N15
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  4,  9.151900 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  6,  9.154900 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  2,  9.222100 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  6,  9.760000 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  8,  9.829000 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  4,  9.925000 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 7,  4, 10.06600 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 8,  2,  0.00 )); 
  //JMQ 010709 new level and spins
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 8,  2,  5.183000 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 8,  6,  5.240900 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 8,  4,  6.176300 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 8,  4,  6.793100 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 8,  6,  6.859400 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 15, 8,  8,  7.275900 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 7,  5,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 7,  1,  0.1204200 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 7,  7,  0.2982200 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 7,  3,  0.3972700 )); 
  //JMQ 010709   some energies and spins have been changed 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 8,  1,  0.00 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 8,  1,  6.049400 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 8,  7,  6.129890 )); 
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 8,  5,  6.917100 )); 
  //JMQ 180510 fixed fragment 111
  fragment_pool.push_back(new G4INCLStableFermiFragment( 16, 8,  3,  7.116850 )); 

  int nfrag = fragment_pool.size();

  // list of fragments ordered by A
  for(int i=0; i<nfrag; ++i) {
    std::vector<const G4INCLVFermiFragment*> newvec;
    newvec.push_back(fragment_pool[i]);
    G4INCLFermiConfiguration* conf = new G4INCLFermiConfiguration(newvec);
    int A = fragment_pool[i]->GetA();
    list1[A].push_back(conf);
  }
  if(verbose > 0) { 
    std::cout << "### G4INCLFermiFragmentPool: " << nfrag 
	   << " fragments" << std::endl;
    for(int A=1; A<maxA; ++A) {
      std::cout << "  A= " << A << " : Z= ";
      for(size_t j=0; j<list1[A].size(); ++j) { 
	std::cout << (list1[A])[j]->GetZ() << "  "; 
      }
      std::cout << std::endl;
    }
  }

  // list of fragment pairs ordered by A
  int counter = 0;
  int tot = 0;
  for(int i=0; i<nfrag; ++i) {
    int Z1 = fragment_pool[i]->GetZ();
    int A1 = fragment_pool[i]->GetA();
    for(int j=0; j<nfrag; ++j) {
      int Z2 = fragment_pool[j]->GetZ();
      int A2 = fragment_pool[j]->GetA();
      int Z = Z1 + Z2;
      int A = A1 + A2;
      if(Z < maxZ && A < maxA) {
        if(IsAvailable(Z, A)){
	  std::vector<const G4INCLVFermiFragment*> newvec;
          newvec.push_back(fragment_pool[i]);
          newvec.push_back(fragment_pool[j]);
	  if(!IsExist(Z, A, newvec)) { 
	    G4INCLFermiConfiguration* conf = new G4INCLFermiConfiguration(newvec);
	    list2[A].push_back(conf); 
            ++counter;
	  }
	}
      }
    }
  }
  if(verbose > 0) { 
    std::cout << std::endl;
    std::cout << "### Pairs of fragments: " << counter << std::endl;
    for(int A=2; A<maxA; ++A) {
      std::cout << "  A= " << A<<std::endl; 
      for(size_t j=0; j<list2[A].size(); ++j) {
	std::vector<const G4INCLVFermiFragment*> vector = (list2[A])[j]->GetFragmentList(); 
	int a1=vector[0]->GetA();
	int z1=vector[0]->GetZ();
	int a2=vector[1]->GetA();
	int z2=vector[1]->GetZ();
 	std::cout << "("<<a1<<","<<z1<<")("<<a2<<","<<z2<<") % "; 
      }
      std::cout<<std::endl;
      std::cout<<"---------------------------------------------------------------------------------"
	    << std::endl;
    }
  }

  // list of fragment triples ordered by A
  tot += counter;
  counter = 0;
  for(int A1=2; A1<maxA; ++A1) {
    size_t nz = list2[A1].size();
    for(size_t idx=0; idx<nz; ++idx) {
      G4INCLFermiConfiguration* conf2 = (list2[A1])[idx];
      int Z1 = conf2->GetZ();
      std::vector<const G4INCLVFermiFragment*> vec2 = conf2->GetFragmentList(); 
      //int a1 = vec2[0]->GetA();
      // int z1 = vec2[0]->GetZ();
      //int a2 = vec2[1]->GetA();
      //int z2 = vec2[1]->GetZ();
      for(int j=0; j<nfrag; ++j) {
	int Z2 = fragment_pool[j]->GetZ();
	int A2 = fragment_pool[j]->GetA();
	int Z = Z1 + Z2;
	int A = A1 + A2;
	if(Z < maxZ && A < maxA) {
	  //if(IsAvailable(Z, A) && IsAvailable(z1+Z2, a1+A2)
	  //   && IsAvailable(z2+Z2, a2+A2)) {
	  std::vector<const G4INCLVFermiFragment*>  newvec;
	  newvec.push_back(vec2[0]);
	  newvec.push_back(vec2[1]);
	  newvec.push_back(fragment_pool[j]);
	  if(!IsExist(Z, A, newvec)) { 
	    G4INCLFermiConfiguration* conf3 = new G4INCLFermiConfiguration(newvec);
	    list3[A].push_back(conf3);
	    ++counter;
	    //}
	  }
	}
      }
    }
  }
  if(verbose > 0) { 
    std::cout << std::endl;
    std::cout << "### Triples of fragments: " << counter << std::endl;
    for(int A=3; A<maxA; ++A) {
      std::cout << "  A= " << A<<std::endl;
      for(size_t j=0; j<list3[A].size(); ++j) { 
	std::vector<const G4INCLVFermiFragment*> vector = (list3[A])[j]->GetFragmentList(); 
	int a1=vector[0]->GetA();
	int z1=vector[0]->GetZ();
	int a2=vector[1]->GetA();
	int z2=vector[1]->GetZ();
	int a3=vector[2]->GetA();
	int z3=vector[2]->GetZ();
 	std::cout << "("<<a1<<","<<z1<<")("<<a2<<","<<z2<<")("<<a3<<","<<z3<<") % "; 
      }
      std::cout<<std::endl;
      std::cout<<"---------------------------------------------------------------------------------"
	    << std::endl;
    }
  }

  // list of fragment quartets (3 + 1) ordered by A
  tot += counter;
  counter = 0;
  for(int A1=3; A1<maxA; ++A1) {
    size_t nz = list3[A1].size();
    for(size_t idx=0; idx<nz; ++idx) {
      G4INCLFermiConfiguration* conf3 = (list3[A1])[idx];
      int Z1 = conf3->GetZ();
      std::vector<const G4INCLVFermiFragment*> vec3 = conf3->GetFragmentList(); 
      //int a1 = vec3[0]->GetA();
      //int z1 = vec3[0]->GetZ();
      //int a2 = vec3[1]->GetA();
      //int z2 = vec3[1]->GetZ();
      //int a3 = vec3[2]->GetA();
      //int z3 = vec3[2]->GetZ();
      for(int j=0; j<nfrag; ++j) {
	int Z2 = fragment_pool[j]->GetZ();
	int A2 = fragment_pool[j]->GetA();
	int Z = Z1 + Z2;
	int A = A1 + A2;
	if(Z < maxZ && A < maxA) {
	  //if(IsAvailable(Z, A) && IsAvailable(z1+Z2, a1+A2)
	  //   && IsAvailable(z2+Z2, a2+A2) && IsAvailable(z3+Z2, a3+A2)) {
	  std::vector<const G4INCLVFermiFragment*>  newvec;
	  newvec.push_back(vec3[0]);
	  newvec.push_back(vec3[1]);
	  newvec.push_back(vec3[2]);
	  newvec.push_back(fragment_pool[j]);
	  if(!IsExist(Z, A, newvec)) { 
	    G4INCLFermiConfiguration* conf4 = new G4INCLFermiConfiguration(newvec);
	    list4[A].push_back(conf4);
	    ++counter;
	  }
	  //}
	}
      }
    }
  }
  // list of fragment quartets (2 + 2) ordered by A
  for(int A1=2; A1<maxA; ++A1) {
    size_t nz1 = list2[A1].size();
    for(size_t id1=0; id1<nz1; ++id1) {
      G4INCLFermiConfiguration* conf1 = (list2[A1])[id1];
      int Z1 = conf1->GetZ();
      std::vector<const G4INCLVFermiFragment*> vec1 = conf1->GetFragmentList(); 
      //int a1 = vec1[0]->GetA();
      //int z1 = vec1[0]->GetZ();
      //int a2 = vec1[1]->GetA();
      //int z2 = vec1[1]->GetZ();
      for(int A2=2; A2<maxA; ++A2) {
	size_t nz2 = list2[A2].size();
	for(size_t id2=0; id2<nz2; ++id2) {
	  G4INCLFermiConfiguration* conf2 = (list2[A2])[id2];
	  int Z2 = conf2->GetZ();
	  std::vector<const G4INCLVFermiFragment*> vec2 = conf2->GetFragmentList(); 
	  //int a3 = vec2[0]->GetA();
	  //int z3 = vec2[0]->GetZ();
	  //int a4 = vec2[1]->GetA();
	  //int z4 = vec2[1]->GetZ();
	  int Z = Z1 + Z2;
	  int A = A1 + A2;
	  if(Z < maxZ && A < maxA) {
	    //if(IsAvailable(Z, A) && IsAvailable(z1+z3, a1+a3)
	    //   && IsAvailable(z1+z4, a1+a4) && IsAvailable(z2+z3, a2+a3) 
	    //   && IsAvailable(z2+z4, a2+a4) && IsAvailable(Z-z1, A-a1)
	    //   && IsAvailable(Z-z2, A-a2) && IsAvailable(Z-z3, A-a3)) {
	    std::vector<const G4INCLVFermiFragment*>  newvec;
	    newvec.push_back(vec1[0]);
	    newvec.push_back(vec1[1]);
	    newvec.push_back(vec2[0]);
	    newvec.push_back(vec2[1]);
	    if(!IsExist(Z, A, newvec)) { 
	      G4INCLFermiConfiguration* conf4 = new G4INCLFermiConfiguration(newvec);
	      list4[A].push_back(conf4);
	      ++counter;
	    }
	    //}
	  }
	}
      }
    }
  }
  if(verbose > 0) { 
    tot += counter;
    std::cout << std::endl;
    std::cout << "### Quartets of fragments: " << counter << std::endl;
    for(int A=4; A<maxA; ++A) {
      std::cout << "  A= " << A<<std::endl;
      for(size_t j=0; j<list4[A].size(); ++j) { 
	std::vector<const G4INCLVFermiFragment*> vector = (list4[A])[j]->GetFragmentList(); 
	int a1=vector[0]->GetA();
	int z1=vector[0]->GetZ();
	int a2=vector[1]->GetA();
	int z2=vector[1]->GetZ();
	int a3=vector[2]->GetA();
	int z3=vector[2]->GetZ();
	int a4=vector[3]->GetA();
	int z4=vector[3]->GetZ();

 	std::cout << "("<<a1<<","<<z1<<")("<<a2<<","<<z2<<")("<<a3<<","<<z3<<")("<<a4<<","<<z4<<") % "; 
      }
      std::cout<<std::endl;
      std::cout<<"---------------------------------------------------------------------------------"
	    << std::endl;
    }
    std::cout << "Total number: " << tot << std::endl;
  }
}

const std::vector<G4INCLFermiConfiguration*>* 
G4INCLFermiFragmentsPool::GetConfigurationList(int Z, int A, double mass)
{
  //JMQ 040511 for printing the total number of configurations for a given A
  int nconf=0;

  std::vector<G4INCLFermiConfiguration*>* v = new std::vector<G4INCLFermiConfiguration*>;
  if(Z >= maxZ || A >= maxA) { return v; }

  //std::cout << "G4INCLFermiFragmentsPool::GetConfigurationList:"
  // << " Z= " << Z << " A= " << A << " Mass(GeV)= " << mass/GeV<< std::endl;

  // look into pair list
  size_t nz = list2[A].size();
  if(0 < nz) {
    for(size_t j=0; j<nz; ++j) {
      G4INCLFermiConfiguration* conf = (list2[A])[j];
      if(Z == conf->GetZ() && mass >= conf->GetMass()) { 
	v->push_back(conf); 
 	 ++nconf;
      }
      //if(Z == conf->GetZ()) { 
      //std::cout << "Pair dM(MeV)= " << mass - conf->GetMass() << std::endl; }
    }
  }
  // look into triple list
  nz = list3[A].size();
  if(0 < nz) {
    for(size_t j=0; j<nz; ++j) {
      G4INCLFermiConfiguration* conf = (list3[A])[j];
      if(Z == conf->GetZ() && mass >= conf->GetMass()) { 
	v->push_back(conf); 
	++nconf;
      }
      //if(Z == conf->GetZ()) { 
      //std::cout << "Triple dM(MeV)= " << mass - conf->GetMass() << std::endl; }
    }
  }
  // look into quartet list
  nz = list4[A].size();
  if(0 < nz) {
    for(size_t j=0; j<nz; ++j) {
      G4INCLFermiConfiguration* conf = (list4[A])[j];
      if(Z == conf->GetZ() && mass >= conf->GetMass()) { 
	v->push_back(conf);
	++nconf; 
      }
      //if(Z == conf->GetZ()) { 
      //  std::cout << "Quartet dM(MeV)= " << mass - conf->GetMass() << std::endl; }
    }
  }
  // return if vector not empty
  if(0 < v->size()) { 
    if(verbose > 0) { 
      double ExEn= mass - G4INCL::ParticleTable::getTableMass(A,Z,0);
      std::cout<<"Total number of configurations = "<<nconf<<" for A= "
	    <<A<<"   Z= "<<Z<<"   E*= "<< ExEn<<" MeV"<<std::endl;
      size_t size_vector_conf = v->size();
      for(size_t jc=0; jc<size_vector_conf; ++jc) {     
	std::vector<const G4INCLVFermiFragment*> v_frag = (*v)[jc]->GetFragmentList();
	size_t size_vector_fragments = v_frag.size();
	std::cout<<size_vector_fragments<<"-body configuration "<<jc+1<<": ";
	for(size_t jf=0;jf<size_vector_fragments;++jf){
	  int af= v_frag[jf]->GetA();
	  int zf= v_frag[jf]->GetZ();
	  double ex=v_frag[jf]->GetExcitationEnergy();
	  std::cout<<"(a="<<af<<", z="<<zf<<", ex="<<ex<<")  ";
	}
	std::cout<<std::endl;
	std::cout<<"-----------------------------------------------------"<<std::endl;    
      }
    }
    return v; 
  }

  // search in the pool and if found then return vector with one element
  nz = list1[A].size();
  G4INCLFermiConfiguration* conf1 = 0; 
  if(0 < nz) {
    for(size_t j=0; j<nz; ++j) {
      G4INCLFermiConfiguration* conf = (list1[A])[j];
      //if(Z == conf->GetZ()) { 
      //  std::cout << "Single dM(MeV)= " << mass - conf->GetMass() << std::endl; }

      if(Z == conf->GetZ() && mass >= conf->GetMass()) {
	if(!(conf->GetFragmentList())[0]->IsStable()) {
	  ++nconf;
	  v->push_back(conf);
	  if(verbose > 0) { 
	    double ExEn= mass -G4INCL::ParticleTable::getTableMass(A,Z,0);
	    std::cout<<"Total number of configurations = "<<nconf<<" for A= "
		  <<A<<"   Z= "<<Z<<"   E*= "<< ExEn<<" MeV"<<std::endl;
	    size_t size_vector_conf=v->size();
	    for(size_t jc=0; jc<size_vector_conf; ++jc) {     
	      std::vector<const G4INCLVFermiFragment*> v_frag = (*v)[jc]->GetFragmentList();
	      size_t size_vector_fragments=v_frag.size();
	      std::cout<<"1 Fragment configuration "<<jc+1<<": ";
	      for(size_t jf=0;jf<size_vector_fragments;++jf){
		int af= v_frag[jf]->GetA();
		int zf= v_frag[jf]->GetZ();
		double ex=v_frag[jf]->GetExcitationEnergy();
		std::cout<<"(a="<<af<<", z="<<zf<<", ex="<<ex<<")  ";
	      }
	      std::cout<<std::endl;
	      std::cout<<"-----------------------------------------------------"<<std::endl;    
	    }
	  }
	  return v;
	} else {
	  conf1 = conf;
	  break;
	}
      }
    }
  }
    
  // search in the list of exotic configurations
  nz = listextra.size();
  if(0 < nz) {
    for(size_t j=0; j<nz; ++j) {
      G4INCLFermiConfiguration* conf = listextra[j];
      if(Z == conf->GetZ() && A == conf->GetA() && 
	 mass >= conf->GetMass()) { 
	++nconf;
	v->push_back(conf); 
	if(verbose > 0) { 
	  double ExEn= mass -G4INCL::ParticleTable::getTableMass(A,Z,0);
	  std::cout<<"Total number of configurations = "<<nconf<<" for A= "
		<<A<<"   Z= "<<Z<<"   E*= "<< ExEn<<" MeV"<<std::endl;
	  size_t size_vector_conf=v->size();
	  for(size_t jc=0; jc<size_vector_conf; ++jc) {     
	    std::vector<const G4INCLVFermiFragment*> v_frag = (*v)[jc]->GetFragmentList();
	    size_t size_vector_fragments=v_frag.size();
	    std::cout<<"Found exotic configuration -> configuration "<<jc+1<<": ";
	    for(size_t jf=0;jf<size_vector_fragments;++jf){
	      int af= v_frag[jf]->GetA();
	      int zf= v_frag[jf]->GetZ();
	      double ex=v_frag[jf]->GetExcitationEnergy();
	      std::cout<<"(a="<<af<<", z="<<zf<<", ex="<<ex<<")  ";
	    }
	    std::cout<<std::endl;
	    std::cout<<"-----------------------------------------------------"<<std::endl;    
	  }
	}
	return v;
      }
    }
  }
  //std::cout << "Explore dM(MeV)= " 
  //	 << mass - Z*proton_mass_c2 - (A-Z)*neutron_mass_c2 << std::endl; 

  // add new exotic configuration
  if(mass > Z*G4INCL::ParticleTable::getTableParticleMass(G4INCL::Proton) + (A-Z)*G4INCL::ParticleTable::getTableParticleMass(G4INCL::Neutron)) {
    std::vector<const G4INCLVFermiFragment*>  newvec;
    int idx = 1;
    for(int i=0; i<A; ++i) {
      if(i == Z) { idx = 0; }
      newvec.push_back(fragment_pool[idx]);
    }
    G4INCLFermiConfiguration* conf = new G4INCLFermiConfiguration(newvec);
    listextra.push_back(conf);
    v->push_back(conf);
    ++nconf;
    if(verbose > 0) { 
      std::cout<<"Total number of configurations = "<<nconf<<std::endl;
      double ExEn= mass -G4INCL::ParticleTable::getTableMass(A,Z,0);
      std::cout<<"Total number of configurations = "<<nconf<<" for A= "
	    <<A<<"   Z= "<<Z<<"   E*= "<< ExEn<<" MeV"<<std::endl;
      size_t size_vector_conf=v->size();
      for(size_t jc=0; jc<size_vector_conf; ++jc) {     
	std::vector<const G4INCLVFermiFragment*> v_frag = (*v)[jc]->GetFragmentList();
	size_t size_vector_fragments=v_frag.size();
	std::cout<<"New exotic configuration -> configuration "<<jc+1<<": ";
	for(size_t jf=0;jf<size_vector_fragments;++jf){
	  int af= v_frag[jf]->GetA();
	  int zf= v_frag[jf]->GetZ();
	  double ex=v_frag[jf]->GetExcitationEnergy();
	  std::cout<<"(a="<<af<<", z="<<zf<<", ex="<<ex<<")  ";
	}
	std::cout<<std::endl;
	std::cout<<"-----------------------------------------------------"<<std::endl;    
      }
    }
    return v;
  }

  // only photon evaporation is possible
  if(conf1) {
    v->push_back(conf1); 
    ++nconf;
    if(verbose > 0) { 
      std::cout<<"Total number of configurations = "<<nconf<<std::endl;
      double ExEn= mass -G4INCL::ParticleTable::getTableMass(A,Z,0);
      std::cout<<"Total number of configurations = "<<nconf<<" for A= "
	    <<A<<"   Z= "<<Z<<"   E*= "<< ExEn<<" MeV"<<std::endl;
      size_t size_vector_conf=v->size();
      for(size_t jc=0; jc<size_vector_conf; ++jc) {     
	std::vector<const G4INCLVFermiFragment*> v_frag = (*v)[jc]->GetFragmentList();
	size_t size_vector_fragments=v_frag.size();
	std::cout<<"Only evaporation is possible -> configuration  "<<jc+1<<": ";
	for(size_t jf=0;jf<size_vector_fragments;++jf){
	  int af= v_frag[jf]->GetA();
	  int zf= v_frag[jf]->GetZ();
	  double ex=v_frag[jf]->GetExcitationEnergy();
	  std::cout<<"(a="<<af<<", z="<<zf<<", ex="<<ex<<")  ";
	}
	std::cout<<std::endl;
	std::cout<<"-----------------------------------------------------"<<std::endl;    
      }
    }
    return v;   
  }

  //failer
  if(verbose > 0) { 
    std::cout << "G4INCLFermiFragmentsPool::GetConfigurationList: WARNING: not "
	   << "able decay fragment Z= " << Z << " A= " << A
	   << " Mass(GeV)= " << mass/1000.<< std::endl;
  }
  return v;
}

bool 
G4INCLFermiFragmentsPool::IsExist(int Z, int A, 
			      std::vector<const G4INCLVFermiFragment*>& newconf)
{
  size_t nn = newconf.size();
  double mass = 0.0;
  for(size_t i=0; i<nn; ++i) { mass +=  newconf[i]->GetTotalEnergy(); }
  // look into pair list
  if(2 == nn) {
    size_t nz = list2[A].size();
    if(0 < nz) {
      for(size_t j=0; j<nz; ++j) {
	G4INCLFermiConfiguration* conf = (list2[A])[j];
	if(Z == conf->GetZ() && A == conf->GetA() && 
	   std::fabs(mass - conf->GetMass()) < 0.001) {return true; }
      }
    }
    return false;
  }
  // look into triple list
  if(3 == nn) {
    size_t nz = list3[A].size();
    if(0 < nz) {
      for(size_t j=0; j<nz; ++j) {
	G4INCLFermiConfiguration* conf = (list3[A])[j];
	if(Z == conf->GetZ() && A == conf->GetA() && 
	   std::fabs(mass - conf->GetMass()) < 0.001) { return true; }
      }
    }
    return false;
  }
  // look into quartet list
  if(4 == nn) {
    size_t nz = list4[A].size();
    if(0 < nz) {
      for(size_t j=0; j<nz; ++j) {
	G4INCLFermiConfiguration* conf = (list4[A])[j];
	if(Z == conf->GetZ() && A == conf->GetA() && 
	   std::fabs(mass - conf->GetMass()) < 0.001) { return true; }
      }
    }
    return false;
  }
  return false;
}

const G4INCLVFermiFragment* 
G4INCLFermiFragmentsPool::GetFragment(int Z, int A)
{
  const G4INCLVFermiFragment* f = 0;
  if(Z >= maxZ || A >= maxA) { return f; }
  size_t nz = list1[A].size();
  if(0 < nz) {
    for(size_t j=0; j<nz; ++j) {
      G4INCLFermiConfiguration* conf = (list1[A])[j];
      if(Z == conf->GetZ()) { return (conf->GetFragmentList())[0]; }
    }
  }
  return f;
}
