#ifdef ABLAXX_IN_GEANT4_MODE

#include "G4AblaInterface.hh"
#include "G4DynamicParticle.hh"
#include "G4IonTable.hh"
#include "G4ParticleDefinition.hh"
#include "G4PhysicalConstants.hh"
#include "G4ReactionProduct.hh"
#include "G4ReactionProductVector.hh"
#include "G4SystemOfUnits.hh"
#include <cmath>
#include <iostream>

G4AblaInterface::G4AblaInterface()
    : G4VPreCompoundModel(NULL, "ABLA")
    , ablaResult(new G4AblaOutput)
    , theABLAModel(new G4Abla(ablaResult))
    , eventNumber(0)
{
    theABLAModel->initEvapora();
    const int Zt = theConfig->getTargetZ();
    int At;
    if (theConfig->isNaturalTarget())
    {
        At = G4INCL::ParticleTable::getNaturalIsotopicDistribution(Zt).getIsotopes().back().theA;
    }
    else
    {
        At = theConfig->getTargetA();
    }
    theABLAModel->SetParameters(At, Zt);
}

G4AblaInterface::~G4AblaInterface()
{
    delete ablaResult;
    delete theABLAModel;
}

G4ReactionProductVector* G4AblaInterface::DeExcite(G4Fragment& aFragment)
{
    ablaResult->clear();

    const G4int ARem = aFragment.GetA_asInt();
    const G4int ZRem = aFragment.GetZ_asInt();
    const G4double eStarRem = aFragment.GetExcitationEnergy() / MeV;
    const G4double jRem = aFragment.GetAngularMomentum().mag() / hbar_Planck;
    const G4LorentzVector& pRem = aFragment.GetMomentum();
    const G4double pxRem = pRem.x() / MeV;
    const G4double pyRem = pRem.y() / MeV;
    const G4double pzRem = pRem.z() / MeV;

    eventNumber++;

    theABLAModel->DeexcitationAblaxx(ARem, ZRem, eStarRem, jRem, pxRem, pyRem, pzRem, eventNumber);

    G4ReactionProductVector* result = new G4ReactionProductVector;

    for (int j = 0; j < ablaResult->ntrack; ++j)
    { // Copy ABLA result to the EventInfo
        G4ReactionProduct* product = toG4Particle(ablaResult->avv[j],
                                                  ablaResult->zvv[j],
                                                  ablaResult->enerj[j],
                                                  ablaResult->plab[j] * std::sin(ablaResult->tetlab[j] * pi / 180.0) *
                                                      std::cos(ablaResult->philab[j] * pi / 180.0),
                                                  ablaResult->plab[j] * std::sin(ablaResult->tetlab[j] * pi / 180.0) *
                                                      std::sin(ablaResult->philab[j] * pi / 180.0),
                                                  ablaResult->plab[j] * std::cos(ablaResult->tetlab[j] * pi / 180.0));
        if (product)
            result->push_back(product);
    }
    return result;
}

G4ParticleDefinition* G4AblaInterface::toG4ParticleDefinition(G4int A, G4int Z) const
{
    if (A == 1 && Z == 1)
        return G4Proton::Proton();
    else if (A == 1 && Z == 0)
        return G4Neutron::Neutron();
    else if (A == -1 && Z == 1)
        return G4PionPlus::PionPlus();
    else if (A == -1 && Z == -1)
        return G4PionMinus::PionMinus();
    else if (A == -1 && Z == 0)
        return G4PionZero::PionZero();
    else if (A == 0 && Z == 0)
        return G4Gamma::Gamma();
    else if (A == 2 && Z == 1)
        return G4Deuteron::Deuteron();
    else if (A == 3 && Z == 1)
        return G4Triton::Triton();
    else if (A == 3 && Z == 2)
        return G4He3::He3();
    else if (A == 4 && Z == 2)
        return G4Alpha::Alpha();
    else if (A > 0 && Z > 0 && A >= Z)
    { // Returns ground state ion definition
        return G4IonTable::GetIonTable()->GetIon(Z, A, 0);
    }
    else
    { // Error, unrecognized particle
        G4cout << "Can't convert particle with A=" << A << ", Z=" << Z << " to G4ParticleDefinition, trouble ahead"
               << G4endl;
        return 0;
    }
}

G4ReactionProduct* G4AblaInterface::toG4Particle(G4int A, G4int Z, G4double kinE, G4double px, G4double py, G4double pz)
    const
{
    G4ParticleDefinition* def = toG4ParticleDefinition(A, Z);
    if (def == 0)
    { // Check if we have a valid particle definition
        return 0;
    }
    const double energy = kinE * MeV;
    const G4ThreeVector momentum(px, py, pz);
    const G4ThreeVector momentumDirection = momentum.unit();
    G4DynamicParticle p(def, momentumDirection, energy);
    G4ReactionProduct* r = new G4ReactionProduct(def);
    (*r) = p;
    return r;
}

void G4AblaInterface::ModelDescription(std::ostream& outFile) const
{
    outFile << "ABLA++ does not provide an implementation of the ApplyYourself "
               "method!\n\n";
}

void G4AblaInterface::DeExciteModelDescription(std::ostream& outFile) const
{
    outFile << "ABLA++ is a statistical model for nuclear de-excitation. It "
               "simulates evaporation of neutrons, protons and alpha particles,\n"
            << "as well as fission where applicable. The code included \n"
            << "in Geant4 is a C++ translation of the original Fortran code.\n"
            << "More details about the physics are available in the Geant4 \n"
            << "Physics Reference Manual and in the reference articles.\n\n"
            << "References:\n"
            << "A. Kelic, M. V. Ricciardi, and K. H. Schmidt, in Proceedings of "
               "Joint ICTP-IAEA Advanced Workshop on Model Codes for Spallation "
               "Reactions, ICTP Trieste, Italy, 4–8 February 2008, edited by D. "
               "Filges, S. Leray, Y. Yariv, A. Mengoni, A. Stanculescu, and G. "
               "Mank (IAEA INDC(NDS)-530, Vienna, 2008), pp. 181–221.\n"
            << "J. L. Rodriguez-Sanchez, J. Cugnon, J.-C. David, J. Hirtz, "
               "A. Kelic-Heil and S. Leray, Phys. Rev. C 105, 014623 (2022).\n";
    << "J. L. Rodriguez-Sanchez, J.-C. David, J. Hirtz, J. Cugnon, and "
       "S. Leray, Phys. Rev. C 98, 021602(R) (2018).\n\n";
}

#endif // ABLAXX_IN_GEANT4_MODE
