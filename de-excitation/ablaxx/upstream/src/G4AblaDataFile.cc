/******************************************************************************
 *             ABLA++ de-excitation model Copyright (C) 2018-2025             *
 *           J.L. Rodriguez-Sánchez, J.-C. David, and A. Kelic-Heil           *
 *                                                                            *
 * This software is distributed under the terms of the GNU General Public     *
 * License (GPL) version 3, which can be found in the LICENSE file.           *
 *                                                                            *
 * This software is provided "as is", without warranty of any kind, express   *
 * or implied, including but not limited to the warranties of merchantability *
 * and fitness for a particular purpose. See the GNU General Public License   *
 * for more details.                                                          *
 *                                                                            *
 * You should have received a copy of the GNU General Public License along    *
 * with this software. If not, see <http://www.gnu.org/licenses/>.            *
 ******************************************************************************/

#include "G4AblaDataFile.hh"
#include "G4INCLGeant4Compat.hh"

#include "G4AblaDataDefs.hh"

#include <cmath>
#include <cstdlib>
#include <fstream>
#include <iostream>

G4AblaDataFile::G4AblaDataFile(G4INCL::Config* config)
    : G4AblaVirtualData(config)
{
    theConfig = config;
    verboseLevel = 0;
}

/**
 * Read all data from files.
 */
bool G4AblaDataFile::readData()
{
    G4String dataPath(theConfig->getABLAXXDataFilePath().c_str());
    G4String flAlphaFile(dataPath + "/flalpha.dat");
    G4String frldmFile(dataPath + "/frldm.dat");
    G4String mmfrldmFile(dataPath + "/mmfrldm.dat");
    G4String vgsldFile(dataPath + "/vgsld.dat");
    G4String rmsFile(dataPath + "/rms.dat");
    G4String defoFile(dataPath + "/defo.dat");
    G4String massFile(dataPath + "/mass2020.dat");

    if (verboseLevel > 1)
    {
        std::cout << "Data path   = " << dataPath << std::endl;
        std::cout << "FlAlphaFile = " << flAlphaFile << std::endl;
        std::cout << "FrldmFile   = " << frldmFile << std::endl;
        std::cout << "mmFrldmFile   = " << mmfrldmFile << std::endl;
        std::cout << "VgsldFile   = " << vgsldFile << std::endl;
        std::cout << "massFile   = " << massFile << std::endl;
    }

    std::ifstream flalphain(flAlphaFile.c_str());
    std::ifstream frldmin(frldmFile.c_str());
    std::ifstream mmfrldmin(mmfrldmFile.c_str());
    std::ifstream vgsldin(vgsldFile.c_str());
    std::ifstream rmsin(rmsFile.c_str());
    std::ifstream defoin(defoFile.c_str());
    std::ifstream massin(massFile.c_str());

    if (!massin.is_open())
    {
        massFile = dataPath + "/mass2016.dat";
        massin.close();
        massin.open(massFile.c_str());
        std::cerr << "Mass evaluation file mass2020.dat not found, current file: " << massFile.c_str() << std::endl;

        if (!massin.is_open())
        {
            massFile = dataPath + "/mass2003.dat";
            massin.close();
            massin.open(massFile.c_str());
            std::cerr << "Mass evaluation file mass2016.dat not found, current file: " << massFile.c_str() << std::endl;
        }
    }

    std::filebuf* buf1 = flalphain.rdbuf();
    std::filebuf* buf2 = frldmin.rdbuf();
    std::filebuf* buf3 = vgsldin.rdbuf();
    std::filebuf* buf4 = rmsin.rdbuf();
    std::filebuf* buf5 = defoin.rdbuf();
    std::filebuf* buf6 = massin.rdbuf();
    std::filebuf* buf7 = mmfrldmin.rdbuf();
    if (!((buf1->is_open()) && (buf2->is_open()) && (buf3->is_open()) && (buf4->is_open()) && (buf5->is_open()) &&
          (buf6->is_open()) && (buf7->is_open())))
    {
        std::cerr << "Error opening files." << std::endl;
    }

    G4double fflalpha, ffrldm, fvgsld, frms;
    int fj, fk, a2, a3, a4;
    G4double fbeta2, fbeta4;
    G4double a7;
    const G4int rows = 99;
    const G4int cols = 154;
    const G4int rowsbeta = 137;
    const G4int colsbeta = 251;

    for (int i = 0; i < zcols; i++)
    {
        for (int j = 0; j < nrows; j++)
        {
            setAlpha(j, i, 0.0);
            setEcnz(j, i, 0.0);
            setVgsld(j, i, 0.0);
            setRms(j, i, 0.0);
        }
    }

    for (int i = 0; i < rows; i++)
    {
        for (int j = 0; j < cols; j++)
        {
            flalphain >> fflalpha;
            frldmin >> ffrldm;
            vgsldin >> fvgsld;
            rmsin >> frms;
            setAlpha(j, i, fflalpha);
            setEcnz(j, i, ffrldm);
            setVgsld(j, i, fvgsld);
            setRms(j, i, frms);
        }
    }

    for (int i = 0; i < rowsbeta; i++)
    {
        for (int j = 0; j < colsbeta; j++)
        {
            setBeta2(j, i, 0.0);
            setBeta4(j, i, 0.0);
        }
    }

    defoin >> fj >> fk >> fbeta2 >> fbeta4;
    while (!defoin.eof())
    {
        setBeta2(fk, fj, fbeta2);
        setBeta4(fk, fj, fbeta4);
        defoin >> fj >> fk >> fbeta2 >> fbeta4;
    }

    for (int i = 0; i < zcols; i++)
    {
        for (int j = 0; j < nrows; j++)
        {
            setMexp(j, i, 0.0);
            setMexpID(j, i, 0);
        }
    }
    massin >> a2 >> a3 >> a4 >> a7;
    while (!massin.eof())
    {
        //
        if (a3 < lpcols)
        {
            setMexpID(a2, a3, 1);
        }
        setMexp(a2, a3, 938.7829835 * a3 + 939.5653301 * a2 - 1. * a4 * a7 / 1000.);
        massin >> a2 >> a3 >> a4 >> a7;
    }

    for (int i = 0; i < zcols; i++)
    {
        for (int j = 0; j < nrows; j++)
        {
            setSnexp(j, i, 0.0);
            setSpexp(j, i, 0.0);
        }
    }

    for (int i = 1; i < zcols; i++)
    {
        for (int j = 1; j < nrows; j++)
            if (getMexp(j, i) > 0. && getMexp(j - 1, i) > 0. && getMexp(j, i - 1) > 0.)
            {
                setSnexp(j, i, getMexp(j - 1, i) - getMexp(j, i) + 939.5653301);
                setSpexp(j, i, getMexp(j, i - 1) - getMexp(j, i) + 938.7829835);
            }
    }

    // Macroscopic-microscopic finite-range liquid-drop model inputs
    mmfrldmin >> a2 >> a3 >> a4 >> a7;
    while (!mmfrldmin.eof())
    {
        if (a2 < zcols && a3 < nrows)
            setmmFb(a3, a2, a7);
        mmfrldmin >> a2 >> a3 >> a4 >> a7;
    }

    flalphain.close();
    frldmin.close();
    mmfrldmin.close();
    vgsldin.close();
    rmsin.close();
    defoin.close();
    massin.close();

    return true;
}
