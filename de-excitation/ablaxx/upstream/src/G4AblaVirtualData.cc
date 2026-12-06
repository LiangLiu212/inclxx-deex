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

#include "G4AblaVirtualData.hh"

G4AblaVirtualData::G4AblaVirtualData(G4INCL::Config*) {}

bool G4AblaVirtualData::setAlpha(int N, int Z, double value)
{
    alpha[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setEcnz(int N, int Z, double value)
{
    ecnz[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setVgsld(int N, int Z, double value)
{
    vgsld[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setRms(int N, int Z, double value)
{
    rms[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setMexp(int N, int Z, double value)
{
    mexp[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setMexpID(int N, int Z, int value)
{
    mexpid[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setBeta2(int N, int Z, double value)
{
    beta2[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setBeta4(int N, int Z, double value)
{
    beta4[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setSnexp(int N, int Z, double value)
{
    snexp[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setSpexp(int N, int Z, double value)
{
    spexp[N][Z] = value;
    return true;
}

bool G4AblaVirtualData::setmmFb(int N, int Z, double value)
{
    mmfb[N][Z] = value;
    return true;
}

double G4AblaVirtualData::getAlpha(int N, int Z) { return alpha[N][Z]; }

double G4AblaVirtualData::getEcnz(int N, int Z) { return ecnz[N][Z]; }

double G4AblaVirtualData::getVgsld(int N, int Z) { return vgsld[N][Z]; }

double G4AblaVirtualData::getRms(int N, int Z) { return rms[N][Z]; }

double G4AblaVirtualData::getMexp(int N, int Z) { return mexp[N][Z]; }

int G4AblaVirtualData::getMexpID(int N, int Z) { return mexpid[N][Z]; }

double G4AblaVirtualData::getBeta2(int N, int Z) { return beta2[N][Z]; }

double G4AblaVirtualData::getBeta4(int N, int Z) { return beta4[N][Z]; }

double G4AblaVirtualData::getSnexp(int N, int Z) { return snexp[N][Z]; }

double G4AblaVirtualData::getSpexp(int N, int Z) { return spexp[N][Z]; }

double G4AblaVirtualData::getmmFb(int N, int Z) { return mmfb[N][Z]; }
