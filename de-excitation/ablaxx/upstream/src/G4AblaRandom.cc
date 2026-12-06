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

#include "G4AblaRandom.hh"

#ifdef ABLAXX_IN_GEANT4_MODE
#include "Randomize.hh"
#include "globals.hh"
#else
#include "G4INCLRandom.hh"
#endif // ABLAXX_IN_GEANT4_MODE

namespace G4AblaRandom
{

    double flat()
    {
#ifdef ABLAXX_IN_GEANT4_MODE
        return G4UniformRand();
#else
        return G4INCL::Random::shoot();
#endif
    }

    double gaus(double s)
    {
#ifdef ABLAXX_IN_GEANT4_MODE
        // generate a Gaussian random number with standard deviation sigma
        // uses the flat() and flat0() methods
        static G4ThreadLocal bool generated = false;
        static G4ThreadLocal double u, v;

        if (!generated)
        {
            u = shoot0();
            v = Math::twoPi * shoot();
            generated = true;
            return s * std::sqrt(-2 * std::log(u)) * std::cos(v);
        }
        else
        {
            generated = false;
            return s * std::sqrt(-2 * std::log(u)) * std::sin(v);
        }
#else
        return G4INCL::Random::gauss(s);
#endif
    }

} // namespace G4AblaRandom
