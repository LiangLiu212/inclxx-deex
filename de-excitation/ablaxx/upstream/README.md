# ﻿ABLA++ / Abla++ deexcitation model                                      {#mainpage}
=========================================

## General information                                                     {#main}
===================

[TOC]

This directory contains the C++ version of the Abla++ deexcitation model, developed by the following authors:

J.L. Rodríguez-Sánchez¹, J.-C. David², and A. Kelic-Heil³

1) CITENI, Campus Industrial de Ferrol, University of Coruña,
   E-15403 Ferrol, Spain

2) CEA-Saclay, IRFU/DPhN, F-91191 Gif-sur-Yvette, France

3) GSI GmbH, D-64291 Darmstadt, Germany

The reference papers for ABLA++ are [Refs. 1, 2, 3, 4, 5 and 6](#references). Please make sure you cite them when you publish the work done using ABLA++.


## License                                                              {#license}
===================

ABLA++ is distributed under the terms of the GNU General Public Licence version 3 [GPLv3](http://www.gnu.org/licenses/).


## Running the code                                                     {#running}
================

The ABLA++ model was created to run with INCL++ and is a copy of the fortran version ABLA07. The ABLA07 code describes the deexcitation of an excited nucleus emitting gamma-rays, neutrons, light-charged particles, and intermediate-mass fragments (IMFs) according to Weisskopf's formalism. For a more realistic description of the deexcitation, the separation energies and the emission barriers for charged particles are also considered according to the atomic mass evaluation from 2003 and the Bass potential, respectively. In addition, deexcitation of heavy nuclei by fission is also included according to a dynamical picture based on the analytical solution of the Fokker-Planck equation. The coupling of INCL+ABLA07 has been  benchmarked in several works by using isotopic distributions of evaporation residues and fission fragments produced in spallation reactions on different nuclei from carbon to uranium, providing a satisfactory description of many observables. The version of ABLA07 rewritten in C++ is called ABLA++ and both models contain exactly the same physics and same input parameters.

The ABLA++ model is also an extension of ABLA07 including the emission of particles that contain strange quarks, such as the Lambda baryon. This new version also accounts for the formation of hypernuclei at the end of the deexcitation stage as well as other improvements that can be find in the [references](#references).


Per-user configuration with INCL++                                   {#inclxxrc}
----------------------------------

If you move or rename your source directory after compilation, `INCLCascade` will not be able to find the required data files any more. In this case, you
should either recompile `INCLCascade` from the new path, or you can instruct your executable about the new path by creating a simple configuration file.
When it is started, `INCLCascade` reads any options defined in the file: 

    ${HOME}/.inclxxrc

if it exists. This is a good place to define the paths to the tables for INCL++ or your de-excitation models. For this purpose, you should define an option called `<MODEL_NAME>-datafile-path` for each de-excitation code. An example `.inclxxrc` file follows:

    inclxx-datafile-path=/path_to_inclxx/inclcode/data/
    ablaxx-datafile-path=/path_to_inclxx/inclcode/data/


Useful configuration variables for INCL++                           {#config-vars}
-----------------------------------------

The CMake configuration system allows the user to customise compilation using some variables. The easiest way to set them is to use a GUI tool such as 
`cmake` (text interface) or `cmake-gui` (graphical interface); see the ["Prerequisites" section](#prerequisites) of INCL++ for information about how to
install these programs. Alternatively, you can set variables when you call CMake, as follows:

    $ cmake -DVARIABLE_NAME=<VARIABLE_VALUE> ..

Possible values for ABLA++ are `ON` and `OFF` using the flag:

*   `INCL_DEEXCITATION_ABLAXX`

Make sure you recompile your code (by running `make`) if you modify any of the compilation options.


Defining a run                                                           {#run}
--------------

Options defining a run (such as projectile type and energy, target type, number of shots, etc.) are better defined in an input file or on the command line. For
example, the following input file starts a 100k-event INCL++/ABLA++ calculation for 1-GeV proton + Pb208:

    projectile = p
    target = Pb208
    energy = 1000
    number-shots = 100000
    de-excitation = ablaxx

Assuming you saved the file above as `input.in`, you can start the calculation by running:

    $ ./INCLCascade /path/to/input.in

The same calculation can also be started with the following command line:

    $ ./INCLCascade -pp -tPb208 -E1000 -N100000 -dablaxx

Both commands will produce a log file and a ROOT file (if ROOT was enabled at compilation time). The log file contains all available options, along with the
values that were taken for that run. Note that you can re-use snippets of the log file as an input file.


Questions, bug reports and contact information                     {#questions}
==============================================

If you have any problems with the code, please check that you went through all the steps described in the ["Compiling the code"](#compiling) and ["Running the
code"](#running) of INCL++. If you still have problems, or if you have any questions or bug reports, please contact to: **j.l.rodriguez.sanchez@udc.es**


References                                                        {#references}
==========

1. A. Kelic, M. V. Ricciardi, and K. H. Schmidt, in Proceedings of Joint ICTP-IAEA Advanced Workshop on Model Codes for Spallation Reactions, ICTP Trieste, Italy, 4–8 February 2008, edited by D. Filges, S. Leray, Y. Yariv, A. Mengoni, A. Stanculescu, and G. Mank (IAEA INDC(NDS)-530, Vienna, 2008), pp. 181–221.

2. J.L. Rodríguez-Sánchez et al., **Phys. Rev. C 91**, 064616 (2015); **Phys. Rev. C 92**, 044612 (2015),
   DOI: [10.1103/PhysRevC.91.064616](http://dx.doi.org/10.1103/PhysRevC.91.064616), [10.1103/PhysRevC.92.044612](http://dx.doi.org/10.1103/PhysRevC.92.044612).

3. J.L. Rodríguez-Sánchez et al., **Phys. Rev. C 98**, 021602 (2018), DOI: [10.1103/PhysRevC.98.021602](http://dx.doi.org/10.1103/PhysRevC.98.021602).

4. J.L. Rodríguez-Sánchez et al., **Phys. Rev. C 105**, 014623 (2022), DOI: [10.1103/PhysRevC.105.014623](http://dx.doi.org/10.1103/PhysRevC.105.014623).

5. J.L. Rodríguez-Sánchez et al., **Phys. Rev. Lett. 130**, 132501 (2023), DOI: [10.1103/PhysRevLett.130.132501](http://dx.doi.org/10.1103/PhysRevLett.130.132501).

6. J.L. Rodríguez-Sánchez et al., **Phys. Rev. C 111**, 064606 (2025), DOI: [10.1103/PhysRevC.111.064606](http://dx.doi.org/10.1103/PhysRevC.111.064606).
