## Directory structure
<pre>
<details><summary>data_analyses          # scripts used to read unformatted isotope and neutron files </summary>
<ul>- mdstck_reader.py: reads the unformatted NEUTRO file created with mdstck.f
- residnuc_reader.py: reads the unformatted RESIDNUC file created with usrrnc.f
- pd-addframes: reads and sums the isotope pandasframes created with python_SCREFILE.py

- usdrawisotopes_reader.py: reads and sums all unformatted isotope files created with eventscreator_usdraw.py
- createhistograms.ipynb: input txt files with isotope counts
- kamlandcompare.ipynb: compare isotope counts with KamLAND FLUKA data
- neutroncompare.ipynb: read formatted neutron count file (txt)
- watercompareisotopes_beacom.ipynb: read formatted neutron count and compare to Beacom article
- isotope_count_txt.ipynb: read formatted isotope count file (txt)
- usdraw_createdaughterfile.ipynb: read unformatted total run file and convert to daughter and parent information</ul></details>
<details><summary>input-files            # FLUKA input files </summary>
<ul>- muons_KamLAND.inp: KamLAND geometry containing the XeLS, LS and BO spheres
- muons_XeLS.inp: cylinder filled with KamLAND-XeLS
- XeBeam: xenon beam simulation input
- muons_rock.inp: block of rock, 20 by 20 by 30 cm</ul></details>
<details><summary>python-scripts         # scripts for submitting FLUKA runs and reading the user-routine output </summary>
<ol><details><summary>cylinder               # scripts used for the XeLS cylinder simulation </summary>
<ul>- pandas_SRCEFILE.py: reads usdraw\.f output and creates the pandas isotope output
- qsub_fluka_usdraw\.py: submission scripts for FLUKA XeLS cylinder and pandas_SRCEFILE.py to obtain isotope output files</ul></details>
<details><summary>geometry               # scripts used for the KamLAND geometry simulation </summary>
<ul>- pandas_SRCEFILE.py: reads usdraw\.f output and creates the pandas isotope output for a selected detector radius
- qsub_fluka_usdraw\.py: submission scripts for FLUKA LS, XeLS sphererical geometry and pandas_SRCEFILE.py to obtain isotope output files</ul></details>
<details><summary>full-event-plotting    # tracks of all particle creation captured and plotted </summary>
<ul>- scripts for reconstructing and plotting complete FLUKA events</ul></details>
<details><summary>isotope-tracking       # tracks of all spallation isotopes are captured </summary>
<ul>- scripts for reconstructing isotope tracks from the FLUKA output</ul></details></ol></details>
<details><summary>user-routines          # FLUKA user routines for muon, neutron and isotope information </summary>
<ol><details><summary>cylinder               # user routines used for the XeLS cylinder simulation </summary>
<ul>- mgdraw\.f: routine for isotope production and muon information
- mdstck.f: neutron capture information
- usrrnc.f: isotope production scored at the end of the isotope path
- source_muons.f: generates muons according to the muon flux at KamLAND</ul></details>
<details><summary>geometry               # user routines used for the KamLAND geometry simulation </summary>
<ul>- mgdraw_geometry.f: isotope production, muon information and detector boundary crossings
- mdstck.f: neutron capture information
- usrrnc.f: isotope production scored at the end of the isotope path
- source_muons.f: generates muons according to the muon flux at KamLAND and distributes them over a disk perpendicular to the muon direction</ul></details>
<details><summary>full-event-plotting    # tracks of all particles followed </summary>
<ul>- mgdraw routine called during particle transport to return particle track coordinates</ul></details>
<details><summary>xebeam                  # routines used for the xenon beam simulations </summary>
</details></ol></details>
</pre>

## FLUKA user routines

Simulation of muon spallation in xenon doped liquid scintillator. The isotope production and tracks per event is returned with `mgdraw\.f` in which the entries MGDRAW and USDRAW can be choosen. MGDRAW is called at every step in the simulation and thus returns the tracks of all particle production. USDRAW is called after each particle interaction, saving the coordinates of the interaction point and the type of interaction as ICODE. After USDRAW is called, the particle can be followed with MGDRAW. Any output is written to the unformatted SRCEFILE. The user routine `mgdraw\.f` is called to with the USERDUMP line in the input file. 

Another way to score the isotope production is with `usrrnc.f`. The user routine is called for stopping residual nuclei. Thus the coordinates that are returned correspond to the end of the isotope track: the last step of the nuclear reaction. The event number, Z, A, isomeric state, coordinates, particle age and energy are saved in the unformatted RESIDNUC file. To call `usrrnc.f` the option USERWEIG and RESNUCLEI should be added to the input file.

To score the neutron capture yield, `mdstck.f` is used which is called after a nuclear interaction takes place. The routine identifies low-energy neutron interactions in which gammas are produced and saves the neutron capture information. The event number, gamma energy, neutron lifetime, interaction coordinates and produced particles are written to the separate unformatted NEUTRO file. In addition, the neutron capture information is written directly into SRCEFILE. `mdstck.f` is called automatically after every interaction, thus it is not necessary to add something to the input file.

Note `source_muons.f` is used to generate muon energies and directions according to the muon distribution at KamLAND. The source file reads `cos(theta)`, `phi` and the muon energy from the muon flux input file and randomly selects a muon for every event. For the geometry simulation, the starting position is first placed on a sphere outside the detector. A random point on a disk perpendicular to the muon direction is subsequently added so that the muons do not all pass through the detector center. The disk radius determines the region through which muons are generated, for example 192 cm for the XeLS or 650 cm when muons through the surrounding LS should also be included.

### SRCEFILE output format

With `mgdraw\.f` we can write to a unformatted file which we call the SRCEFILE. The current SRCEFILE contains different types of records. Recording parameters are written at the start of every record to identify the information when reading the unformatted file with Python:

* `REC_START = 10`: start of an event and initial muon information
* `REC_END = 11`: end of an event and final muon information
* `REC_ISOTOPE = 20`: isotope production from `mgdraw\.f`
* `REC_NCAPTURE = 30`: neutron capture information from `mdstck.f`
* `REC_BOUNDARY = 40`: muon boundary crossings in the geometry

The event number is shared between the different user routines through `eventcommon.inc`:
```fortran
INTEGER EVENTNUM
COMMON /EVENTSHARE/ EVENTNUM
```
This makes it possible for information written by `mgdraw\.f` and `mdstck.f` to be associated with the same FLUKA event.


## USDRAW isotope scoring in mgdraw\.f
To get the correct isotope yield with `mgdraw\.f` - in agreement with the results of `usrrnc.f` - there are a couple of different parameters that have to be included to visualise the complete secondary production. Bear with me, this might seem unnecessarily complicated, but when you include all parameters you will get the desired results!

The secondary production is visualised with three different arrays: KPART, KHEAVY and IBRES/ICRES. Note that heavy ions can be saved in COMMON GENSTK, RESNUC or FHEAVY. Subsequently it is of importance that these cards are included and used.

* ****The light secondaries****, which correspond to the particle codes in the FLUKA manual except for -7 to -12, are saved in COMMON GENSTK to the array KPART (printed with KPART[kp = 1 to NP]).

* ****The heavy ions**** are saved in four different ways:
<ol>
<li>KPART(kp) = -2 which is indicated as heavy ion in the FLUKA manual. The Z and A of the nucleus can be printed respectively with ICHARGE(KPART(kp)) and IBARCH(KPART(kp)) from COMMON PAPROP.</li>
<li>KPART(kp) < -12 in which case the ion information can be found in COMMON GENSTK. For the kpth secondary the code is given by KPART(kp) = -(kh + 100A + 100000Z + 1000000 m) with kh the kheavy(ip) index and m=99 indicating an excited state. To unpack the large KPART(kp) value: CALL USRDCI(KPART(I), IONA, IONZ, IONM) and subsequently IONA and IONZ return the isotope A and Z value.</li>
<li>The heavy ions that correspond to JTRACK = -7 to -12 are saved to COMMON FHEAVY and can be visualised with the array KHEAVY (printed with KHEAVY[ip = 1 to NPHEAV]). Note that in this case KHEAVY(ip) = 7 to 12, thus the absolute value of JTRACK, and these particle codes don't show up in the KPART array. The Z and A of the nucleus can be printed respectively with ICHEAV(KHEAVY(ip)) and IBHEAV(KHEAVY(ip)).</li>
<li>The residual nucleus information is saved in COMMON RESNUC and can be visualised with IBRES and ICRES (respectively A and Z of the nucleus). Note that the common has to be included by the user in `mgdraw\.f`.</li>
</ol>

However, there are conditions that have to be added to the above code to avoid incorrectly counting isotopes double. In the case of KPART(kp) < -12, if the isotope is excited it will have a kh value of 7. The isotope is counted double (sometimes triple if m=99 since it will go to m=0 first) since it is printed as a large KPART(kp) number first and after de-excitation it is saved to COMMON FHEAVY, subsequently to be printed with KHEAVY. The overcounting can be avoided by excluding isotopes created with ICODE = 106 "de-excitation of secondaries in flight". In addition, the residual nucleus information saved in RESNUC should only be returned when ICODE = 101 "inelastic scattering" or ICODE = 300 "low-energy neutron interactions" so that solely new isotope creation is taken into account, and not for example elastic scattering interactions.

## User routines variants
The user routines are separated into different folders under `user-routines`, depending on the simulation or the type of information that is required. The main muon spallation simulations are found in `cylinder` and `geometry`, while the other folders contain routines used for more specialised studies.

### Folder: Cylinder
The routines in `cylinder` are used for simulations of the XeLS cylinder. The USDRAW entry of `mgdraw\.f` returns the parent and daughter information at interactions where heavy isotopes are produced. The interaction coordinates, interaction type, parent energy, isotope A and Z, isomeric state and particle age are saved in SRCEFILE. Neutron captures from `mdstck.f` are written into the same SRCEFILE using `REC_NCAPTURE = 30`.

### Folder: Geometry
The routines in `geometry` are used for the full KamLAND geometry containing the XeLS and surrounding LS. Isotope and neutron-capture information is recorded in the same way as for the cylinder simulation.

In addition, the geometry version keeps track of the primary muon throughout the detector. MGDRAW, BXDRAW and EEDRAW are used to save the start and end of each event and the positions where the muon crosses detector boundaries. This allows the muon trajectory through the different detector regions to be reconstructed together with the spallation products.

### Folder: Full-event-plotting
The routines in `full-event-plotting` are used when the complete particle development of an event is required. MGDRAW is called during particle transport and the particle tracks are saved in SRCEFILE. The corresponding Python scripts in `python-scripts/full-event-plotting` can subsequently be used to reconstruct and plot the events.

### Folder: Isotope-tracking
The routines in `isotope-tracking` are used to follow selected particles rather than the complete event. MGDRAW returns the tracks of particles of interest, such as heavy isotopes and neutrons. The corresponding scripts in `python-scripts/isotope-tracking` are used to reconstruct these tracks.

### Folder: Xebeam
The routines in `xebeam` are used for the xenon beam on a hydrogen target simulations.

## Compiling and running
The script ldpmqmd is used instead of lfluka because the newer versions of FLUKA require rQMD-2.4 to be linked by hand. If this is not done, the PHYSICS model COALESCE can result in an error.

The user routines should first be compiled separately. For example, for the current geometry simulation:

****Compile mgdraw:****
```bash
$FLUPRO/flutil/fff mgdraw_geometry.f
```

****Compile mdstck, usrrnc and muon source file:****
```bash
$FLUPRO/flutil/fff mdstck.f
$FLUPRO/flutil/fff usrrnc.f
$FLUPRO/flutil/fff source_muons.f
```

****Link the geometry executable:****
For a geometry simulation with a muon disk radius of 250 cm and FLUKA 2025:

```bash
$FLUPRO/flutil/ldpmqmd -o XeLSgeometry250v25 -m fluka mgdraw_geometry.o mdstck.o source_muons.o usrrnc.o
```

The executable name should correspond to the version called by the submission script: `XeLSgeometry{mu_disk}v{fluka_yr}`. For example: `XeLSgeometry250v25`.

> **NOTE:** `eventcommon.inc` should be located in the same directory as the user routines and linked FLUKA executable, for example `user-routines/geometry/` together with `XeLSgeometry250v25`. Both `mgdraw\.f` and `mdstck.f` include this file to share the event number between the routines.

****Run FLUKA:****

```bash
$FLUPRO/flutil/rfluka -e /project/xenon/kweerman/FLUKA-muon-spallation/user-routines/geometry/XeLSgeometry250v25 -N0 -M1 muons_KamLAND
```

For the cylinder simulation the corresponding executable is `XeLScylinderv{fluka_yr}` and the FLUKA input file is `muons_XeLS`.

The submission scripts in `python-scripts/cylinder` and `python-scripts/geometry` create the individual input files with different random seeds, run FLUKA, move SRCEFILE, NEUTRO and RESIDNUC to the output directory, and subsequently call `pandas_SRCEFILE.py` to create the pandas isotope output.
