# version 10 2026 Kelly Weerman
# submit fluka input file to stoomboot for a certain amount of jobs and returns unformatted files
# SRCEFILE (isotope production and daughter information from usdraw), 
# NEUTRO (neutron capture count from mdstck.f),
# RESIDNUC (isotope production from usrrnc.f).
# in addition eventscreator.py is called to add usdraw isotopes into "isotopes" file
# correct ratio of muon+ and muon-

from subprocess import call
import os
import math
from datetime import datetime

# One bash script used by all subjobs.
# The cycle number is passed as argument $1 from HTCondor.
script_template = """#!/bin/bash
cycle=$1
echo "------------------------------------------------------------------------"
echo "Job started on" `date`
echo "Running cycle ${{cycle}}"
echo "Output saved to {out_folder}"
echo "------------------------------------------------------------------------"
. /project/xenon/kweerman/FLUKA-muon-spallation/{version}.bash
cd $TMPDIR
echo "------------------------------------------------------------------------"
new_inp="{running_folder}{copy_file}${{cycle}}.inp"
userdump_file="{copy_file}${{cycle}}001_SRCEFILE"
AZ_file="{copy_file}_isotopes${{cycle}}pandas"
neutron_file="{copy_file}${{cycle}}001_NEUTRO"
resid_file="{copy_file}${{cycle}}001_RESIDNUC"
echo "------------------------------------------------------------------------"
echo "Using input file ${{new_inp}}"
$FLUPRO/flutil/rfluka -e {routine_path}XeLSgeometry{mu_disk}v{fluka_yr} -N0 -M1 ${{new_inp}}
mv ${{userdump_file}} ${{neutron_file}} ${{resid_file}} {out_folder}
echo "------------------------------------------------------------------------"
echo "Python job started on" `date`
python3 {python_filepath}pandas_SRCEFILE.py {out_folder}/${{userdump_file}} ${{cycle}} ${{AZ_file}} {no_muons} {max_radius}
echo "Python job ended on" `date`
echo "------------------------------------------------------------------------"
mv ${{AZ_file}}.pkl {out_folder}
mv {copy_file}${{cycle}}001.err {copy_file}${{cycle}}001.log {copy_file}${{cycle}}001.out \\
   {copy_file}${{cycle}}001_fort.19 ran{copy_file}${{cycle}}001 ran{copy_file}${{cycle}}002 {files_folder}
mv ${{new_inp}} {job_folder}
echo "------------------------------------------------------------------------"
echo "Number of muons per file is {no_muons}"
echo "python pandas_SRCEFILE.py called for ${{userdump_file}} with radius < {max_radius}"
echo "Job ended on" `date`
echo "------------------------------------------------------------------------"
"""

# if extra muon information is needed:
#mv ${{AZ_file}}.pkl ${{AZ_file}}_muons.pkl {out_folder}

# One submit file, many subjobs.
condor_sub_template = """executable              = {sh_file}
arguments               = $(cycle)
log                     = {log_folder}{copy_file}-$(cycle).log
output                  = {log_folder}{copy_file}-$(cycle).out.log
error                   = {log_folder}{copy_file}-$(cycle).error.log
+UseOS                  = "el9"
+JobCategory            = "{que}"
request_memory          = 4G
queue cycle from seq {cycle_start} {cycle_end} |
"""


def create_correct_muonratio(cycles):

    muon_min, muon_plus = cycles/2.3, cycles*(1.3/2.3)
    # Get the fractional parts of the numbers
    rounded_muon_min = math.floor(muon_min)
    rounded_muon_plus = math.floor(muon_plus)

    fractional_part1 = muon_min - rounded_muon_min
    fractional_part2 = muon_plus - rounded_muon_plus

    if fractional_part1 > fractional_part2:
        rounded_muon_min = math.floor(muon_min) + 1
    elif fractional_part1 < fractional_part2:
        rounded_muon_plus = math.floor(muon_plus) + 1
    else:
        rounded_muon_min = math.floor(muon_min) + 1
    
    return rounded_muon_min, rounded_muon_plus


# path = start and end with a slash
# job_folder = where to dump the new input files and the output
# out_folder = name and path of where to put the output: /dcache/xenon/kweerman/folder_name
# copy_file = new name without the .inp, cycles = number of runs
# files_folder = for all other files that might be important in the future
# python_filepath = path to the python file that used obtain isotope info from the unformatted usdraw file 
# routine_path = path to where all user routines and XeLS command is found
def submit_flukaruns(path, inp_file, copy_file, job_folder, out_folder, log_folder, files_folder, \
                     python_filepath, routine_path, que="express", cycle_start=1, cycle_end=1, \
                     no_muons=10**5, max_radius=192.0, version="fluka2024.1.3", mu_disk=250):
    now = datetime.now()

    fluka_yr = version[7:9]
    if fluka_yr not in {"21", "23", "24", "25"}:
        raise ValueError(f"Unexpected FLUKA year: {fluka_yr}")

    with open(path + inp_file, "r") as fin:
        filedata_in = fin.read()

    muon_min, muon_plus = create_correct_muonratio(cycle_end - cycle_start + 1)
    print(muon_min, muon_plus)
    swapping_place = cycle_start + muon_plus - 1
    print(f"We swap to muon+ at cycle {swapping_place}")

    # if the folder does not exist, we create one at the given path
    timestamp = now.strftime("%Y%m%d-%H:%M:%S")
    running_folder = f"/data/xenon/kweerman/running_fluka/{timestamp}/"

    for folder in (job_folder, log_folder, out_folder, files_folder, running_folder):
        os.makedirs(folder, exist_ok=True)

    # ------------------------------------------------------------------
    # 1. Create all cycle-dependent input files
    # ------------------------------------------------------------------
    for cycle in range(cycle_start, cycle_end + 1):
        filedata_out = filedata_in.replace("100.00", "2%i." % cycle)

        # ensure that the correct ratio of muon+ and muon- has been made
        if cycle > swapping_place:
            filedata_out = filedata_out.replace("MUON+","MUON-")

        new_inp = f"{running_folder}{copy_file}{cycle}.inp"
        with open(new_inp, "w") as fout:
            fout.write(filedata_out)

    # ------------------------------------------------------------------
    # 2. Create one shared bash script
    # ------------------------------------------------------------------
    inp_script = f"{running_folder}{copy_file}_script.sh"

    script_file_content = script_template.format(copy_file=copy_file,out_folder=out_folder,
        job_folder=job_folder,files_folder=files_folder,running_folder=running_folder,
        python_filepath=python_filepath,routine_path=routine_path,no_muons=no_muons,
        max_radius=max_radius,version=version,mu_disk=mu_disk,fluka_yr=fluka_yr)

    with open(inp_script, "w") as fscript:
        fscript.write(script_file_content)

    # make the script executable
    os.chmod(inp_script, 0o755)

    # ------------------------------------------------------------------
    # 3. Create one Condor submit file with many subjobs
    # ------------------------------------------------------------------
    sub_filename = f"{running_folder}{copy_file}.sub"

    sub_content = condor_sub_template.format(sh_file=inp_script,log_folder=log_folder,
        copy_file=copy_file,que=que,cycle_start=cycle_start,cycle_end=cycle_end)

    with open(sub_filename, "w") as fsub:
        fsub.write(sub_content)

    # ------------------------------------------------------------------
    # 4. Submit once
    # ------------------------------------------------------------------
    os.system(f"condor_submit {sub_filename}")

    # Keep submit/script files for reference
    os.system(f"cp {sub_filename} {log_folder}")
    os.system(f"cp {inp_script} {log_folder}")

    print(f"Submitted one Condor cluster with cycles {cycle_start} to {cycle_end}")
    print(f"Submit file: {sub_filename}")
    print(f"Script file: {inp_script}")
    print(f"Submitted to queue: {que}")


# ----------------------------------------------------------------------
# User settings
# ----------------------------------------------------------------------
# Note: CHANGE CYCLE START FROM 1 TO PREVIOUS CYCLES + 1 IF YOU USE THE SAME FLUKA CODE AS A PREVIOUS BATCH
# Note: to get correct muon energy distribution use: IN BEAMPOS NEED TO ADD -50
# Note: also check that MUON+ is written in the code and 100.00

path0 = "/project/xenon/kweerman/FLUKA-muon-spallation/"
#out_folder = '/dcache/xenon/kweerman/test2025/'
#que = 'express'
#que = 'medium'
#que = 'medium'
que = 'long'
cycle_start = 401
cycle_end = 800
#no_muons = 10**5
#no_muons = 1*10**5
no_muons = 10**6
#no_muons = 900000

max_radius = 650.0
max_radi_int = int(max_radius)

mu_disk = 250

#version = 'fluka2024.1.3'
version = "fluka2025.1.1"

out_folder = f"/dcache/xenon/kweerman/0Year2026/geometry/13Aug26Fluka25_MuonDisk{mu_disk}R{max_radi_int}_400*10^6/"

#out_folder = f'/dcache/xenon/kweerman/0Year2026/testnew/'
routine_path = path0 + "user-routines/geometry/"
path, python_filepath = path0 + 'input-files/', path0 + 'python-scripts/geometry/'
job_folder, log_folder = out_folder + 'input-files/', out_folder + 'log-files-fluka/'
files_folder = out_folder + "extra-files-fluka/"

submit_flukaruns(path, "muons_KamLAND.inp", "out_muonsKamLAND", job_folder,
                 out_folder, log_folder, files_folder, python_filepath, routine_path, que,
                 cycle_start, cycle_end, no_muons, max_radius, version, mu_disk)