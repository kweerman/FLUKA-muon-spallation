# version 10 2026 Kelly Weerman
# submit fluka input file to stoomboot for a certain amount of jobs and returns unformatted files
# SRCEFILE (isotope production and daughter information from usdraw), 
# NEUTRO (neutron capture count from mdstck.f),
# RESIDNUC (isotope production from usrrnc.f).
# in addition eventscreator.py is called to add usdraw isotopes into "isotopes" file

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
echo "Output used from {in_folder} and saved to {out_folder}"
userdump_file="{copy_file}${{cycle}}001_SRCEFILE"
AZ_file="{copy_file}_isotopes${{cycle}}pandas"
echo "------------------------------------------------------------------------"
. /project/xenon/kweerman/FLUKA-muon-spallation/fluka2025.1.1.bash
cd $TMPDIR
echo "------------------------------------------------------------------------"
echo "Python job started on" `date`
python3 {python_filepath}pandas_SRCEFILE.py {in_folder}/${{userdump_file}} ${{cycle}} ${{AZ_file}} {no_muons}
echo "Python job ended on" `date`
echo "------------------------------------------------------------------------"
mv ${{AZ_file}}.pkl {out_folder}
echo "------------------------------------------------------------------------"
echo "Number of muons per file is {no_muons}"
echo "python pandas_SRCEFILE.py called for ${{userdump_file}}"
echo "Job ended on" `date`
echo "------------------------------------------------------------------------"
"""

# if extra muon information is needed:
#mv ${{AZ_file}}.pkl ${{AZ_file}}_muons.pkl {in_folder}

# One submit file, many subjobs.
condor_sub_template = """executable              = {sh_file}
arguments               = $(cycle)
log                     = {log_folder}{copy_file}-$(cycle).log
output                  = {log_folder}{copy_file}-$(cycle).out.log
error                   = {log_folder}{copy_file}-$(cycle).error.log
+UseOS                  = "el9"
+JobCategory            = "{que}"
queue cycle from seq {cycle_start} {cycle_end} |
"""
#request_memory          = 4G


# path = start and end with a slash
# job_folder = where to dump the new input files and the output
#in_folder = name and path of where to put the output: /dcache/xenon/kweerman/folder_name
# copy_file = new name without the .inp, cycles = number of runs
# python_filepath = path to the python file that used obtain isotope info from the unformatted usdraw file 
# routine_path = path to where all user routines and XeLS command is found
def submit_flukaruns(path, copy_file, job_folder,in_folder, out_folder, log_folder, \
                     python_filepath, que="express", cycle_start=1, cycle_end=1, \
                     no_muons=10**5):
    now = datetime.now()

    # if the folder does not exist, we create one at the given path
    timestamp = now.strftime("%Y%m%d-%H:%M:%S")
    running_folder = f"/data/xenon/kweerman/running_fluka/{timestamp}/"

    for folder in (job_folder, log_folder, running_folder, out_folder):
        os.makedirs(folder, exist_ok=True)


    # ------------------------------------------------------------------
    # 2. Create one shared bash script
    # ------------------------------------------------------------------
    inp_script = f"{running_folder}{copy_file}_script.sh"

    script_file_content = script_template.format(copy_file=copy_file,in_folder=in_folder,out_folder=out_folder,
        job_folder=job_folder,running_folder=running_folder,
        python_filepath=python_filepath,no_muons=no_muons)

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


# ----------------------------------------------------------------------
# User settings
# ----------------------------------------------------------------------

path0 = "/project/xenon/kweerman/FLUKA-muon-spallation/"
#in_folder = '/dcache/xenon/kweerman/test2025/'
que = 'express'
#que = 'short'
#que = 'medium'
cycle_start = 201
cycle_end = 400
#no_muons = 10**5
#no_muons = 1*10**5
no_muons = 10**5
#no_muons = 900000



#in_folder = "/dcache/xenon/kweerman/0Year2026/cylinder/6Feb26Fluka25_cylinder_200*10^5/"
in_folder = "/dcache/xenon/kweerman/0Year2026/cylinder/9Feb26Fluka25_cylinder_200*10^5/"

path, python_filepath = path0 + 'input-files/', path0 + 'python-scripts/cylinder/'
#out_folder = in_folder + "new-output/"
out_folder = f"/dcache/xenon/kweerman/0Year2026/cylinder/10Feb26Fluka25_cylinder_400*10^5_6and9Febtogether/"
job_folder, log_folder = out_folder + 'input-files/', out_folder + 'log-files-fluka/'

submit_flukaruns(path, "out_muonsXeLS", job_folder,
                in_folder, out_folder, log_folder, python_filepath, que,
                 cycle_start, cycle_end, no_muons)