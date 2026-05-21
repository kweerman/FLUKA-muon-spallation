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

# NOTE YOU SHOULD ALWAYS ACTIVTE GPU_VENV FIRST
script_template = """#!/bin/bash
echo "------------------------------------------------------------------------"
echo "Job started on" `date`
echo "Copy made of {inp_file} from {path}"
echo "Data saved to {copy_file}" 
echo "Output saved to {out_folder}"
echo "------------------------------------------------------------------------"
. /project/xenon/kweerman/FLUKA-muon-spallation/{version}.bash
cd $TMPDIR
{script0}
{script1}
echo "Python job started on" `date`
{script2}
echo "Python job ended on" `date`
{script3}
{script4}
{script5}
{script6}
echo "Number of muons per file is {no_muons}"
echo "------------------------------------------------------------------------"
echo "python pandas_SRCEFILE.py called for {userdump_file} with radius < {max_radius}"
echo "Job ended on" `date`
echo "------------------------------------------------------------------------"
"""

condor_sub_template = """executable              = {sh_file}
log                     = {log_folder}{copy_file}-{cycle}.log
output                  = {log_folder}{copy_file}-{cycle}.out.log
error                   = {log_folder}{copy_file}-{cycle}.error.log
+UseOS                  = "el9"     
+JobCategory            = "{que}"
request_memory          = 5G
queue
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
# fort_name = name of output file from USERDUMP
# files_folder = for all other files that might be important in the future
# python_filepath = path to the python file that used obtain isotope info from the unformatted usdraw file 
# routine_path = path to where all user routines and XeLS command is found
def submit_flukaruns(path, inp_file, copy_file, job_folder, out_folder, log_folder, files_folder, \
                     python_filepath, routine_path, que='express', fort_name='SRCEFILE', \
                     cycle_start=1, cycle_end=1, no_muons=10**5, max_radius = 192.0, version='fluka2024.1.3',
                     mu_disk=250):

    now = datetime.now()

    fluka_yr = version[7:9]
    if fluka_yr not in {"21", "23", "24", "25"}:
        raise ValueError(f"Unexpected FLUKA year: {fluka_yr}")

    # open the file where the random seed has to be changed 
    with open(path + inp_file, 'r') as fin:
        filedate_in = fin.read()

    muon_min, muon_plus = create_correct_muonratio(cycle_end - cycle_start + 1)
    print(muon_min, muon_plus)
    swapping_place = cycle_start + muon_plus - 1
    print(f"We swap to muon+ at cycle {swapping_place}")

    # if the folder does not exist, we create one at the given path
    timestamp = now.strftime("%Y%m%d-%H:%M:%S")
    running_folder = f"/data/xenon/kweerman/running_fluka/{timestamp}/"
    for folder in (job_folder, log_folder, out_folder, files_folder, running_folder):
        if not os.path.exists(folder):
            os.makedirs(folder)

    # create new files where the number of random seeds is differently
    for cycle in range(cycle_start, cycle_end + 1):
        filedata_out = filedate_in.replace("100.00","2%i."%(cycle))

        # ensure that the correct ratio of muon+ and muon- has been made
        if cycle > swapping_place:
            filedata_out = filedata_out.replace("MUON+","MUON-")

        # create the dublicate files with different numbers and add new lines
        new_inp = f"{running_folder}{copy_file}{cycle}.inp"
        with open(new_inp, 'w') as fout:
            fout.write(filedata_out)

        # for every cycle define the userdump filename and 
        # filename for the events with elements heavier than helium
        userdump_file = f'{copy_file}{cycle}001_{fort_name}'
        AZ_file = f"{copy_file}_isotopes{cycle}pandas"
        neutron_file = f"{copy_file}{cycle}001_NEUTRO"
        resid_file = f"{copy_file}{cycle}001_RESIDNUC"

        # create scripts where fluka is called
        inp_script = f"{running_folder}{copy_file}script{cycle}.sh"
        fscript = open(inp_script, 'w')

        # note this should correspond to the mgdraw fluka name choosen!
        script0 = f"$FLUPRO/flutil/rfluka -e {routine_path}XeLSgeometry{mu_disk}v{fluka_yr} -N0 -M1 {new_inp}"
        script1 = f"mv {userdump_file} {neutron_file} {resid_file} {out_folder}"

        # from this line the no neutrons and elemnts created will be printed in the log file
        #script2 = 'python {0}eventscreator_usdraw.py {1} {2}'.format(python_filepath, userdump_file, AZ_file)
        script2 = f"python3 {python_filepath}pandas_SRCEFILE.py {out_folder}/{userdump_file} {cycle} {AZ_file} {no_muons} {max_radius}"

        # in this case AZ_file contains the [AZ, particles, particle_count]
        # we move all necesarry output to the dcache folder
        script3 = f"mv {AZ_file}.pkl {AZ_file}_muons.pkl {out_folder}"
        script4 = f"mv {copy_file}{cycle}001.err {copy_file}{cycle}001.log {copy_file}{cycle}001.out \
                        {copy_file}{cycle}001_fort.19 ran{copy_file}{cycle}001 ran{copy_file}{cycle}002 {files_folder}"
        script5 = f"mv {new_inp} {job_folder}"
        script6 = f"mv {inp_script} {log_folder}"
        script_file_content = script_template.format(inp_file=inp_file, path=job_folder, 
                                                        copy_file=new_inp,out_folder=out_folder,
                                                        script0=script0,
                                                        script1=script1,script2=script2,script3=script3,
                                                        script4=script4,script5=script5,script6=script6,
                                                        userdump_file=userdump_file,no_muons=no_muons, 
                                                        max_radius=max_radius, version=version)
        fscript.writelines(script_file_content)
        fscript.close()

        # make the script executable
        os.chmod(inp_script, 0o755)

        # create the condor submission file
        sub_filename = f"{running_folder}{copy_file}script{cycle}.sub"
        with open(sub_filename, 'w') as fsub:
            sub_content = condor_sub_template.format(sh_file=inp_script, log_folder=log_folder, 
                                                     copy_file=copy_file, cycle=cycle, que=que)
            fsub.writelines(sub_content)

        os.system(f"condor_submit {sub_filename}")
        os.system(f"mv {sub_filename} {log_folder}")

        #qsub_call = 'qsub -d {0} %s -o {1} -e {2} -l "mem=10gb" -q {3}'.format(log_folder, log_file, error_file, que) 

        #os.remove(inp_script)


# Note: CHANGE CYCLE START FROM 1 TO PREVIOUS CYCLES + 1 IF YOU USE THE SAME FLUKA CODE AS A PREVIOUS BATCH
# Note: to get correct muon energy distribution use: IN BEAMPOS NEED TO ADD -50
# Note: also check that MUON+ is written in the code and 100.00

path0 = '/project/xenon/kweerman/FLUKA-muon-spallation/'
#out_folder = '/dcache/xenon/kweerman/test2025/'
#que = 'express'
que = 'medium'
#que = 'long'
cycle_start = 1
cycle_end = 446
#no_muons = 10**5
#no_muons = 1*10**5
#no_muons = 1000000
no_muons = 900000
#max_radius = 192.0
#max_radius = 901.0
max_radius = 650.0
mu_disk, max_radi_int  = 650, int(max_radius)

#version = 'fluka2024.1.3'
version = 'fluka2025.1.1'
out_folder = f'/dcache/xenon/kweerman/0Year2026/3Apr26Fluka25_MuonDisk{mu_disk}R{max_radi_int}_446*9*10^5/'

routine_path = path0 + 'user-routines/geometry/'
path, python_filepath = path0 + 'input-files/', path0 + 'python-scripts/geometry/'
job_folder, log_folder = out_folder + 'input-files/', out_folder + 'log-files-fluka/'
files_folder = out_folder + 'extra-files-fluka'
submit_flukaruns(path, 'muons_KamLAND.inp', 'out_muonsKamLAND', job_folder, 
                 out_folder, log_folder, files_folder, python_filepath, routine_path, que, 'SRCEFILE', 
                 cycle_start, cycle_end, no_muons, max_radius, version, mu_disk)
