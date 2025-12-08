# Set up the environment for FLUKA 2025.1.1
export FLUPRO=/project/xenon/kweerman/FLUKA-versions/Fluka2025_1_1

# clean the path from any previous FLUKA versions
export PATH=$(echo "$PATH" | sed -E 's|:[^:]*Fluka[^:]*||g')

# insert the current FLUKA version
export PATH="$PATH:$FLUPRO:$FLUPRO/flutil"
export FLUFOR=gfortran

#if [[ ":$PATH:" != *"/cvmfs/"* ]]; then
#    export PATH=$PATH:/cvmfs/oasis.opensciencegrid.org/mis/apptainer/current/bin
#fi

#. /cvmfs/sft.cern.ch/lcg/views/setupViews.sh LCG_102 x86_64-centos9-gcc11-opt