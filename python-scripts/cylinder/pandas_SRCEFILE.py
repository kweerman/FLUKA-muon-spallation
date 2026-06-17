# version 10 2026 Kelly Weerman
# Read unformatted SRCEFILE containing isotope creation, neutron capture events 
# and muon energy differences. Fill pandasframe with the data, and return
# as an unformatted (pickle) file 
# added codes to distinguish different event types: 
# start (10), end (11), muon boundary crossing (40), neutron capture (30), isotope creation (20)

import pandas as pd
import numpy as np
import pickle
from operator import itemgetter
import csv
import sys
import time

def pickleLoader(pklFile):
    try:
        while True:
            yield pickle.load(pklFile)
    except EOFError:
        pass

def fill_file(df_frame, new_filename):
    with open(new_filename, "wb") as new_file:
        pickle.dump(df_frame, new_file)

def collapse_capture_gammas(df):
    is30 = df["type"].eq(30)
    df30 = df.loc[is30].copy()

    if df30.empty:
        return df

    same_as_prev = (df30["Eventnumber"].eq(df30["Eventnumber"].shift()) &
                    df30["Xcoord"].eq(df30["Xcoord"].shift()) &
                    df30["Ycoord"].eq(df30["Ycoord"].shift()) &
                    df30["Zcoord"].eq(df30["Zcoord"].shift()))

    gid = (~same_as_prev).cumsum()
    g = df30.groupby(gid, sort=False)

    df30_cap = g.first().copy()
    df30_cap["E"] = g["E"].sum().to_numpy()

    df_out = pd.concat([df.loc[~is30], df30_cap], ignore_index=True)
    df_out = df_out.sort_values(["Eventnumber"], kind="stable").reset_index(drop=True)

    return df_out


def events_creator(file_name, file_number, new_filename, no_muons):
    # reads binary SCREFILE created with FLUKA and returns a pandas dataframe
    # stored in an unformatted file
    
    column_names = ['type', 'A', 'Z', 'm', 'Xcoord', 'Ycoord', 'Zcoord', 'r', \
                     'Count', 'Eventnumber', 'time', 'Parent', 'E', 'Ediff']

    dum_t, dum_par = 0., 0
    all_data, events_Ediffs = [], {}
    boundary_data = []
    #muon_all_data = []
    
    # first number on the line indicates the event type
    rec_start, rec_end, rec_isotope, rec_ncapture, rec_muoncross = 10, 11, 20, 30, 40
    
    dataTypeEvent = np.dtype([
        ('rec_type', np.int32),
        ('event_num', np.int32),
    ])

    dataTypeIsotope = np.dtype([
        ('Icode', np.int32),
        ('Partcode', np.int32),
        ('Jtrack', np.int32),
    ])

    dataTypeCoord = np.dtype([
        ('Xtrack', np.float64),
        ('Ytrack', np.float64),
        ('Ztrack', np.float64),
    ])

    dataTypeAZ = np.dtype([
        ('ParentE', np.float64),
        ('A', np.int32),
        ('Z', np.int32),
        ('m' , np.int32),
        ('Age', np.float64),
    ])

    dataTypeN = np.dtype([
        ('Ecap', np.float64),
        ('t', np.float64),
    ])

    dataTypeEmuon = np.dtype([
        ('Xtrack', np.float64),
        ('Ytrack', np.float64),
        ('Ztrack', np.float64),
        ('Etrack', np.float64),
        ('Ediff', np.float64),
        ('Xdir', np.float64), # the directional cosines
        ('Ydir', np.float64),
        ('Zdir', np.float64),
    ])
    
    try:
        file = open(file_name,'rb')
    except IOError:
        raise Exception('Fail to open file')
        
    # the first line has different bytes than the rest
    lines = file.read(4)
    header = np.fromfile(file,dtype='a28',count=1)[0]
    print(header.decode())

    # add unique identifier to eventnumber to distinguish when adding to other files
    file_identifier = file_number * no_muons
    important_event, Ediff_tmp = False, 1.0
    hydrogen_capture = 0
    #material_isotopes = {(136, 54), (134, 54), (132, 54), (1, 1), (12, 6), (14, 7), (16, 8)}
    material_isotopes = {(1, 1), (12, 6), (14, 7), (16, 8)}
    while lines:
        lines = file.read(8)
        rec_type = np.fromfile(file, dtype=np.int32, count=1)
        if rec_type.size == 0:
            break
        rec_type = rec_type[0]

        event_num = np.fromfile(file, dtype=np.int32,count=1)[0] + file_identifier
        count = 1

        if rec_type == rec_start:
            xmu, ymu, zmu, muon_Etrack, muon_Ediff, txmu, tymu, tzmu = np.fromfile(file,dtype=dataTypeEmuon,count=1)[0]
            r = np.sqrt(xmu**2 + ymu**2 + zmu**2)
            row_data_entrance = (rec_type, -1, -1, -1, xmu, ymu, zmu, r, count, event_num, dum_t, dum_par, muon_Etrack, Ediff_tmp)
            # the next line is read
            continue

        elif rec_type == rec_end:
            xmu, ymu, zmu, muon_Etrack, muon_Ediff, txmu, tymu, tzmu = np.fromfile(file,dtype=dataTypeEmuon,count=1)[0]
            r = np.sqrt(xmu**2 + ymu**2 + zmu**2)
            row_data_exit = (rec_type, -2, -2, -2, xmu, ymu, zmu, r, count, event_num, dum_t, dum_par, muon_Etrack, Ediff_tmp)
            events_Ediffs[event_num] = round(muon_Ediff,2)
            
            # we add the initial and final muon coordinates only if there is an isotope or neutron capture
            if important_event == True:
                all_data.append(row_data_entrance)
                all_data.append(row_data_exit)
                all_data.extend(boundary_data)
            
            # we add all muon data to a seperate frame for events with no captures/isotopes
            #muon_all_data.append(row_data_entrance)
            #muon_all_data.append(row_data_exit)
            #muon_all_data.extend(boundary_data)
            
            boundary_data = []
            important_event = False
            continue

        # it should never enter this statement since it is the cylinder
        elif rec_type == rec_muoncross:
            xmu, ymu, zmu, muon_Etrack, muon_Ediff, txmu, tymu, tzmu = np.fromfile(file,dtype=dataTypeEmuon,count=1)[0]
            reg_start, reg_end = np.fromfile(file, dtype=np.int32,count=2)
            r = np.sqrt(xmu**2 + ymu**2 + zmu**2)
            # we add region start and end as the A,Z values
            row_data_cross = (rec_type, reg_start, reg_end, 0, xmu, ymu, zmu, r, count, event_num, dum_t, dum_par, muon_Etrack, Ediff_tmp)
            boundary_data.append(row_data_cross)
            continue
        
        icode, partcode, jtrack = np.fromfile(file,dtype=dataTypeIsotope,count=1)[0]
        x0, y0, z0 = np.fromfile(file,dtype=dataTypeCoord,count=1)[0]
        r = np.sqrt(x0**2 + y0**2 + z0**2)
        
        # a neutron capture event is indicated and counted with the following
        # the third variable - jtrack - is the hydrogen neutron count in this case
        if rec_type == rec_ncapture:
            capture_energy, capture_time = np.fromfile(file, dtype=dataTypeN,count=1)[0]
            
            # check if the hydrogen capture is within the defined radius
            if (z0 > 1000 and z0 < 3500):
                if capture_energy > 2.220*10**(-3) and capture_energy < 2.225*10**(-3):
                    hydrogen_capture += 1
                
                important_event = True
                row_data_capture = (rec_type, 0, 0, 0, x0, y0, z0, r, count, event_num, capture_time, dum_par, capture_energy, Ediff_tmp)
                all_data.append(row_data_capture)
            continue

        elif rec_type == rec_isotope:
            parentE, A, Z, m, age = np.fromfile(file,dtype=dataTypeAZ,count=1)[0]

            # skip the material isotopes
            if (A,Z) in material_isotopes:
                continue
  
            # now that we have read the complete line, we can add the isotope to the list if
            # it is not a de-excitation (don't count as a new isotope) and its inside our area
            if icode == 106:
                continue  
                
            if (z0 > 1000 and z0 < 3500):
                important_event = True
                    
                # ----------
                #rowdata = 'type', 'A', 'Z', 'Xcoord', 'Ycoord', 'Zcoord', 'r', 'Count', 'Eventnumber', 'time', 'Parent', 'E', 'Ediff', 'AZ'
                row_data = (rec_type, A, Z, m, x0, y0, z0, r, count, event_num, age, jtrack, parentE, Ediff_tmp)
                all_data.append(row_data)
                # ----------
    
    # fill a pandas dataframe and set the muon energy difference per event
    df = pd.DataFrame(all_data, columns=column_names) 
    #df_muons = pd.DataFrame(muon_all_data, columns=column_names) 
    for event, Ediff in events_Ediffs.items():
        df.loc[df["Eventnumber"] == event, "Ediff"] = Ediff
        #df_muons.loc[df_muons["Eventnumber"] == event, "Ediff"] = Ediff

    # add together the gammas of the neutron capture events
    df = collapse_capture_gammas(df)

    # reduce the amount of float64 to float32 to save memory
    float_cols = ["Xcoord", "Ycoord", "Zcoord", "r", "time", "E", "Ediff"]
    df[float_cols] = df[float_cols].astype(np.float32)
    
    print(f"Hydrogen capture count is {hydrogen_capture}")
    file.close()
    df.to_pickle(new_filename+".pkl", compression="gzip")
    #df_muons.to_pickle(new_filename+"_muons.pkl")
    return df

start_time = time.time()  
#filename = 'muons_KamLAND001_SRCEFILE'
#filenumber = 1
#new_filename = "test"
#no_muons = 10**5 # number of muons per file
filename, filenumber = sys.argv[1], int(sys.argv[2])
new_filename = sys.argv[3]
no_muons = int(sys.argv[4])

df = events_creator(filename, filenumber, new_filename, no_muons)
print(df)

end_time = time.time()  # record end time
print(f"Execution time: {end_time - start_time} seconds")