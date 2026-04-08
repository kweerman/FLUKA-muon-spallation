* Version 10 2026 Kelly Weerman: mgdraw routine where usdraw is used to 
* construct the isotope creation the information is dumped in a file
* which can be read with python eventscreator.py
* only the creation coordinates of isotopes are returned: not the complete paths
* usdraw and sodraw are called: the last returns the initial muon energy
* also the muon energy difference is saved and inital and final muon coordinates
* Included ETRACK of isotope parents 
* -> added recording parameters to recognize the type & muon boundary crossing
*                                                                      *
*=== mgdraw ===========================================================*
*                                                                      *
      SUBROUTINE MGDRAW ( ICODE, MREG )

      INCLUDE '(DBLPRC)'
      INCLUDE '(DIMPAR)'
      INCLUDE '(IOUNIT)'
*
*----------------------------------------------------------------------*
*                                                                      *
*     Copyright (C) 1990-2021      by   Alfredo Ferrari & Paola Sala   *
*     All Rights Reserved.                                             *
*                                                                      *
*                                                                      *
*     MaGnetic field trajectory DRAWing: actually this entry manages   *
*                                        all trajectory dumping for    *
*                                        drawing                       *
*                                                                      *
*     Created on   01 March 1990   by        Alfredo Ferrari           *
*                                              INFN - Milan            *
*                                                                      *
*     Last change   03-Apr-21      by   Alfredo Ferrari &  Paola Sala  *
*                                          Private        INFN - Milan *
*                                                                      *
*----------------------------------------------------------------------*
*
      INCLUDE '(CASLIM)'
      INCLUDE '(COMPUT)'
      INCLUDE '(SOURCM)'
      ! heavy secondaries created in the nuclear evaporation:
      INCLUDE '(FHEAVY)'
      ! radioactive decay particles and such!
      INCLUDE '(FLKSTK)'
      INCLUDE '(GENSTK)'
      INCLUDE '(MGDDCM)'
      INCLUDE '(PAPROP)'
      INCLUDE '(QUEMGD)'
      ! also something about decay
      INCLUDE '(SUMCOU)'
      INCLUDE '(TRACKR)'
*     |  extra included
      INCLUDE '(RESNUC)'
      INTEGER JINIT
      REAL*8 XM, YM, ZM, EM
      REAL*8 TX, TY, TZ
      REAL*8 ZEROO, MUONE
      INCLUDE 'eventcommon.inc'
      INCLUDE 'partname.inc'
*
*     |  to know what kind of line we have when reading with python script  
      INTEGER, PARAMETER :: REC_START        = 10
      INTEGER, PARAMETER :: REC_END          = 11
      INTEGER, PARAMETER :: REC_ISOTOPE      = 20
      INTEGER, PARAMETER :: REC_NCAPTURE     = 30
      INTEGER, PARAMETER :: REC_BOUNDARY     = 40
*
      DIMENSION DTQUEN ( MXTRCK, MAXQMG ), AMHELP ( MFSTCK )
*
*     |  shower parameters to save per sequence
      INTEGER FIRST_MAX_ID
      REAL*8  FIRST_MAX_E, MAX_PION_E, MAX_NEUT_E
      SAVE FIRST_MAX_ID, FIRST_MAX_E, MAX_PION_E, MAX_NEUT_E
      DATA FIRST_MAX_ID /0/
      DATA FIRST_MAX_E  /0.D0/
      DATA MAX_PION_E   /0.D0/
      DATA MAX_NEUT_E   /0.D0/
*     |  shower parameters to save per muon
      REAL*8 FMAX_EM_E, FMAX_GAM_E, FMAX_PI_E, FMAX_N_E
      REAL*8 EMAX_EM_E, EMAX_GAM_E, EMAX_PI_E, EMAX_N_E
      SAVE FMAX_EM_E, FMAX_GAM_E, FMAX_PI_E, FMAX_N_E
      SAVE EMAX_EM_E, EMAX_GAM_E, EMAX_PI_E, EMAX_N_E
      DATA FMAX_EM_E  /0.D0/, FMAX_GAM_E /0.D0/
      DATA FMAX_PI_E /0.D0/, FMAX_N_E /0.D0/
      DATA EMAX_EM_E  /0.D0/, EMAX_GAM_E /0.D0/
      DATA EMAX_PI_E /0.D0/, EMAX_N_E /0.D0/
*
*     |   First particle run is indicated by this
      CHARACTER*20 FILNAM
      LOGICAL LFCOPE
      SAVE LFCOPE
      DATA LFCOPE / .FALSE. /
*     |  First call initializations:
      LOGICAL LFIRST
      SAVE LFIRST
      DATA LFIRST /.TRUE./
*
*     | The following are initialized at the start and after every event (EEDRAW)
      ! Initialize every start of an event with the following
      LOGICAL EVENTI
      SAVE EVENTI
      DATA EVENTI /.TRUE./
      ! Initialze the second event (first muon entry in geometry)
      LOGICAL MUONENTRY
      SAVE MUONENTRY
      DATA MUONENTRY /.FALSE./
* 
*     |  Check mgdraw is called correctly
      IF ( LFIRST ) THEN
         ! << return message from first call >>
         WRITE (LUNERR,*) 'MGDRAW called for this FLUKA routine'
         LFIRST = .FALSE.
         EVENTNUM = 1
      ENDIF
*
*
*----------------------------------------------------------------------*
*                                                                      *
*     Icode = 1: call from Kaskad                                      *
*     Icode = 2: call from Emfsco                                      *
*     Icode = 3: call from Kasneu                                      *
*     Icode = 4: call from Kashea                                      *
*     Icode = 5: call from Kasoph                                      *
*                                                                      *
*----------------------------------------------------------------------*
*                                                                 
      IF ( .NOT. LFCOPE ) THEN
         LFCOPE = .TRUE.
         IF ( KOMPUT .EQ. 2 ) THEN
            FILNAM = '/'//CFDRAW(1:8)//' DUMP A'
         ELSE
            FILNAM = CFDRAW
         END IF
         OPEN ( UNIT = 31, FILE = FILNAM, STATUS = 'NEW', FORM =
     &          'FORMATTED' )
      ! also open a file to dump muon crossing information into
         OPEN (UNIT = 32, FILE = 'MUON', STATUS = 'NEW', FORM =
     &          'FORMATTED')
         WRITE (31,*) 'Version 10 2026 Kelly Weerman'
         WRITE (32,*) 'Version 10 2026 Kelly Weerman'
      END IF

      ! First time the event is started we save the muon energy
      ! We save the muon entrance when it enters the geometry
      IF ( MUONENTRY ) THEN
        WRITE(31,*) REC_START, EVENTNUM, 
     &              XTRACK(0), YTRACK(0), ZTRACK(0), MUONE, ZEROO,
                    ! Return the directional cosines
     &              TXFLK(NPFLKA), TYFLK(NPFLKA), TZFLK(NPFLKA)
        MUONENTRY = .FALSE.
      END IF
      IF ( EVENTI ) THEN
        MUONE = ETRACK
        ! save the particle id of the source particle (10 or 11)
        JINIT = JTRACK
        EVENTI = .FALSE.
        MUONENTRY = .TRUE.
      END IF
      ! We save the muon energy and coordinates in case it is a stopping muon
      ! This statement saves the end of the muon track every step
      IF ( JTRACK .EQ. JINIT) THEN   
         XM = XTRACK(1)
         YM = YTRACK(1)
         ZM = ZTRACK(1)
         EM = ETRACK
         TX = TXFLK(NPFLKA)
         TY = TYFLK(NPFLKA)
         TZ = TZFLK(NPFLKA)
      END IF
*
      JID = JTRACK
      IF (JID .GE. -6 .AND. JID .LE. 62) THEN
         FLKNAME = PNAME(JID)
      ELSE
         FLKNAME = 'UNKOWN'
      ENDIF
*      WRITE (31,*)  FLKNAME, JTRACK, ( SNGL (XTRACK (I)),
*     &      SNGL (YTRACK (I)), SNGL (ZTRACK (I)), I = 0, NTRACK )

*  +-------------------------------------------------------------------*
* check if the particle code is -7 or lower, and then add the charge and mass
*      IF ( JTRACK .LE. -7) THEN
*         WRITE (31,*) IBHEAV(ABS(JTRACK)), ICHEAV(ABS(JTRACK)), 
*     &                0., 0., 0., 0., 0.
* check if the particle code is -2, heavyion, then add the charge and mass
*      ELSE IF (JTRACK .EQ. -2) THEN
*         WRITE(31,*) IBARCH(JTRACK), ICHRGE(JTRACK), 
*     &                0., 0., 0., 0., 0.  
*      END IF
*  +-------------------------------------------------------------------*
      RETURN 
*
*======================================================================*
*                                                                      *
*     Boundary-(X)crossing DRAWing:                                    *
*                                                                      *
*     Icode = 1x: call from Kaskad                                     *
*             19: boundary crossing                                    *
*     Icode = 2x: call from Emfsco                                     *
*             29: boundary crossing                                    *
*     Icode = 3x: call from Kasneu                                     *
*             39: boundary crossing                                    *
*     Icode = 4x: call from Kashea                                     *
*             49: boundary crossing                                    *
*     Icode = 5x: call from Kasoph                                     *
*             59: boundary crossing                                    *
*                                                                      *
*======================================================================*
*                                                                      *
      ENTRY BXDRAW ( ICODE, MREG, NEWREG, XSCO, YSCO, ZSCO )
      ! return muon information only after the muon has crossed into the geometry
      IF (JTRACK .EQ. JINIT .AND. .NOT. MUONENTRY) THEN
         WRITE(32,*) REC_BOUNDARY, EVENTNUM, XSCO, YSCO, ZSCO,
     &              ETRACK, ZEROO, TXFLK(NPFLKA), TYFLK(NPFLKA),
     &              TZFLK(NPFLKA), MREG, NEWREG
        ! omit the crossing into the BLKBDY
        IF (NEWREG .NE. 1) THEN
           WRITE(31,*) REC_BOUNDARY, EVENTNUM, XSCO, YSCO, ZSCO,
     &                ETRACK, ZEROO, TXFLK(NPFLKA), TYFLK(NPFLKA),
     &                TZFLK(NPFLKA), MREG, NEWREG
        END IF
      END IF
*
      RETURN
*
*======================================================================*
*                                                                      *
*     Event End DRAWing:                                               *
*                                                                      *
*======================================================================*
*                                                                      *
      ENTRY EEDRAW ( ICODE )
      ! This is the end of the event, the next event will start afterwards
      ! Note: input file USERDUMP to call this function use third option 4.0
      ! safe the muon exit x,y,z in case we just end with the muon
      ! note, NPFLKA should be 0 since we are at the end
      ! we save the first coordinate of the track 
      ! because the second is out of the geometry 
      IF (JTRACK .EQ. JINIT) THEN
         XM = XTRACK(0)
         YM = YTRACK(0)
         ZM = ZTRACK(0)
         EM = ETRACK
         TX = TXFLK(0)
         TY = TYFLK(0)
         TZ = TZFLK(0)
      ELSE
*        R = SQRT( XM**2 + YM**2 + ZM**2 )
*        WRITE(31,*) "Stopped earlier", R
      END IF
      ! now we have accounted for stopping muons
      WRITE(31,*) REC_END, EVENTNUM, XM, YM, ZM, 
     &           EM, MUONE - EM,
                  ! and directional cosine tx,ty,tz
     &            TX, TY, TZ,
      ! muon primary e-/e+, γ, π, n 
      ! event e-/e+, γ, π, n 
     &   FMAX_EM_E, FMAX_GAM_E, FMAX_PI_E, FMAX_N_E,
     &   EMAX_EM_E, EMAX_GAM_E, EMAX_PI_E, EMAX_N_E
      WRITE(32,*) REC_END, EVENTNUM
      ! we are at the next event so EVENTI is true
      EVENTNUM = EVENTNUM + 1
      EVENTI = .TRUE.
      MUONENTRY = .FALSE.
      ! reset event variables
      FMAX_EM_E  = 0.D0
      FMAX_GAM_E = 0.D0
      FMAX_PI_E  = 0.D0
      FMAX_N_E   = 0.D0
      EMAX_EM_E  = 0.D0
      EMAX_GAM_E = 0.D0
      EMAX_PI_E  = 0.D0
      EMAX_N_E   = 0.D0

*
      RETURN
*
*======================================================================*
*                                                                      *
*     ENergy deposition DRAWing:                                       *
*                                                                      *
*     Icode = 1x: call from Kaskad                                     *
*             10: elastic interaction recoil                           *
*             11: inelastic interaction recoil                         *
*             12: stopping particle                                    *
*             13: pseudo-neutron deposition                            *
*             14: escape                                               *
*             15: time kill                                            *
*             16: recoil from (heavy) bremsstrahlung                   *
*     Icode = 2x: call from Emfsco                                     *
*             20: local energy deposition (i.e. photoelectric)         *
*             21: below threshold, iarg=1                              *
*             22: below threshold, iarg=2                              *
*             23: escape                                               *
*             24: time kill                                            *
*     Icode = 3x: call from Kasneu                                     *
*             30: target recoil                                        *
*             31: below threshold                                      *
*             32: escape                                               *
*             33: time kill                                            *
*     Icode = 4x: call from Kashea                                     *
*             40: escape                                               *
*             41: time kill                                            *
*             42: delta ray stack overflow                             *
*     Icode = 5x: call from Kasoph                                     *
*             50: optical photon absorption                            *
*             51: escape                                               *
*             52: time kill                                            *
*                                                                      *
*======================================================================*
*                                                                      *
      ! This function is not activated
      ENTRY ENDRAW ( ICODE, MREG, RULL, XSCO, YSCO, ZSCO )
*
      IF ( .NOT. LFCOPE ) THEN
         LFCOPE = .TRUE.
         IF ( KOMPUT .EQ. 2 ) THEN
            FILNAM = '/'//CFDRAW(1:8)//' DUMP A'
         ELSE
            FILNAM = CFDRAW
         END IF
         OPEN ( UNIT = 31, FILE = FILNAM, STATUS = 'NEW', FORM =
     &          'FORMATTED' )
      END IF
*      WRITE (31,*)  0, ICODE, JTRACK, SNGL (ETRACK), SNGL (WTRACK)
*      WRITE (31,*)  SNGL (XSCO), SNGL (YSCO), SNGL (ZSCO), SNGL (RULL)
*  +-------------------------------------------------------------------*
      RETURN
*
*======================================================================*
*                                                                      *
*     SOurce particle DRAWing:                                         *
*                                                                      *
*======================================================================*
*
      ! This function is called every time a muon is dumped
      ! into the geometry, so we are at the end of the track
      ! save x,y,z and directional cosine tx,ty,tz
      ! Note: this function called after EEDRAW
      ! NPFLKA = 1 is primary start, NPFLKA = 0 is primary end position
      ! However, ILOFLK(0) shows that sometimes it doesn't end with a muon
      ! but just with the particle that is followed until the end 
      ! -> not good for source particle end coordinates and energy
      ENTRY SODRAW
*      IF ( .NOT. LFCOPE ) THEN
*         LFCOPE = .TRUE.
*         IF ( KOMPUT .EQ. 2 ) THEN
*            FILNAM = '/'//CFDRAW(1:8)//' DUMP A'
*         ELSE
*            FILNAM = CFDRAW
*         END IF
*         OPEN ( UNIT = 31, FILE = FILNAM, STATUS = 'NEW', FORM =
*     &          'FORMATTED' )
*         WRITE (31,*) 'Version 9 2025 Kelly Weerman'
*      END IF
*        R1 = SQRT( XFLK(1)**2 + YFLK(1)**2 + ZFLK(1)**2 )
*        WRITE(31,*) 'Source first step', TKEFLK(1) + AM(1), R1,
*     &              XFLK(1), YFLK(1), ZFLK(1)
*  |
      RETURN
*
*======================================================================*
*                                                                      *
*     USer dependent DRAWing:                                          *
*                                                                      *
*     Icode =  99: call from Doiosp, ion splitting secondaries         *
*     Icode = 10x: call from Kaskad                                    *
*             100: elastic   interaction secondaries                   *
*             101: inelastic interaction secondaries                   *
*             102: particle decay  secondaries                         *
*             103: delta ray  generation secondaries                   *
*             104: pair production secondaries                         *
*             105: bremsstrahlung  secondaries                         *
*             106: de-excitation in flight secondaries                 *
*             110: radioactive decay products                          *
*     Icode = 20x: call from Emfsco                                    *
*             208: bremsstrahlung secondaries                          *
*             210: Moller secondaries                                  *
*             212: Bhabha secondaries                                  *
*             214: in-flight annihilation secondaries                  *
*             215: annihilation at rest   secondaries                  *
*             217: pair production        secondaries                  *
*             219: Compton scattering     secondaries                  *
*             221: photoelectric          secondaries                  *
*             225: Rayleigh scattering    secondaries                  *
*             237: mu pair production     secondaries                  *
*     Icode = 30x: call from Kasneu                                    *
*             300: interaction secondaries                             *
*     Icode = 40x: call from Kashea                                    *
*             400: delta ray  generation secondaries                   *
*                                                                      *
*  For all interactions secondaries are put on GENSTK common (kp=1,np) *
*  but for KASHEA delta ray generation where only the secondary elec-  *
*  tron is present and stacked on FLKSTK common for kp=npflka          *
*                                                                      *
*  !!! For optical photon production events, please refer to the  !!!  *
*  !!! pshckp, ustckv (Cerenkov), pshscp, ustscn (Scintillation)  !!!  *
*  !!! user routines                                              !!!  *
*                                                                      *
*======================================================================*
*
      ENTRY USDRAW ( ICODE, MREG, XSCO, YSCO, ZSCO )
* -----
      ! when we are back to the muon, so a new sequence
      IF (JTRACK .EQ. JINIT) THEN
         FIRST_MAX_ID = 0
         FIRST_MAX_E  = 0.D0
         MAX_PION_E   = 0.D0
         MAX_NEUT_E   = 0.D0
      ENDIF
      
      ! now check shower particle creation
      DO 3002 I = 1, NP
         KID  = KPART(I)
         ESEC = TKI(I) + AM(KID)

         ! -------- PRIMARY DAUGHTERS (only right after muon) --------
         IF (JTRACK .EQ. JINIT .AND. KID .NE. JINIT) THEN
            ! save the primary daughter particle with largest energy
            IF (ESEC .GT. FIRST_MAX_E) THEN
               FIRST_MAX_E  = ESEC
               FIRST_MAX_ID = KID
            ENDIF

            IF (KID .EQ. 7) THEN
               IF (ESEC .GT. FMAX_GAM_E) FMAX_GAM_E = ESEC
            ENDIF
            IF (KID .EQ. 3 .OR. KID .EQ. 4) THEN
               IF (ESEC .GT. FMAX_EM_E) FMAX_EM_E = ESEC
            ENDIF
            IF (KID .EQ. 8) THEN
               IF (ESEC .GT. FMAX_N_E) FMAX_N_E = ESEC
            ENDIF
            IF (KID .EQ. 13 .OR. KID .EQ. 14) THEN
               IF (ESEC .GT. FMAX_PI_E) FMAX_PI_E = ESEC
            ENDIF
         ENDIF

         ! -------- TRACK CASCADE PARTICLES --------
         ! neutron
         IF (KID .EQ. 8) THEN
            IF (ESEC .GT. MAX_NEUT_E) MAX_NEUT_E = ESEC
            IF (ESEC .GT. EMAX_N_E) EMAX_N_E = ESEC
         ENDIF
         ! pion
         IF (KID .EQ. 13 .OR. KID .EQ. 14) THEN
            IF (ESEC .GT. MAX_PION_E) MAX_PION_E = ESEC
            IF (ESEC .GT. EMAX_PI_E) EMAX_PI_E = ESEC
         ENDIF
         ! gamma
         IF (KID .EQ. 7) THEN
            IF (ESEC .GT. EMAX_GAM_E) EMAX_GAM_E = ESEC
         ENDIF
         ! electron
         IF (KID .EQ. 3 .OR. KID .EQ. 4) THEN
            IF (ESEC .GT. EMAX_EM_E) EMAX_EM_E = ESEC
         ENDIF
 3002 CONTINUE

*      WRITE(31,*) FLKNAME, ETRACK
*      DO 3001 I = 1, NP
*      KID = KPART(I)
*      IF (KID .GE. -6 .AND. KID .LE. 62) THEN
*         KFLKNAME = PNAME(KID)
*      ELSE
*         KFLKNAME = 'UNKOWN'
*      ENDIF
*      WRITE (31,*) KFLKNAME, KID, TKI(I) + AM(KPART(I)),
*     &              XSCO, YSCO, ZSCO
* 3001 CONTINUE
      
*      WRITE(31,*) JTRACK, ETRACK, XSCO, YSCO, ZSCO, NP,
*     &     ( KPART(I), TKI(I)+AM(KPART(I)), I=1, NP )
*
      DO 2001 I = 1, NP
      IF (KPART(I) .EQ. -2) THEN
        WRITE(31,*) REC_ISOTOPE, EVENTNUM, ICODE, KPART(I), JTRACK,
     &              XSCO, YSCO, ZSCO,
     &              ETRACK, IBARCH(KPART(I)), ICHRGE(KPART(I)), 
                    ! possible excited state index + 10000 
                    ! if < 99 isomeric state index
                    ! ATRACK is the age of the particle/isotope
     &              ILVSEC(I), ATRACK,
     &          FIRST_MAX_ID, FIRST_MAX_E, MAX_PION_E, MAX_NEUT_E


      ELSE IF (KPART(I) .LE. -10) THEN
        CALL USRDCI(KPART(I), IONA, IONZ, IONM)
         WRITE (31,*) REC_ISOTOPE, EVENTNUM, ICODE, KPART(I), JTRACK,
     &                XSCO, YSCO, ZSCO,
     &                ETRACK, IONA, IONZ,
                      ! m < 99 is the isomeric state index
                      ! m = 99 is an excited state
     &                IONM, ATRACK,
     &          FIRST_MAX_ID, FIRST_MAX_E, MAX_PION_E, MAX_NEUT_E
      END IF
 2001 CONTINUE
* -----
      ! Now what is normally the negative particle codes 
      ! JTRACK < 0 = KHEAVY > 0
      DO 2002 I = 1, NPHEAV
        WRITE (31,*) REC_ISOTOPE, EVENTNUM, ICODE, KHEAVY(I), JTRACK,
     &               XSCO, YSCO, ZSCO,
     &               ETRACK, IBHEAV(KHEAVY(I)), ICHEAV(KHEAVY(I)),
                     ! isomeric state of the kp-type heavy particle
     &               IMHEAV(KHEAVY(I)), ATRACK,
     &          FIRST_MAX_ID, FIRST_MAX_E, MAX_PION_E, MAX_NEUT_E
 2002 CONTINUE
* ----
      ! The residual nuclei are scored here
      ! IBRES = A and ICRES = Z
      IF (ICODE .EQ. 101 .OR. ICODE .EQ. 300) THEN
         IF (IBRES .NE. 0 .AND. ICRES .GE. 2) THEN
            WRITE (31,*) REC_ISOTOPE, EVENTNUM, ICODE, 0, JTRACK,
     &                   XSCO, YSCO, ZSCO,
     &                   ETRACK, IBRES, ICRES,
                         ! residual nucleus isomeric state index
     &                   ISMRES, ATRACK,
     &          FIRST_MAX_ID, FIRST_MAX_E, MAX_PION_E, MAX_NEUT_E
         END IF
      END IF
* ----
      RETURN
*=== End of subrutine Mgdraw ==========================================*
      END

