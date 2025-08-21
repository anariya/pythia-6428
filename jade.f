C...A simple program, illustrating hadronization of a q-qbar string. 

C-----------------------------------------------------------------

C...Preamble: declarations.
 
C...All real arithmetic in double precision.
      IMPLICIT DOUBLE PRECISION(A-H, O-Z)
C...Three Pythia functions return integers, so need declaring.
      INTEGER PYK,PYCHGE,PYCOMP
C...  The variable U will be used as a file identifier.
      INTEGER U

C...EXTERNAL statement links PYDATA on most machines.
      EXTERNAL PYDATA

C...Commonblocks.
C...The event record.
      COMMON/PYJETS/N,NPAD,K(4000,5),P(4000,5),V(4000,5)
C...Parameters: U=User, J=Jetset (fragmentation), P=Pythia (pp), I=Internal.
      COMMON/PYDAT1/MSTU(200),PARU(200),MSTJ(200),PARJ(200)
      COMMON/PYPARS/MSTP(200),PARP(200),MSTI(200),PARI(200)
C...Particle properties + some flavour parameters.
      COMMON/PYDAT2/KCHG(500,4),PMAS(500,4),PARF(2000),VCKM(4,4)
C...Decay information.
      COMMON/PYDAT3/MDCY(500,3),MDME(8000,2),BRAT(8000),KFDP(8000,5)
C...

C-----------------------------------------------------------------

C...  First section: initialization.
 
C...  Main parameters of run: c.m. energy, number of events, and endpoint
C...  flavours      
      ECM    = 500.000
      NEV    = 5000000
      NEVPRI = 1
      IDQ1   = 1
      IDQ2   =-1
      WTEV   = 1D0/NEV
      
C...  Switch off particle decays (so we only look at primary hadrons).       
      MSTJ(21) = 0

C...  Fragmentation parameters.
      PARJ(21) = 0.36           ! sigmaPT
      PARJ(41) = 0.3            ! aLund
      PARJ(42) = 0.58           ! bLund
      PARJ(45) = 0.5            ! aExtraDiquark
C...  Jet joining parameters.
      PARJ(33) = 0.8            ! Stopping mass
      PARJ(36) = 2.0            ! final q pair mass dep.
      PARJ(37) = 0.2            ! Smearing of stopping point energy.
      
C...  Initialize (for default process ee->Z). 
      CALL PYINIT('CMS','e+','e-',ECM)

C...Book histogram(s).
      CALL PYBOOK(1,'rapidity distribution',100,-10D0,10.0D0)
      WTRAP = 100/20D0*WTEV

C...Event-generation loop.      
      DO 1000 IEV=1,NEV

C...  Fill event record with a colour-connected q-qbar pair, starting
C...  from entry 1 (since Fortran arrays start from 1).          
         CALL PY2ENT( 1, IDQ1, IDQ2, ECM)
C...  Print what the event record looks like before hadronization.  
         IF (IEV.LE.NEVPRI) CALL PYLIST(2)

C...  Perform hadronization
         CALL PYEXEC
C...  Print what the event record looks like after hadronization.   
         IF (IEV.LE.NEVPRI) CALL PYLIST(2)

C...  Loop through event record to plot dN/dy. 
         DO 500 I=1,N

C...  Skip entries that are decayed/fragmented.
            IF ( PYK(I, 7).NE.1 ) GOTO 500
C...  Rapidity. 
            RAP = PYP(I, 17)
C...  Fill histogram.
            CALL PYFILL( 1, RAP, WTRAP )
            
 500     CONTINUE
         
 1000 CONTINUE

C...  Export histograms to file.
      OPEN (U, FILE="rapidityplot_64.csv", STATUS="NEW")
      CALL PYDUMP(3, U, 0)
      CLOSE (U)

C...  Output histograms.
      CALL PYHIST

      END
