C...  Program that hadronises a q-qbar string, constructs and outputs
C...  histogram of the masses and rapidities of hadrons produced
C     in the joining step, and hadrons produced outside of the joining
C     step.

C------------------------------------------------------------------------

C     Preamble: declarations.

C     All real arithmetic in double precision.
      IMPLICIT DOUBLE PRECISION(A-H, O-Z)
C     Three PYTHIA functions return integers.
      INTEGER PYK,PYCHGE,PYCOMP
C     The variable U will be used as a file identifier.
      INTEGER U
C     Histogram ID array.
      INTEGER :: IHI(1)

C     Link PYDATA
      EXTERNAL PYDATA

C     Commonblocks.
C     Event record.
      COMMON/PYJETS/N,NPAD,K(4000,5),P(4000,5),V(4000,5)
C     Parameters: U=User, J=Jetset, P=Pythia, I=Internal.
      COMMON/PYDAT1/MSTU(200),PARU(200),MSTJ(200),PARJ(200)
      COMMON/PYPARS/MSTP(200),PARP(200),MSTI(200),PARI(200)
C     Particle properties, flavour parameters.
      COMMON/PYDAT2/KCHG(500,4),PMAS(500,4),PARF(2000),VCKM(4,4)
C     Decay information.
      COMMON/PYDAT3/MDCY(500,3),MDME(8000,2),BRAT(8000),KFDP(8000,5)

C------------------------------------------------------------------------
C     Initialisation.
C     Define main parameters - CM energy, number of events, endpoints.
      ECM=500.000
      NEV=1000000
      NEVPRI=1
      IDQ1=1
      IDQ2=-1

C     Switch off particle decays.
      MSTJ(21)=0

C     Normalisation weighting for histogram.
      WTJ=1.0/(2*NEV*0.02)
      WTR=1.0/(2*NEV*0.2)
      
C     Initialise (default process ee->Z)
      CALL PYINIT('CMS','e+','e-',ECM)

C     Book histograms.
      CALL PYBOOK(1,'mass distribution (joining)',100,0D0,2.0D0)
      CALL PYBOOK(2,'rapidity distribution (joining)',100,-10.0D0,
     &     10.0D0)
      CALL PYBOOK(3,'mass distribution (non-joining)',100,0D0,2.0D0)
      CALL PYBOOK(4,'rapidity distribution (non-joining)',100,-10.0D0,
     &     10.0D0)
      CALL PYBOOK(5,'rapidity distribution (all)'),100,-10.0D0,10.0D0)

C     Count number of non-joining step hadrons recorded (to normalise)
      NJH=0
     
C     Event loop.
      DO 1000 IEV=1,NEV

C        Fill event record with q-qbar pair
         CALL PY2ENT(1,IDQ1,IDQ2,ECM)
C        Print event record before hadronisation.
         IF (IEV.LE.NEVPRI) CALL PYLIST(1)

C        Perform hadronisation
         CALL PYEXEC
C        Print event record after hadronisation.
         IF (IEV.LE.NEVPRI) CALL PYLIST(1)

C        Loop through particles in event.
         DO 500 IPAR=1,N
C           Skip decayed or fragmented entries.
            IF (PYK(IPAR,7).NE.1) GOTO 500
            CALL PYFILL(5,PYP(IPAR,17),1.0D0)
            IF (K(IPAR,4).EQ.1216) THEN
C              Add particle mass to histogram if it is from joining step
               CALL PYFILL(1,P(IPAR,5),1.0D0)
C              Add rapidity to histogram               
               CALL PYFILL(2,PYP(IPAR,17),1.0D0)
            ELSE
C              Add mass and rapidity for non-joining step hadrons.
               CALL PYFILL(3,P(IPAR,5),1.0D0)
               CALL PYFILL(4,PYP(IPAR,17),1.0D0)
            END IF
 500    CONTINUE
            
 1000 CONTINUE

C     Export histograms to file.
      U=1
      IHI(1)=1
      OPEN (U,FILE='masses_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

      IHI(1)=2
      OPEN (U,FILE='raps_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

      IHI(1)=3
      OPEN (U,FILE='massesnj_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

      IHI(1)=4
      OPEN (U,FILE='rapsnj_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

      IHI(1)=5
      OPEN (U,FILE='rapsall_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

C     Show histograms.
      CALL PYHIST

      END

