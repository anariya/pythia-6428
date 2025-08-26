C     Program that produces plots of rapidity spacings (delta y) for
C     primary hadrons produced in q-qbar hadronisation.

C     Author: Jade Abidi
C     Created: 26/08/2025

C-----------------------------------------------------------------------

C     Preamble: declarations.

C     All real arithmetic in double precision.
      IMPLICIT DOUBLE PRECISION(A-H, O-Z)
C     Three PYTHIA functions return integers.
      INTEGER PYK,PYCHGE,PYCOMP
C     The variable U will be used as a file identifier.
      INTEGER U
C     Histogram ID array.
      INTEGER :: IHI(1)
C     Indices of primary hadrons.
      INTEGER :: IPRI(1000)
C     Number of primary hadrons.
      INTEGER NPRI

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

C     Initialise (default process ee->Z)
      CALL PYINIT('CMS','e+','e-',ECM)

C     Book histograms.
      CALL PYBOOK(1,'delta y (endpoints)',100,0D0,5.0D0)
      CALL PYBOOK(2,'delta y (joining)',100,0D0,5.0D0)
      CALL PYBOOK(3,'delta y (next to join)',100,0D0,5.0D0)
      CALL PYBOOK(4,'delta y (regular)',100,0D0,5.0D0)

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

C        Get indices of primary hadrons in event.
         NPRI=0
         DO 100 IPAR=1,N
C           Skip decayed/fragmented entries.
            IF (PYK(IPAR,7).NE.1) GOTO 100
            NPRI=NPRI+1
            IPRI(NPRI)=IPAR
 100     CONTINUE
         
C        Loop through primary hadrons.
         DO 500 IPAR=1,NPRI-1
C           Determine rapidity spacing.
            DELTAY=ABS(PYP(IPRI(IPAR),17)-PYP(IPRI(IPAR+1),17))
C           Fill appropriate histogram.
            IF ((K(IPRI(IPAR),4).EQ.1216).AND.
     &           (K(IPRI(IPAR+1),4).EQ.1216)) THEN
C              Joining step.
               CALL PYFILL(2,DELTAY,1.0D0)
            ELSE IF (IPAR.EQ.1) THEN
C              First hadron.
               CALL PYFILL(1,DELTAY,1.0D0)
            ELSE IF (IPAR.EQ.NPRI-1) THEN
C              Last hadron.
               CALL PYFILL(1,DELTAY,1.0D0)
            ELSE IF ((IPAR.LE.NPRI-2).AND.(K(IPRI(IPAR+1),4).EQ.1216)
     &              .AND.(K(IPRI(IPAR+2),4).EQ.1216)) THEN
C              Before joining step.
               CALL PYFILL(3,DELTAY,1.0D0)
            ELSE IF ((IPAR.GE.3).AND.(K(IPRI(IPAR-1),4).EQ.1216).AND.
     &              (K(IPRI(IPAR-2),4).EQ.1216)) THEN
C              After joining step.
               CALL PYFILL(3,DELTAY,1.0D0)
            ELSE
               CALL PYFILL(4,DELTAY,1.0D0)
            END IF
 500    CONTINUE
            
 1000 CONTINUE

C     Export histograms to file.
      U=1
      IHI(1)=1
      OPEN (U,FILE='dy_endpoints_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

      IHI(1)=2
      OPEN (U,FILE='dy_joining_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

      IHI(1)=3
      OPEN (U,FILE='dy_nextToJoin_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

      IHI(1)=4
      OPEN (U,FILE='dy_regular_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

C     Show histograms.
      CALL PYHIST

      END

