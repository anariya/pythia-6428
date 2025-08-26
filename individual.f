C     Pythia 6.4 script to generate individual rapidity plots dn/dy of
C     primary hadrons produced in q-qbar hadronisation, including
C     plots without the joining step & only including the joining step.
C     Author: Jade Abidi
C     Created: 22/08/2025
 
C=======================================================================

C     Declarations.

C     Real arithmetic in double precision.
      IMPLICIT DOUBLE PRECISION(A-H, O-Z)
C     PYTHIA integer functions.
      INTEGER PYK,PYCHGE,PYCOMP
C     File identifier and histogram array.
      INTEGER U
      INTEGER :: IHI(17)

C     Link PYDATA.
      EXTERNAL PYDATA

C     Common blocks.
C     Event record.
      COMMON/PYJETS/N,NPAD,K(4000,5),P(4000,5),V(4000,5)
C     Parameters.
      COMMON/PYDAT1/MSTU(200),PARU(200),MSTJ(200),PARJ(200)
      COMMON/PYPARS/MSTP(200),PARP(200),MSTI(200),PARI(200)
C     Particle properties, flavour parameters.
      COMMON/PYDAT2/KCHG(500,4),PMAS(500,4),PARF(2000),VCKM(4,4)
C     Decay information.
      COMMON/PYDAT3/MDCY(500,3),MDME(8000,2),BRAT(8000),KFDP(8000,5)

C=======================================================================
C     Initialisation.
C     Define main parameters - CM energy, number of events, endpoints.
      ECM=500.000
      NEV=1000000
      NEVPRI=1
      IDQ1=1
      IDQ2=-1
      NHAD=17

C     Switch off particle decays.
      MSTJ(21)=0

C     Initialise (ee->Z)
      CALL PYINIT('CMS','e+','e-',ECM)

C     Book all histograms.
      DO 100 IHIST=1,NHAD
         IHI(IHIST)=IHIST
         CALL PYBOOK(IHIST,'hadron rapidity distribution',100,-10.0D0,
     1        10.0D0)
 100  CONTINUE

C     Event loop.
      DO 1000 IEV=1,NEV

C        Create q-qbar pair.
         CALL PY2ENT(1,IDQ1,IDQ2,ECM)
C        Print event record pre-hadronisation.
         IF (IEV.LE.NEVPRI) CALL PYLIST(1)
C        Hadronisation.
         CALL PYEXEC
C        Print event record after hadronisation.
         IF (IEV.LE.NEVPRI) CALL PYLIST(1)

C        Check that NHAD=17 hadrons were produced in this event.
         
 1000 CONTINUE

C     Show histograms.
      CALL PYHIST

      END
      

   
