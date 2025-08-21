C...  Program that hadronises a q-qbar string, constructs and outputs
C...  histogram of the remaining string energy used in the joining step.
C...  W_rem values are those that were not vetoed.
C...  Also counts number of vetoes.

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
C     WREM for histogram.
      COMMON/JADE/WREM,NVETO,JID1,JID2

C------------------------------------------------------------------------
C     Initialisation.
C     Define main parameters - CM energy, number of events, endpoints.
      ECM=500.000
      NEV=1000000
      NEVPRI=1
      IDQ1=1
      IDQ2=-1

C     Weight for each WREM, so that histogram is a probability density.
      SF=10.0/NEV
C     Similar weight for each NVETO.
      SF2=1.0/NEV

C     Switch off particle decays.
      MSTJ(21)=0

C     TODO: Change fragmentation parameters if desired.

C     Initialise (default process ee->Z)
      CALL PYINIT('CMS','e+','e-',ECM)

C     Book histograms.
      CALL PYBOOK(1,'wrem distribution',50,0D0,5.0D0)
      CALL PYBOOK(2,'number of vetos distribution',20,0D0,19D0)
      CALL PYBOOK(3,'wrem distribution (pre-veto)',50,0D0,5.0D0)

C     Event loop.
      DO 1000 IEV=1,NEV

C     Fill event record with q-qbar pair
      CALL PY2ENT(1,IDQ1,IDQ2,ECM)
C     Print event record before hadronisation.
      IF (IEV.LE.NEVPRI) CALL PYLIST(1)

C     Perform hadronisation
      CALL PYEXEC
C     Print event record after hadronisation.
      IF (IEV.LE.NEVPRI) CALL PYLIST(1)

C     Fill histogram with WREM and NVETO from this event.
      CALL PYFILL(1,WREM,SF)
      CALL PYFILL(2,DBLE(NVETO),SF2)

 1000 CONTINUE
      
C     Export histograms to file.
      U=1
      IHI(1)=1
      OPEN (U,FILE='wrem_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)
      IHI(1)=2
      OPEN (U,FILE='nveto_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)
      IHI(1)=3
      OPEN (U,FILE='wrem_pre_64.csv',STATUS='NEW')
      CALL PYDUMP(3,U,1,IHI)
      CLOSE (U)

C     Show histograms.
      CALL PYHIST

      END
