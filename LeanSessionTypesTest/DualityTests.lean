-- Tests für Dualitätsbeweise
import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality

open SessionType
open MsgType

--#eval isDual (Send Int Eps) (Recv Int Eps)
--#eval isDual (Send Int Eps) (Recv Bool Eps)

-- Tests
def sessType1 : SessionType := Send MsgType.INT (Recv MsgType.INT Eps)
--def sessType2 := generateDual sessType1
--def dualityCheck := isDual sessType1 sessType2
--#eval sessType2
--#eval dualityCheck -- sollte true sein, wenn die Dualität korrekt implementiert ist
