/-!

import LeanSessionTypes.BasicTypes

def dual : SessionType → SessionType
| SessionType.send a r   => SessionType.recv a (dual r)
| SessionType.recv a r   => SessionType.send a (dual r)
| SessionType.eps        => SessionType.eps
| SessionType.choice r s => SessionType.offer (dual r) (dual s)
| SessionType.offer r s  => SessionType.choice (dual r) (dual s)
| SessionType.rec r      => SessionType.rec (dual r)
| SessionType.var n      => SessionType.var n

-/
