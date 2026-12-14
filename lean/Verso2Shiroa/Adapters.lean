import Verso2Shiroa.Adapter
import Verso2Shiroa.Adapters.FPLean
import Verso2Shiroa.Adapters.TPiL

namespace Verso2Shiroa

/-- Built-in book adapters, tried in order before falling back to `genericStructuralAdapter`. -/
def defaultAdapters : List Adapter :=
  [ Adapters.tpilAdapter
  , Adapters.fpLeanAdapter
  , genericStructuralAdapter
  ]

end Verso2Shiroa
