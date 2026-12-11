import ProtogaLattice.Implementation.Export.Circuits.MemoryPackageVectors

open Lean ProtogaLattice ProtogaLattice.Exec ProtogaLattice.Exec.Circuit
open ProtogaLattice.Exec.Memory ProtogaLattice.Protocols.Memory
open ProtogaLattice.Export.MemoryPackage

/-- The interleaving prover uses one block per segment and carries 37 application words. -/
def main (args : List String) : IO UInt32 := do
  let dir :: raw := args | throw (IO.userError "usage: interleaving-package DIR R MU B_OPS N S_MAX")
  let some [r, μ, ops, n, sMax] := raw.mapM String.toNat?
    | throw (IO.userError "expected five natural numbers after DIR")
  unless r < 32 && μ < 32 && n > 0 && ops > 0 && sMax > 0 && n * sMax ≤ 64 do
    throw (IO.userError "invalid memory dimensions")
  let p := Geometry.ofCounts r μ ops n sMax
  unless p.n * p.bScan = p.cells && p.bScan > 0 && p.wTs ≤ 31 &&
      p.sMax * p.n * p.bOps < 2 ^ p.wTs && p.cells < fieldModulus &&
      p.bOps * p.opWidth < fieldModulus && p.bScan * p.scanWidth < fieldModulus &&
      p.FitsWord Params.v1Modulus && p.Secure Params.v1Modulus do
    throw (IO.userError "geometry fails the pinned memory setup checks")
  let status ← emitNamed "interleaving" p (freeApp p 37 (by decide)) n dir
  if status != 0 then return status
  let path := System.FilePath.mk dir / "memory_interleaving.json"
  let manifest ← IO.ofExcept (Json.parse (← IO.FS.readFile path))
  let theorems ← IO.ofExcept (manifest.getObjValAs? (Array String) "theorems")
  -- memoryWasmBits certifies the named profiles, including only the default interleaving geometry.
  let general := theorems.filter (· != "ProtogaLattice.Tests.ExecMemory.memoryWasmBits")
  IO.FS.writeFile path ((manifest.setObjVal! "theorems" (toJson general)).pretty ++ "\n")
  return 0
