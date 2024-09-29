-- Run with `lean --run Hello.lean`
def main : IO Unit := IO.println "Hello, world!"

#eval 3 + 4

#eval String.append (String.append "A" "B") "C"

#eval if 3 == 3 then 5 else 7

def multiply (a: Nat) (b: Nat) := a * b

#eval multiply 3 4
