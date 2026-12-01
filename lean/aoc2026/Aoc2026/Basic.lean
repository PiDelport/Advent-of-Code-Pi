def basePath := "../../inputs/2026"

def readInputLines filename :=
  Array.toList <$> IO.FS.lines (basePath / filename)

#eval readInputLines "day-01-example.txt"

def parseInputNat filename :=
  List.map String.toNat! <$> readInputLines filename

#eval parseInputNat "day-01-example.txt"
