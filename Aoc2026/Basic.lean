open System

def System.FilePath.readLines (path : FilePath) : IO (List String) :=
  Array.toList <$> IO.FS.lines path

def System.FilePath.readAsLine (path : FilePath) : IO (List Char) :=
  String.toList <$> IO.FS.readFile path
