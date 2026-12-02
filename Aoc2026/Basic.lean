open System

def System.FilePath.parseLines {α : Type} (f : String → α) (path : FilePath)
    : IO (Array α) :=
  Functor.map f <$> IO.FS.lines path

def System.FilePath.readAsLine (path : FilePath) : IO (List Char) :=
  String.toList <$> IO.FS.readFile path
