module Neo.New (
  handle,
  Error (..),
  ProjectName (..),
  NewOptions (..),
) where

import Array qualified
import Directory qualified
import File qualified
import Maybe qualified
import Neo.Core
import Neo.New.Templates.MainModule qualified as MainModule
import Neo.New.Templates.NeoJson qualified as NeoJson
import Path qualified
import Task qualified
import Text qualified
import Subprocess qualified
import Console qualified
import Task (when)


newtype ProjectName = ProjectName Text
  deriving (Show, Eq, Ord)


data NewOptions = NewOptions
  { projectName :: ProjectName
  , noGit :: Bool
  }
  deriving (Show, Eq, Ord)


data Error
  = CabalFileError
  | CustomError Text
  deriving (Show)


handle :: NewOptions -> Task Error Unit
handle options = do
  let (ProjectName projectName) = options.projectName
  let kebabName = Text.toKebabCase projectName
  let projectDir =
        kebabName
          |> Text.toLower
          |> Path.fromText
          |> Maybe.getOrDie -- TODO: Handle this better
  let srcDir =
        Array.fromLinkedList [projectDir, "src"]
          |> Path.joinPaths

  let moduleName =
        projectName
          |> Text.toPascalCase
  let moduleFileName =
        [fmt|#{moduleName}.hs|]
          |> Path.fromText
          |> Maybe.getOrDie -- TODO: Handle this better
  let moduleFilePath =
        Array.fromLinkedList [srcDir, moduleFileName]
          |> Path.joinPaths
  let configFileName = [path|neo.json|]
  let configFilePath =
        Array.fromLinkedList [projectDir, configFileName]
          |> Path.joinPaths

  Directory.create projectDir
    |> Task.mapError (\_ -> [fmt|Could not create directory #{Path.toText projectDir}|] |> CustomError)

  File.writeText configFilePath (NeoJson.template kebabName)
    |> Task.mapError (\_ -> CustomError "Could not write config file")

  Directory.create srcDir
    |> Task.mapError (\_ -> [fmt|Could not create directory #{Path.toText srcDir}|] |> CustomError)

  File.writeText moduleFilePath (MainModule.template moduleName)
    |> Task.mapError (\_ -> CustomError "Could not write module file")

  -- Initialize Git repository if --no-git is not specified
  when (not options.noGit) (initializeGit projectDir)

  print
    [fmt|Created project #{projectName} at ./#{Path.toText projectDir}

To build your project:
  cd #{Path.toText projectDir}
  neo build

To run your project:
  cd #{Path.toText projectDir}
  neo run
|]


-- Initialize Git repository in the project directory
initializeGit :: Path -> Task Error Unit
initializeGit projectDir = do
  -- Check if git is available
  gitResult <- Subprocess.open "which" (Array.fromLinkedList ["git"]) projectDir
    |> Task.mapError (\_ -> CustomError "Failed to check if git is available")
  
  if gitResult.exitCode /= 0
    then do
      Console.print "⚠️  Git is not installed; skipping repository initialization."
      Task.yield ()
    else do
      -- Initialize git repository
      initResult <- Subprocess.open "git" (Array.fromLinkedList ["init"]) projectDir
        |> Task.mapError (\_ -> CustomError "Failed to initialize git repository")
      
      if initResult.exitCode /= 0
        then do
          Console.print "⚠️  Failed to initialize git repository; continuing without git."
          Task.yield ()
        else do
          -- Create .gitignore file
          let gitignoreContent = gitignoreTemplate
          let gitignorePath = Array.fromLinkedList [projectDir, [path|.gitignore|]] |> Path.joinPaths
          File.writeText gitignorePath gitignoreContent
            |> Task.mapError (\_ -> CustomError "Failed to create .gitignore file")
          
          -- Add all files
          addResult <- Subprocess.open "git" (Array.fromLinkedList ["add", "."]) projectDir
            |> Task.mapError (\_ -> CustomError "Failed to add files to git")
          
          if addResult.exitCode /= 0
            then do
              Console.print "⚠️  Failed to add files to git; continuing without git."
              Task.yield ()
            else do
              -- Commit initial files
              commitResult <- Subprocess.open "git" (Array.fromLinkedList ["commit", "-m", "Initial NeoHaskell project"]) projectDir
                |> Task.mapError (\_ -> CustomError "Failed to commit initial files")
              
              if commitResult.exitCode /= 0
                then do
                  Console.print "⚠️  Failed to commit initial files; continuing without git."
                  Task.yield ()
                else do
                  Console.print "✅ Git repository initialized successfully."
                  Task.yield ()


-- Gitignore template content
gitignoreTemplate :: Text
gitignoreTemplate = [fmt|
# NeoHaskell build outputs
.neo/
dist/
build/

# IDE
.idea/
*.swp
*.swo

# OS
.DS_Store
Thumbs.db
|]
