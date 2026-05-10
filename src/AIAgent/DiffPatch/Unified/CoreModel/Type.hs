{-# LANGUAGE TemplateHaskell #-}

-- | CoreModel layer: all domain types for unified diff/patch operations.
-- This module has no IO and no dependencies beyond base, text, lens, and data-default.
module AIAgent.DiffPatch.Unified.CoreModel.Type where

import Data.Text (Text, empty)
import qualified Data.Text as T
import Control.Lens
import Data.Default

-- AppContext imports
import Control.Monad.Reader
import Control.Monad.Except

-- | Classification of a diff line.
data LineType
  = Context  -- ^ line present in both old and new (unchanged)
  | Added    -- ^ line present only in new
  | Removed  -- ^ line present only in old
  deriving (Show, Eq)

-- | A single line in a diff hunk, with its type and content.
data Line = Line
  { _typeLine    :: LineType
  , _contentLine :: Text     -- ^ line content without trailing newline
  } deriving (Show, Eq)

makeLenses ''Line

-- | A hunk represents one contiguous block of changes in unified diff format.
-- Corresponds to a single "@@ -old_start,old_count +new_start,new_count @@" section.
data Hunk = Hunk
  { _oldStartHunk :: Int    -- ^ 1-based start line in the old file
  , _oldCountHunk :: Int    -- ^ number of lines from the old file
  , _newStartHunk :: Int    -- ^ 1-based start line in the new file
  , _newCountHunk :: Int    -- ^ number of lines in the new file
  , _linesHunk    :: [Line] -- ^ context, added, and removed lines
  } deriving (Show, Eq)

makeLenses ''Hunk

-- | Optional file header from "--- ..." and "+++ ..." lines.
-- When _headerPatch is Nothing, the patch uses the bare "@@ ... @@" format.
data FileHeader = FileHeader
  { _oldPathFileHeader :: Text  -- ^ content of the "--- ..." line (after the prefix)
  , _newPathFileHeader :: Text  -- ^ content of the "+++ ..." line (after the prefix)
  } deriving (Show, Eq)

makeLenses ''FileHeader

-- | A complete patch: an optional file header followed by one or more hunks.
data Patch = Patch
  { _headerPatch :: Maybe FileHeader  -- ^ Nothing means header-less format
  , _hunksPatch  :: [Hunk]
  } deriving (Show, Eq)

makeLenses ''Patch

-- | Error that can occur when applying a patch.
data PatchError
  = HunkMismatch Int Text  -- ^ line number and the expected line content
  | InvalidPatch Text      -- ^ any other failure, including parse errors
  deriving (Show, Eq)

-- | Options controlling diff generation.
data DiffOptions = DiffOptions
  { _contextLinesDiffOptions :: Int  -- ^ number of unchanged context lines around each hunk (default: 3)
  } deriving (Show, Eq)

makeLenses ''DiffOptions

-- | Default options for diff generation.
--
-- '_contextLinesDiffOptions' is set to 3, following the GNU diff \'-u\' option default
-- and the POSIX unified format specification.  Three context lines have been
-- the industry-standard default since the introduction of the unified format:
-- they provide enough surrounding context for patch to locate the correct
-- application site without inflating patch size unnecessarily.
-- GNU diff, git diff, and most Unix diff implementations all default to 3.
instance Default DiffOptions where
  def = DiffOptions { _contextLinesDiffOptions = 3 }

-- | An element of the edit script produced by the Myers diff algorithm.
data Edit
  = Keep   Text  -- ^ line present in both old and new (unchanged)
  | Delete Text  -- ^ line present only in old
  | Insert Text  -- ^ line present only in new
  deriving (Show, Eq)

-- | The original (before-change) file for diff/patch operations.
-- '_pathOriginalFile' is Nothing when the text is used purely in-memory.
data OriginalFile = OriginalFile
  { _pathOriginalFile    :: Maybe Text  -- ^ absolute or relative path; Nothing for in-memory use
  , _contentOriginalFile :: Text        -- ^ full text content of the file
  } deriving (Show, Eq)

makeLenses ''OriginalFile

instance Default OriginalFile where
  def = OriginalFile
    { _pathOriginalFile    = Nothing
    , _contentOriginalFile = empty
    }

-- | The modified (after-change) file produced by a diff or patch operation.
-- '_pathModifiedFile' is Nothing when the text is used purely in-memory.
data ModifiedFile = ModifiedFile
  { _pathModifiedFile    :: Maybe Text  -- ^ same as OriginalFile path in patch operations
  , _contentModifiedFile :: Text        -- ^ full text content after modification
  } deriving (Show, Eq)

makeLenses ''ModifiedFile

instance Default ModifiedFile where
  def = ModifiedFile
    { _pathModifiedFile    = Nothing
    , _contentModifiedFile = empty
    }

-- | A function record bundling file I/O operations for dependency injection.
-- Grouping read and write together forms a meaningful abstraction unit:
-- a single record represents "the ability to do file I/O",
-- which can be swapped out for testing or alternative output targets (e.g. stdout).
-- The Default instance is defined in Interface/FileIO.hs to avoid pulling
-- IO implementations into the CoreModel layer.
data IOFunc = IOFunc
  { _readIOFunc  :: FilePath -> IO T.Text
    -- ^ Read a file and return its content as UTF-8 / LF-normalised Text.
  , _writeIOFunc :: FilePath -> T.Text -> IO ()
    -- ^ Write Text to a file (restoring original line endings) or to stdout.
  }

makeLenses ''IOFunc

-- | Application configuration data held in the monad-transformer stack.
-- Carries the injected IOFunc so that ProjectedContext functions can perform
-- file I/O without depending on a concrete implementation.
-- The Default instance is defined in Interface/FileIO.hs alongside IOFunc's Default.
data AppData = AppData
  { _ioFuncAppData :: IOFunc
  }

makeLenses ''AppData

-- | The application context stack.
-- ReaderT carries AppData (injected IOFunc) for configuration management.
-- ExceptT captures IO exceptions and domain errors as String.
type AppContext a = ReaderT AppData (ExceptT String IO) a
