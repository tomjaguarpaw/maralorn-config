module Main where

import Relude
import Relude.Unsafe (fromJust)
import System.Directory.OsPath (listDirectory)
import System.FileLock (SharedExclusive (..), withFileLock)
import System.OsPath (OsPath, decodeUtf, osp, (</>))
import System.Process.Typed (byteStringInput, proc, runProcess_, setStdin)
import System.Which (staticWhich)
import Vikunja

lockFile, mailDir, outBox, inBox ∷ OsPath
lockFile = [osp|/home/maralorn/Maildir/.vikunja-lock|]
mailDir = [osp|/home/maralorn/Maildir/hera|]
inBox = mailDir </> [osp|Move/todo|]
outBox = mailDir </> [osp|Archiv/unsortiert|]

unsafeToString ∷ OsPath → FilePath
unsafeToString = fromJust . decodeUtf

main ∷ IO ()
main = withFileLock (unsafeToString lockFile) Exclusive \_ → do
  let dirPath = inBox </> [osp|cur|]
  opts ← defaultOptions
  files ← listDirectory dirPath
  forM_ files \filename → do
    let filepath = unsafeToString $ dirPath </> filename
    mailTask filepath >>= createTask opts
    runProcess_ $
      setStdin (byteStringInput (encodeUtf8 filepath)) $
        proc $(staticWhich "mrefile") [unsafeToString outBox]
