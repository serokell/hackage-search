{-# LANGUAGE OverloadedStrings, ApplicativeDo, NamedFieldPuns #-}

import Control.Applicative
import System.Process
import System.FilePath
import System.Environment
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import qualified Options.Applicative as Opt

data Config = Config { srcDir :: FilePath, outFile :: FilePath, rev :: String }

configOptP :: Opt.Parser Config
configOptP = do
  srcDir <- Opt.strOption (Opt.long "src" <> Opt.metavar "PATH")
  outFile <- Opt.strOption (Opt.long "out" <> Opt.metavar "PATH")
  rev <- Opt.strOption (Opt.long "rev" <> Opt.metavar "COMMIT" <> Opt.value "dev")
  pure Config{srcDir, outFile, rev}

main :: IO ()
main = do
  Config{srcDir, outFile, rev} <-
    Opt.execParser $
      Opt.info (configOptP <**> Opt.helper)
        (Opt.fullDesc <> Opt.header "Build the Hackage Search Front End")
  callProcess "tsc"
    [ "--alwaysStrict", "-p", srcDir,
      "--outFile", "all.js" ]
  js_out <-
    readProcess "closure-compiler"
      [ "--language_in", "ECMASCRIPT_2021",
        "all.js" ]
      ""
  css_out <-
    readProcess "sass"
      [ "--style", "compressed",
        srcDir </> "main.scss" ]
      ""
  html_src <- Text.readFile (srcDir </> "index.html")
  let html_out =
        insert_css (Text.pack css_out) $
        insert_js (Text.pack js_out) $
        insert_rev (Text.pack rev) $
        html_src
  Text.writeFile outFile html_out

insert_css css = Text.replace "<style></style>" ("<style>" <> css <> "</style>")
insert_js js = Text.replace "<script></script>" ("<script>" <> js <> "</script>")
insert_rev rev = Text.replace "<code id=\"rev\"></code>" ("<code id=\"rev\">" <> rev <> "</code>")
