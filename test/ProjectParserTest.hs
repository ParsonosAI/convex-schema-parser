module ProjectParserTest (tests) where

import Control.Exception (bracket)
import qualified Convex.Action.Parser as Action
import qualified Convex.Parser as Parser
import qualified Convex.Schema.Parser as Schema
import Data.List (isInfixOf)
import System.Directory (createDirectory, createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import Test.HUnit

schema :: String
schema = "export default defineSchema({ users: defineTable({ name: v.string() }) });"

api :: String -> String
api separator =
  "declare const fullApi: ApiFromModules<{\n"
    ++ "schema: typeof schema" ++ separator ++ "\n"
    ++ "\"admin/actions\": typeof admin_actions" ++ separator ++ "\n"
    ++ "other: typeof other" ++ separator ++ "\n}>" ++ separator

action :: String
action = "export declare const getName: import(\"convex/server\").RegisteredQuery<\"public\", {}, Promise<string>>;"

malformedAction :: String
malformedAction = "export declare const broken: import(\"convex/server\").RegisteredQuery<\"public\", {}, >;"

contents :: [(String, String)]
contents = [("admin/actions", action), ("other", action)]

assertFunctions :: Either String Parser.ParsedProject -> Assertion
assertFunctions result = case result of
  Left err -> assertFailure err
  Right project -> Parser.ppFunctions project @?=
    [ Action.ConvexFunction "getName" "admin/actions" Action.Query [] Schema.VString,
      Action.ConvexFunction "getName" "other" Action.Query [] Schema.VString
    ]

assertError :: String -> Either String Parser.ParsedProject -> Assertion
assertError path result = case result of
  Left err -> assertBool ("Expected path " ++ show path ++ " in: " ++ err) (path `isInfixOf` err)
  Right project -> assertFailure ("Expected failure, got partial project: " ++ show project)

withProject :: (FilePath -> IO a) -> IO a
withProject = bracket acquire removeDirectoryRecursive
  where
    acquire = do
      temp <- getTemporaryDirectory
      (path, handle) <- openTempFile temp "convex-project-test"
      hClose handle
      removeFile path
      createDirectory path
      return path

putFile :: FilePath -> String -> IO ()
putFile path content = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path content

fixture :: FilePath -> String -> IO ()
fixture root separator = do
  putFile (root </> "schema.ts") schema
  putFile (root </> "_generated" </> "api.d.ts") (api separator)
  putFile (root </> "admin" </> "actions.d.ts") action
  putFile (root </> "other.d.ts") action

tests :: Test
tests = "Project parsing fails closed" ~: TestList
  [ TestList
      [ ("contents preserve callable functions (separator " ++ show separator ++ ")") ~: TestCase
          (Parser.parseProjectFromContents schema (api separator) contents >>= assertFunctions)
      | separator <- [";", ""]
      ],
    "malformed API is not an empty project" ~: TestCase
      (Parser.parseProjectFromContents schema "not an API declaration" contents >>= assertError "_generated/api.d.ts"),
    "missing content after a valid module fails the whole project" ~: TestCase
      (Parser.parseProjectFromContents schema (api "") [("admin/actions", action)] >>= assertError "other.d.ts"),
    "action parse error after a valid module fails the whole project" ~: TestCase
      (Parser.parseProjectFromContents schema (api "") [("admin/actions", action), ("other", malformedAction)] >>= assertError "other.d.ts"),
    "unparsed module suffix is an error" ~: TestCase
      (Parser.parseProjectFromContents schema (api "") [("admin/actions", action), ("other", action ++ "\nunsupported declaration")] >>= assertError "other.d.ts"),
    "an empty API is a valid empty project" ~: TestCase (do
      result <- Parser.parseProjectFromContents schema "declare const fullApi: ApiFromModules<{}>;" []
      case result of
        Left err -> assertFailure err
        Right project -> Parser.ppFunctions project @?= []),
    TestList
      [ ("disk preserves callable functions (separator " ++ show separator ++ ")") ~: TestCase
          (withProject $ \root -> do
            fixture root separator
            Parser.parseProject (root </> "schema.ts") root >>= assertFunctions)
      | separator <- [";", ""]
      ],
    "disk malformed API includes its full path" ~: TestCase (withProject $ \root -> do
      fixture root ""
      let path = root </> "_generated" </> "api.d.ts"
      putFile path "declare const fullApi: ApiFromModules<{ other: typeof }>"
      Parser.parseProject (root </> "schema.ts") root >>= assertError path),
    "disk missing module returns Left with full path" ~: TestCase (withProject $ \root -> do
      fixture root ""
      let path = root </> "other.d.ts"
      removeFile path
      Parser.parseProject (root </> "schema.ts") root >>= assertError path),
    "disk action parse error includes its full path" ~: TestCase (withProject $ \root -> do
      fixture root ""
      let path = root </> "other.d.ts"
      putFile path malformedAction
      Parser.parseProject (root </> "schema.ts") root >>= assertError path),
    "disk missing API returns Left with full path" ~: TestCase (withProject $ \root -> do
      putFile (root </> "schema.ts") schema
      Parser.parseProject (root </> "schema.ts") root >>= assertError (root </> "_generated" </> "api.d.ts")),
    "disk missing schema returns Left with full path" ~: TestCase (withProject $ \root -> do
      Parser.parseProject (root </> "schema.ts") root >>= assertError (root </> "schema.ts"))
  ]
