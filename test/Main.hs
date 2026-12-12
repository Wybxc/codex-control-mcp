module Main (main) where

import Bridge (BridgeSnapshot (..))
import Control.Concurrent (yield)
import Control.Concurrent.Async (Async, asyncThreadId, cancel, mapConcurrently, wait, waitCatch, withAsync)
import Control.Concurrent.STM hiding (check)
import Control.Monad (forM_, replicateM, void)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Documentation as Docs
import qualified EventsTests
import GHC.Conc (BlockReason (BlockedOnSTM), ThreadStatus (ThreadBlocked), threadStatus)
import JsonRpc
import Rpc
import Schema
import SchemaDocument
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.IO (hFlush)
import System.Process (StdStream (CreatePipe), proc, readProcessWithExitCode,
                       env, readCreateProcessWithExitCode, std_err, std_in, std_out, withCreateProcess)
import System.Timeout (timeout)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty hiding (after)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import qualified Test.Tasty.QuickCheck as QC
import qualified TurnControl as TurnControl
import qualified TurnObserver as Turn
import qualified WebhookHttpsTests

main :: IO ()
main = WebhookHttpsTests.fixtureTest >>= \loopback -> defaultMain (testGroup "bridge" (tests ++ loopback))

tests :: [TestTree]
tests =
  [ EventsTests.tests
  , testCase "legacy CLI permission options are rejected" testLegacyOptions
  , testGroup "MCP documentation"
      [ testCase "starting, offline, and empty catalogs have honest help" testHelpStates
      , testCase "exact batch help shares links and reports compatibility" testHelpBatch
      , localTest "stdio initialize, discovery, and help work without a daemon" testMcpDocumentation
      , localTest "private webhook grants require Events and explicit valid flags under env -i" testWebhookConfig
      ]
  , testGroup "schema and codec"
      [ testCase "closed local, cross-file and mutually recursive references" testReferences
      , testCase "reject malformed constraints, unresolved references and name collisions" testFailures
      , testCase "recursive validation reports resource exhaustion" testBudget
      , testCase "fixed control catalog degrades locally" testControlCatalog
      , testCase "empty catalog reports its status without treating absence as incompatibility" testEmptyCatalog
      , testCase "tool interface comparison ignores diagnostic-only changes" testToolInterface
      , testCase "Codex 0.175.0 generated schemas compile offline" testGeneratedSchemas
      , testCase "restricted calls require present object parameters" testPresence
      , testCase "audited controls accept ordinary settings and reject overrides" testControlFields
      , testCase "goal tools cannot claim human provenance" testGoalProvenance
      , testCase "contradictory schemas survive both parameter representations" testContradiction
      , testCase "rendering retains upstream and boundary conjuncts" testConjunction
      , testCase "compact object keeps declarations, required fields, and extra schemas" testCompactObject
      , testCase "tagged input compaction retains overlapping oneOf constraints" testOverlappingInput
      , testCase "argument errors describe the repair and redact caller input" testArgumentDiagnostics
      , testCase "compatibility checks keep satisfiable alternatives" testConservativeCompatibility
      , testCase "request IDs use supported Codex representations" testRequestIds
      , QC.testProperty "serialized constraints agree with an independent oracle" propertySchema
      , QC.testProperty "codec representations preserve upstream validation and payloads" propertyCodecs
      , QC.testProperty "admission enforces both the native schema and the control boundary" propertyAdmission
      ]
  , testGroup "RPC"
      [ testCase "Codex wire shape and absent versus null" testDialect
      , localTest "out-of-order replies, late replies and callback deferral" testConcurrent
      , localTest "pre-claim withdrawal prevents a write" testWithdrawal
      , localTest "disconnect cleanup, new session and no replay" testDisconnect
      , localTest "pending admissions are bounded" testCapacity
      , localTest "turn events race with acknowledgement, remain isolated and survive timeout" testTurnObservation
      , localTest "active watches survive cache pressure and completed answers can arrive late" testTurnRetention
      , localTest "an acknowledged turn survives immediate disconnect at either wait budget" testAcknowledgedDisconnect
      , localTest "unleased running observations are reclaimed when capacity is used" testObservationReclaim
      , localTest "complete terminal history can improve evidence but unknown items cannot prove absence" testAnswerEvidence
      , localTest "a bounded history search does not repeat its pages" testHistoryHorizon
      , localTest "backend capabilities are definitive only for this connection" testCapabilities
      ]
  ]
  where
    localTest name run = testCase name $
      timeout 8000000 run >>= assertBool "Fixture timed out" . (== Just ())

expectRight :: Show a => Either a b -> IO b
expectRight = either (fail . show) pure

objectType, stringType, integerType :: Value
objectType = object ["type" .= String "object"]
stringType = object ["type" .= String "string"]
integerType = object ["type" .= String "integer"]

ref :: Text -> Value
ref destination = object ["$ref" .= destination]

request :: Text -> Bool -> Maybe Value -> Value
request name required schema = object
  [ "properties" .= object
      (["method" .= object ["const" .= String name]] ++ ["params" .= value | Just value <- [schema]])
  , "required" .= ([String "method"] ++ [String "params" | required])
  ]

bundle :: [Value] -> Documents
bundle variants = Map.singleton "ClientRequest.json" (object ["oneOf" .= variants])

codecFor :: Text -> Bool -> Maybe Value -> Either String ParamCodec
codecFor name required schema = do
  registry <- buildRegistry (bundle [request name required schema])
  case registryTools registry of
    [tool] -> pure (toolCodec tool)
    _ -> Left "Expected one tool"

buildRegistry :: Documents -> Either String Registry
buildRegistry = fmap executableRegistry . compileCatalog

buildReport :: Documents -> Either String [Value]
buildReport = fmap catalogReport . compileCatalog

getTool :: Registry -> Text -> IO ExecutableTool
getTool registry name = maybe (fail ("Missing tool " <> T.unpack name)) pure (lookupTool name registry)

hasText :: Text -> Text -> IO ()
hasText expected actual = assertBool ("Missing " <> T.unpack expected <> " in " <> T.unpack actual)
  (expected `T.isInfixOf` actual)

testHelpStates :: IO ()
testHelpStates = do
  compilation <- expectRight (compileCatalog (bundle [request "initialize" True Nothing]))
  forM_ [(StartingSnapshot, "Starting"), (OfflineSnapshot Nothing, "Offline")] $ \(snapshot, state) -> do
    helpText <- expectRight (Docs.help False snapshot KM.empty)
    mapM_ (`hasText` helpText) [state <> " · Stable", "Last verified Codex unavailable", "0 executable remote controls",
                              "https://learn.chatgpt.com/docs/app-server.md"]
  let report actual = expectRight (Docs.help True (OnlineSnapshot actual compilation Map.empty) KM.empty)
  known <- report "0.175.0"
  mapM_ (`hasText` known) ["Online · Experimental", "0 executable remote controls",
                          "https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server/README.md"]
  prerelease <- report "0.175.0-alpha.1"
  hasText "rust-v0.175.0-alpha.1/" prerelease
  unknown <- report "0.175.0/custom"
  hasText "https://learn.chatgpt.com/docs/app-server.md" unknown
  assertBool "Unexpected release link for an unrecognized version" (not ("rust-v" `T.isInfixOf` unknown))

testHelpBatch :: IO ()
testHelpBatch = do
  let incompatible = object ["type" .= String "string", "pattern" .= String "unsupported"]
      docs = bundle [request "thread/start" True (Just objectType), request "thread/read" True (Just incompatible)]
      args = KM.singleton "tools" $ toJSON (["thread/start", "codex_thread_start", "thread/resume", "absent-tool",
                                            "thread/read", "codex_help"] :: [Text])
  compilation <- expectRight (compileCatalog docs)
  online <- expectRight (Docs.help False (OnlineSnapshot "0.175.0" compilation Map.empty) args)
  mapM_ (`hasText` online) ["thread/start · codex_thread_start", "1 executable remote control", "Declared and exposed. Backend availability unknown. Create a thread",
                           "absent from the Codex schema", "Unsupported schema keyword pattern", "Unknown tool at tools[3]",
                           "Available locally"]
  T.count "thread/start · codex_thread_start" online @?= 1
  T.count "https://learn.chatgpt.com/docs/app-server#start-or-resume-a-thread" online @?= 1
  cached <- expectRight (Docs.help True (OfflineSnapshot (Just ("0.175.0", compilation))) args)
  mapM_ (`hasText` cached) ["Offline · Experimental", "Last verified Codex 0.175.0", "0 executable remote controls",
                           "exposed in the last verified catalog", "declared but unexposed due to schema incompatibility"]
  assertBool "An invalid help argument was accepted" (isLeft (Docs.help False StartingSnapshot (KM.singleton "tools" Null)))

testMcpDocumentation :: IO ()
testMcpDocumentation = withCreateProcess fixture $ \childIn childOut _ _ -> case (childIn, childOut) of
  (Just input, Just output) -> do
    let send :: Text -> Maybe Value -> Maybe Int -> IO ()
        send method params ident = do
          BL.hPutStr input $ encode (object (["jsonrpc" .= String "2.0", "method" .= String method]
            ++ ["params" .= value | Just value <- [params]] ++ ["id" .= i | Just i <- [ident]])) <> "\n"
          hFlush input
        receive ident = do
          message <- expectRight . eitherDecodeStrict =<< BS.hGetLine output
          case message of
            Object fields | KM.lookup "id" fields == Just (toJSON (ident :: Int)) -> pure fields
            _ -> receive ident
        get key fields = case KM.lookup key fields of
          Just value -> pure value
          Nothing -> fail ("MCP response omitted " <> Key.toString key)
        result key ident = do
          response <- receive ident
          value <- get "result" response
          case value of
            Object fields -> get key fields
            _ -> fail "Expected MCP result object"
    send "initialize" (Just (object ["protocolVersion" .= String "2025-11-25", "capabilities" .= object [],
                                      "clientInfo" .= object ["name" .= String "test", "version" .= String "0"]])) (Just 1)
    result "instructions" 1 >>= (@?= String Docs.instructions)
    send "notifications/initialized" Nothing Nothing
    send "tools/list" (Just (object [])) (Just 2)
    discovered <- result "tools" 2
    case fromJSON discovered of
      Success [help, Object waitTool] -> do
        help @?= toJSON Docs.helpTool
        KM.lookup "name" waitTool @?= Just (String "codex_turn_wait")
      _ -> assertFailure "Expected the offline help and wait tools"
    send "tools/call" (Just (object ["name" .= String "codex_help", "arguments" .= object []])) (Just 3)
    response <- result "content" 3
    case fromJSON response of
      Success [Object content] -> do
        value <- get "text" content
        case value of
          String markdown -> hasText "0 executable remote controls" markdown
          _ -> assertFailure "Expected Markdown help text"
      _ -> assertFailure "Expected a single help content block"
    let metadata version = object ["_meta" .= object
          ["io.modelcontextprotocol/protocolVersion" .= (version :: Text),
           "io.modelcontextprotocol/clientInfo" .= object ["name" .= String "modern", "version" .= String "1"],
           "io.modelcontextprotocol/clientCapabilities" .= object []]]
    send "server/discover" (Just (metadata "2026-07-28")) (Just 4)
    result "supportedVersions" 4 >>= (@?= toJSON [String "2026-07-28"])
    send "tools/list" (Just (metadata "2026-07-28")) (Just 5)
    result "resultType" 5 >>= (@?= String "complete")
    send "server/discover" (Just (metadata "2099-01-01")) (Just 6)
    unsupported <- receive 6 >>= get "error"
    case unsupported of
      Object e -> get "code" e >>= (@?= Number (-32022))
      _ -> assertFailure "Expected a protocol version error"
    send "events/list" (Just (metadata "2026-07-28")) (Just 7)
    disabled <- receive 7 >>= get "error"
    case disabled of
      Object e -> get "code" e >>= (@?= Number (-32601))
      _ -> assertFailure "Expected Events to require opt-in"
  _ -> assertFailure "Failed to open MCP stdio pipes"
  where
    fixture = (proc "codex-mcp" ["serve", "stdio", "--codex", "/dev/null/codex"])
      {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}

testWebhookConfig :: IO ()
testWebhookConfig = withSystemTempDirectory "events-cli" $ \dir -> do
  binary <- findExecutable "codex-mcp" >>= maybe (fail "Expected test executable") pure
  let start environment args = readCreateProcessWithExitCode ((proc binary (["serve", "stdio", "--codex", "/dev/null/codex"] ++ args))
        {env = Just environment}) ""
      events = ["--private-events-state", dir]
      grant host = ["--private-webhook-origin", host]
      good = grant "https://one.test" ++ grant "https://two.test:443"
      reject environment args expected = do
        (status, _, errors) <- start environment args
        assertBool "invalid startup must fail closed with a redacted migration error"
          (status /= ExitSuccess && expected `isInfixOf` errors && not ("sensitive-fixture" `isInfixOf` errors))
  reject [] good "--private-events-state"
  reject [] ["--private-events-state", ""] "Events state directory must not be empty"
  reject [] (events ++ good ++ grant "") "Invalid --private-webhook-origin"
  reject [] (events ++ good ++ grant "https://one.test/sensitive-fixture") "Invalid --private-webhook-origin"
  reject [] (events ++ ["--trusted-webhook-egress-socket", "/sensitive-fixture"]) "was removed"
  reject [("CODEX_MCP_WEBHOOK_CONNECT_PROXY", "sensitive-fixture")] (events ++ good) "is retired"
  (status, _, _) <- start [] (events ++ good)
  status @?= ExitSuccess
  reject [] events "another callback policy"

testReferences :: IO ()
testReferences = do
  let entry = ref "schemas/request.json"
      description = String "Read a tree."
      property = ref "../common.json#/definitions/a~1b~0%20c"
      constant = object ["const" .= ref "#keep-as-data"]
      docs = Map.union (bundle [entry]) $ Map.fromList
        [ ("schemas/request.json", request "thread/read" True (Just (ref "a.json")))
        , ("schemas/a.json", object
            [ "type" .= String "object", "description" .= description
            , "properties" .= object ["name" .= property, "next" .= ref "b.json", "literal" .= constant]
            , "required" .= [String "name"], "additionalProperties" .= False
            ])
        , ("schemas/b.json", object
            [ "type" .= String "object", "properties" .= object ["back" .= ref "a.json"]
            , "required" .= [String "back"]
            ])
        , ("common.json", object ["definitions" .= object
            ["a/b~ c" .= object ["type" .= String "string", "minLength" .= (2 :: Int)]]])
        ]
      good = KM.fromList ["name" .= String "root", "next" .= object ["back" .= object ["name" .= String "leaf"]]]
  registry <- expectRight (buildRegistry docs)
  tool <- getTool registry "codex_thread_read"
  let codec = toolCodec tool
      fields = inputSchema codec
  hasText "read-a-stored-thread-without-resuming" (toolDescription tool)
  KM.lookup "description" fields @?= Just description
  KM.lookup "type" fields @?= Just (String "object")
  decodeArguments codec good @?= Valid (Just (Object good))
  assertBool "Nested constraints were not retained" (invalid (decodeArguments codec (KM.insert "name" (String "x") good)))
  case KM.lookup "definitions" fields of
    Just (Object defs) -> do
      KM.size defs @?= 3
      let lookupPath path = case localReferenceKey path of
            Just key -> KM.member key defs
            Nothing -> False
          objectProperty key node = case node of
            Object o | Just (Object p) <- KM.lookup "properties" o -> KM.lookup key p
            _ -> Nothing
          edges = [path | node <- KM.elems defs, key <- ["name","next","back"],
                          Just (Object link) <- [objectProperty key node],
                          Just (String path) <- [KM.lookup "$ref" link]]
      length edges @?= 3
      assertBool "Emitted references are closed" (all lookupPath edges)
      assertBool "A reference inside a literal must stay literal"
        (Just constant `elem` map (objectProperty "literal") (KM.elems defs))
    _ -> fail "Missing closed definitions"
  -- In Draft 7 a ref's siblings have no effect, even if they would reject.
  let siblingDoc = Map.singleton "root.json" (object ["definitions" .= object ["$id" .= stringType]])
  sibling <- expectRight $ closeSchema siblingDoc "root.json"
    (object ["$ref" .= String "#/definitions/$id", "not" .= Bool True])
  validateSchema sibling (String "accepted") @?= Valid (String "accepted")

-- Parse a reference in the golden fixtures independently of the compiler.
localReferenceKey :: Text -> Maybe Key
localReferenceKey = fmap Key.fromText . T.stripPrefix "#/definitions/"

testLegacyOptions :: IO ()
testLegacyOptions =
  forM_ [["serve", "stdio"], ["serve", "http", "--token-file", "unused"], ["schema", "list"]] $ \command ->
    forM_ ["--allow", "--deny"] $ \flag -> do
      result <- timeout 3000000 (readProcessWithExitCode "codex-mcp" (command ++ [flag, "*"]) "")
      case result of
        Just (ExitFailure _, _, stderrText) ->
          assertBool "The parser must reject the legacy option explicitly" (flag `isInfixOf` stderrText)
        _ -> fail ("Legacy option was not rejected: " <> unwords (command ++ [flag]))

testFailures :: IO ()
testFailures = do
  let single schema = do
        report <- expectRight (buildReport (bundle [request "thread/read" True (Just schema)]))
        rowStatus report "thread/read" @?= ["unsupported"]
  single (ref "missing.json")
  single (object ["type" .= ([String "object", String "object"])])
  single (object ["anyOf" .= ([] :: [Value])])
  single (object ["maxItems" .= (-1 :: Int)])
  single (object ["pattern" .= String "unsupported"])
  single (object ["minLength" .= Null])
  single (object ["description" .= Null])
  single (object ["readOnly" .= String "true"])
  single (object ["examples" .= Bool False])
  forM_ [bundle [], bundle [object []], Map.empty] $ \docs ->
    assertBool "An unreadable protocol must fail globally" (isLeft (buildRegistry docs))

testBudget :: IO ()
testBudget = do
  let loop = ref "#"
  closed <- expectRight (closeSchema (Map.singleton "loop.json" loop) "loop.json" loop)
  validateSchema closed Null @?= ResourceExhausted

rowStatus :: [Value] -> Text -> [Text]
rowStatus report name =
  [status | Object row <- report, KM.lookup "method" row == Just (String name), Just (String status) <- [KM.lookup "status" row]]

testControlCatalog :: IO ()
testControlCatalog = do
  let outsideProfile = Just (object ["pattern" .= String "outside the profile"])
      wrongMethod = object ["properties" .= object
        ["method" .= object ["const" .= String "thread/name/set", "pattern" .= String "^thread"]]]
      conflict = object ["type" .= String "object", "allOf" .= [object ["required" .= [String "permissions"]]]]
      docs = bundle
        [ request "thread/read" True (Just objectType), request "thread/archive" False Nothing
        , request "model/list" True outsideProfile, request "command/exec" True outsideProfile
        , request "thread/goal/get" False Nothing, request "thread/goal/get" False Nothing
        , request "thread/resume" True (Just conflict), wrongMethod
        ]
  compilation <- expectRight (compileCatalog docs)
  map toolName (registryTools (executableRegistry compilation)) @?= ["codex_thread_archive", "codex_thread_read"]
  let report = catalogReport compilation
      diagnostics = catalogDiagnostics compilation
  rowStatus report "thread/read" @?= ["executable"]
  rowStatus report "thread/archive" @?= ["executable"]
  rowStatus report "command/exec" @?= ["excluded"]
  rowStatus report "model/list" @?= ["unsupported"]
  rowStatus report "thread/goal/get" @?= ["unsupported", "unsupported"]
  rowStatus report "thread/resume" @?= ["unsupported"]
  rowStatus report "thread/name/set" @?= ["unsupported"]
  rowStatus report "project/list" @?= ["missing"]
  take 1 diagnostics @?= ["2 controls exposed, 4 incompatible, 14 missing"]
  length diagnostics @?= 5
  assertBool "Startup diagnostics logged an excluded RPC" (all (not . T.isInfixOf "command/exec") diagnostics)
  assertBool "Missing reason for the unsupported constraint"
    (any (T.isPrefixOf "model/list disabled:") diagnostics && any (T.isInfixOf "pattern") diagnostics)

testEmptyCatalog :: IO ()
testEmptyCatalog = do
  let docs = bundle [request "thread/start" False Nothing, request "command/exec" False Nothing]
  compilation <- expectRight (compileCatalog docs)
  let report = catalogReport compilation
  map toolName (registryTools (executableRegistry compilation)) @?= []
  rowStatus report "thread/start" @?= ["unsupported"]
  rowStatus report "thread/read" @?= ["missing"]
  take 2 (catalogDiagnostics compilation) @?=
    [ "0 controls exposed, 1 incompatible, 19 missing"
    , "connected, but no compatible control tools are available"
    ]

testToolInterface :: IO ()
testToolInterface = do
  let control = request "thread/read" True (Just objectType)
      updated = request "thread/read" True (Just (object ["type" .= String "object", "required" .= [String "threadId"]]))
      incompatible = request "thread/read" True (Just (object ["pattern" .= String "unsupported"]))
      diagnosticOnly = request "model/list" True (Just (object ["pattern" .= String "unsupported"]))
  original <- expectRight (buildRegistry (bundle [control]))
  changedDiagnostics <- expectRight (buildRegistry (bundle [control, diagnosticOnly]))
  changedArguments <- expectRight (buildRegistry (bundle [updated]))
  removedTool <- expectRight (buildRegistry (bundle [incompatible]))
  assertBool "Diagnostic-only changes affected the MCP interface" (sameToolInterface original changedDiagnostics)
  assertBool "A change to the tool schema was missed" (not (sameToolInterface original changedArguments))
  assertBool "A tool removal was missed" (not (sameToolInterface original removedTool))

testGeneratedSchemas :: IO ()
testGeneratedSchemas =
  forM_ [("stable", "missing", 7), ("experimental", "executable", 10)] $ \(mode, experimentalStatus, count) -> do
    docs <- loadDocuments ("test/fixtures/codex-0.175.0/" <> mode)
    compilation <- expectRight (compileCatalog docs)
    let registry = executableRegistry compilation
        report = catalogReport compilation
    length (registryTools registry) @?= count
    forM_ ["project/list", "project/read", "thread/items/read"] $ \name ->
      rowStatus report name @?= [experimentalStatus]
    tool <- getTool registry "codex_turn_start"
    let rendered = T.pack (show (inputSchema (toolCodec tool)))
    forM_ ["\"cwd\"", "\"approvalPolicy\"", "\"localImage\"", "\"localAudio\""] $ \field ->
      assertBool ("Forbidden input appeared in the published schema: " <> T.unpack field) (not (field `T.isInfixOf` rendered))
    let text = object
          ["type" .= String "text", "text" .= String "Continue the task",
           "text_elements" .= [object ["byteRange" .= object ["start" .= (0 :: Int), "end" .= (8 :: Int)]]]]
        turnArgs = KM.fromList ["threadId" .= String "fixture", "input" .= [text], "model" .= String "fixture-model"]
    admitted <- expectRight (admit tool turnArgs)
    requestParts admitted @?= ("turn/start", Just (Object turnArgs))
    assertBool "The real Codex schema accepted a non-array input"
      (isLeft (admit tool (KM.insert "input" Null turnArgs)))
    assertBool "The Codex schema bypassed the local environment boundary"
      (isLeft (admit tool (KM.insert "cwd" (String "/fixture") turnArgs)))
    start <- getTool registry "codex_thread_start"
    let project = KM.singleton "projectId" (String "fixture")
    isLeft (admit start project) @?= (mode == "stable")

testPresence :: IO ()
testPresence = do
  let nullableObject = object ["type" .= [String "object", String "null"]]
      docs = bundle
        [ request "thread/start" False (Just nullableObject), request "turn/steer" False Nothing
        , request "thread/resume" True (Just stringType), request "thread/list" False Nothing
        ]
  registry <- expectRight (buildRegistry docs)
  map toolName (registryTools registry) @?= ["codex_thread_list", "codex_thread_start"]
  report <- expectRight (buildReport docs)
  rowStatus report "turn/steer" @?= ["unsupported"]
  rowStatus report "thread/resume" @?= ["unsupported"]
  tool <- getTool registry "codex_thread_start"
  forM_ [KM.empty, KM.singleton "params" Null, KM.singleton "params" (object ["sandbox" .= String "example"])] $ \args ->
    assertBool "Absent, null, or restricted parameters passed" (isLeft (admit tool args))
  let empty = object []
  (requestParts <$> expectRight (admit tool (KM.singleton "params" empty))) >>= (@?= ("thread/start", Just empty))

testControlFields :: IO ()
testControlFields = do
  let threadSource = object
        [ "type" .= String "object"
        , "properties" .= object ["model" .= stringType, "projectId" .= stringType, "ephemeral" .= Bool True]
        ]
      methods = ["thread/start", "thread/resume", "turn/start", "turn/steer"]
      docs = bundle [request name True (Just (if name == "thread/start" then threadSource else objectType)) | name <- methods]
  registry <- expectRight (buildRegistry docs)
  start <- getTool registry "codex_thread_start"
  let args = KM.fromList ["projectId" .= String "existing-project", "model" .= String "fixture-model", "ephemeral" .= True]
  (requestParts <$> expectRight (admit start args)) >>= (@?= ("thread/start", Just (Object args)))
  assertBool "An upstream field type was ignored" (isLeft (admit start (KM.insert "model" Null args)))
  forM_ ["cwd", "config", "approvalPolicy", "permissions", "modelProvider", "runtimeWorkspaceRoots",
         "futurePreference", "developerInstructions"] $ \key ->
    assertBool ("Unreviewed thread field passed: " <> Key.toString key) (isLeft (admit start (KM.insert key Null args)))

  resume <- getTool registry "codex_thread_resume"
  turn <- getTool registry "codex_turn_start"
  steer <- getTool registry "codex_turn_steer"
  let target = KM.singleton "threadId" (String "fixture")
      input = [object ["type" .= String "text", "text" .= String "Review failing tests and report the result."]]
      turnArgs = KM.union target (KM.fromList ["model" .= String "fixture-model", "effort" .= String "high", "input" .= input])
  (requestParts <$> expectRight (admit turn turnArgs)) >>= (@?= ("turn/start", Just (Object turnArgs)))
  assertBool "Text with a privileged role passed" (isLeft (admit steer (KM.insert "input"
    (toJSON [object ["type" .= String "text", "text" .= String "test", "role" .= String "developer"]]) target)))
  let page = object ["limit" .= (10 :: Int), "itemsView" .= String "summary"]
      resumeArgs = KM.insert "initialTurnsPage" page target
      nestedSelect = object ["provider" .= String "fixture"]
      nestedText = object ["type" .= String "text", "text" .= String "example", "text_elements" .=
        [object ["byteRange" .= object ["start" .= (0 :: Int), "end" .= (1 :: Int)], "role" .= String "developer"]]]
  (requestParts <$> expectRight (admit resume resumeArgs)) >>= (@?= ("thread/resume", Just (Object resumeArgs)))
  forM_ [ (turn, KM.insert "model" nestedSelect turnArgs)
        , (turn, KM.insert "input" (toJSON [nestedText]) turnArgs)
        , (resume, KM.insert "initialTurnsPage" (object ["permissions" .= Null]) target)
        ] $ \(tool, arguments) ->
          assertBool "A nested control passed through a reviewed structured field" (isLeft (admit tool arguments))
  forM_ [(resume, target, "cwd"), (resume, target, "history"), (turn, turnArgs, "cwd"),
         (turn, turnArgs, "sandboxPolicy"), (turn, turnArgs, "toolOutput")] $ \(tool, argsForTool, key) ->
    assertBool ("An execution override passed: " <> Key.toString key) (isLeft (admit tool (KM.insert key Null argsForTool)))

testGoalProvenance :: IO ()
testGoalProvenance = do
  let docs = bundle [request method True (Just objectType) | method <- ["thread/goal/get", "thread/goal/set", "thread/goal/clear"]]
  registry <- expectRight (buildRegistry docs)
  forM_ ["codex_thread_goal_set", "codex_thread_goal_clear"] $ \name -> do
    tool <- getTool registry name
    let args = KM.singleton "threadId" (String "fixture")
        automatic = KM.insert "origin" (String "automatic") args
    admitted <- expectRight (admit tool args)
    snd (requestParts admitted) @?= Just (Object args)
    (snd . requestParts <$> expectRight (admit tool automatic)) >>= (@?= Just (Object automatic))
    assertBool "A client asserted human provenance" (isLeft (admit tool (KM.insert "origin" (String "user") args)))
  -- If an upstream version demands human provenance, the tool cannot be used.
  let incompatible = object ["type" .= String "object", "required" .= [String "origin"],
        "properties" .= object ["origin" .= object ["const" .= String "user"]]]
  incompatibleReport <- expectRight (buildReport (bundle [request "thread/goal/set" True (Just incompatible)]))
  rowStatus incompatibleReport "thread/goal/set" @?= ["unsupported"]

testContradiction :: IO ()
testContradiction = do
  let argument = object []
      directSource = object ["type" .= String "object", "const" .= object ["example" .= True]]
  wrapped <- expectRight (codecFor "thread/read" True (Just (object ["type" .= String "string", "const" .= argument])))
  let supplied = KM.singleton "params" argument
  assertBool "The contradiction unexpectedly accepted a direct object" (invalid (decodeArguments wrapped KM.empty))
  assertBool "The original contradictory type and const were weakened" (invalid (decodeArguments wrapped supplied))
  KM.lookup "properties" (inputSchema wrapped) @?= Just
    (object ["params" .= object ["type" .= String "string", "const" .= argument]])
  direct <- expectRight (codecFor "thread/read" True (Just directSource))
  decodeArguments direct (KM.singleton "example" (Bool True)) @?= Valid (Just (object ["example" .= True]))
  assertBool "A direct schema lost its const constraint" (invalid (decodeArguments direct KM.empty))
  let directConflict = Just (object ["type" .= String "object", "const" .= String "impossible"])
  directImpossible <- expectRight (codecFor "thread/read" True directConflict)
  assertBool "A direct contradiction was widened" (invalid (decodeArguments directImpossible KM.empty))
  KM.lookup "const" (inputSchema directImpossible) @?= Just (String "impossible")

testConjunction :: IO ()
testConjunction = do
  let sourceConjunction =
        [object ["required" .= [String "threadId"]], object ["properties" .= object ["threadId" .= stringType]]]
      source = object ["type" .= String "object", "allOf" .= sourceConjunction]
      docs = Map.insert "TurnStartParams.json" source
        (bundle [request "turn/start" True (Just (ref "TurnStartParams.json"))])
      valid = KM.singleton "threadId" (String "fixture")
  registry <- expectRight (buildRegistry docs)
  codec <- toolCodec <$> getTool registry "codex_turn_start"
  let published = Object (inputSchema codec)
  KM.lookup "type" (inputSchema codec) @?= Just (String "object")
  rendered <- expectRight (closeSchema Map.empty "root.json" published)
  forM_ [(valid, True), (KM.empty, False), (KM.singleton "threadId" Null, False),
         (KM.insert "permissions" (Bool True) valid, False)] $ \(arguments, validByOracle) -> do
    accepted (decodeArguments codec arguments) @?= validByOracle
    accepted (validateSchema rendered (Object arguments)) @?= validByOracle

testCompactObject :: IO ()
testCompactObject = do
  let source = object
        [ "type" .= String "object"
        , "properties" .= object ["threadId" .= object ["type" .= String "string", "description" .= String "Saved thread ID."],
                                  "cwd" .= ref "#/definitions/hidden", "model" .= stringType]
        , "required" .= [String "threadId"]
        , "additionalProperties" .= integerType
        , "definitions" .= object ["hidden" .= object ["properties" .= object ["next" .= ref "#/definitions/hidden"]]]
        ]
      sourceWithExtras = object ["type" .= String "object", "required" .= [String "threadId"], "additionalProperties" .= stringType]
      thread = KM.singleton "threadId" (String "fixture")
      cases = [(thread, True), (KM.empty, False), (KM.insert "model" Null thread, False),
               (KM.insert "cwd" (String "/fixture") thread, False), (KM.insert "model" (String "gpt") thread, True)]
  forM_ [(True, id), (False, KM.singleton "params" . Object)] $ \(required, wrap) -> do
    let docs = Map.insert "TurnStartParams.json" source $
          bundle [request "turn/start" required (Just (ref "TurnStartParams.json"))]
    registry <- expectRight (buildRegistry docs)
    codec <- toolCodec <$> getTool registry "codex_turn_start"
    let published = inputSchema codec
        rendered = T.pack (show published)
    hasText "Saved thread ID." rendered
    mapM_ (\field -> assertBool ("Unexpected schema field " <> T.unpack field) (not (field `T.isInfixOf` rendered)))
      ["\"cwd\"", "#/definitions/"]
    KM.lookup "allOf" published @?= Nothing
    validator <- expectRight (closeSchema Map.empty "root.json" (Object published))
    forM_ cases $ \(arguments, expected) -> do
      accepted (decodeArguments codec (wrap arguments)) @?= expected
      accepted (validateSchema validator (Object (wrap arguments))) @?= expected
  extraCodec <- expectRight (codecFor "turn/start" True (Just sourceWithExtras))
  forM_ cases $ \(arguments, expected) -> accepted (decodeArguments extraCodec arguments) @?= expected

testOverlappingInput :: IO ()
testOverlappingInput = do
  let item tag required = object ["type" .= String "object", "required" .= (required :: [Text]),
                                 "properties" .= object ["type" .= object ["enum" .= [String tag]], "text" .= stringType]]
      items = object ["oneOf" .= [item "text" ["type"], item "text" ["type", "text"], item "image" ["type"]]]
      source = object ["type" .= String "object", "properties" .= object
        ["input" .= object ["type" .= String "array", "items" .= items]]]
      args tag fields = KM.singleton "input" (toJSON [object ("type" .= String tag : fields)])
      cases = [(args "text" [], True), (args "text" ["text" .= String "overlap"], False), (args "image" [], False)]
  codec <- expectRight (codecFor "turn/start" True (Just source))
  validator <- expectRight (closeSchema Map.empty "root.json" (Object (inputSchema codec)))
  forM_ cases $ \(arguments, expected) -> do
    accepted (decodeArguments codec arguments) @?= expected
    accepted (validateSchema validator (Object arguments)) @?= expected

testArgumentDiagnostics :: IO ()
testArgumentDiagnostics = do
  let source = object ["type" .= String "object", "required" .= [String "threadId"],
                       "properties" .= object ["threadId" .= stringType, "input" .= object ["type" .= String "array"]]]
      thread = KM.singleton "threadId" (String "private task text")
      expect reason validation = case validation of
        Invalid message -> do
          hasText reason message
          assertBool "Caller input appeared in the error" (not ("private" `T.isInfixOf` message))
        _ -> assertFailure "Expected a schema diagnostic"
  codec <- expectRight (codecFor "turn/start" True (Just source))
  expect "$.threadId is required" (decodeArguments codec KM.empty)
  expect "$.input must have type array" (decodeArguments codec (KM.insert "input" (String "private task text") thread))
  expect "$ contains an unexpected field" (decodeArguments codec (KM.insert "private-key" (String "private-value") thread))
  wrapped <- expectRight (codecFor "turn/start" False (Just source))
  expect "Provide native arguments under params" (decodeArguments wrapped thread)
  expect "$.params.threadId is required" (decodeArguments wrapped (KM.singleton "params" (object [])))

testConservativeCompatibility :: IO ()
testConservativeCompatibility = do
  let source = object ["type" .= String "object", "anyOf" .=
        [object ["required" .= [String "permissions"]], object ["required" .= [String "model"]]]]
  registry <- expectRight (buildRegistry (bundle [request "thread/start" True (Just source)]))
  tool <- getTool registry "codex_thread_start"
  let fields = KM.singleton "model" (String "fixture")
  admitted <- expectRight (admit tool fields)
  requestParts admitted @?= ("thread/start", Just (Object fields))

testRequestIds :: IO ()
testRequestIds = do
  let withId ident = bundle [object ["properties" .= object
        ["method" .= object ["const" .= String "thread/read"], "id" .= ident],
        "required" .= [String "id"]]]
      codexUnion = object ["anyOf" .= [stringType, object ["type" .= String "integer", "format" .= String "int64"]]]
  forM_ [integerType, object ["type" .= String "number"], codexUnion,
         object ["oneOf" .= [integerType, stringType]], object ["type" .= [String "integer", String "string"]]] $ \ident -> do
    registry <- expectRight (buildRegistry (withId ident))
    map toolName (registryTools registry) @?= ["codex_thread_read"]
  forM_ [stringType, object ["type" .= String "integer", "maximum" .= (10 :: Int)],
         object ["oneOf" .= [integerType, object ["type" .= String "number"]]]] $ \ident -> do
    report <- expectRight (buildReport (withId ident))
    rowStatus report "thread/read" @?= ["unsupported"]

propertySchema :: Int -> QC.Property
propertySchema bound =
  QC.forAll sample $ \(candidate, shouldAccept) ->
    let rule = object ["anyOf" .=
          [object ["type" .= String "integer", "minimum" .= bound],
           object ["type" .= String "string", "minLength" .= (2 :: Int)]]]
    in case closeSchema Map.empty "root.json" rule of
      Left err -> QC.counterexample err False
      Right closed -> QC.conjoin
        [ accepted (validateSchema closed candidate) QC.=== shouldAccept
        , schemaValue closed QC.=== object
            ["$schema" .= String "http://json-schema.org/draft-07/schema#", "anyOf" .=
              [object ["type" .= String "integer", "minimum" .= bound],
               object ["type" .= String "string", "minLength" .= (2 :: Int)]]]
        ]
  where
    sample = QC.oneof
      [ (\n -> (toJSON n, n >= bound)) <$> QC.chooseInt (-100,100)
      , (\count -> (String (T.replicate count "文"), count >= 2)) <$> QC.chooseInt (0,5)
      , pure (Null, False)
      , pure (object [], False)
      ]

propertyCodecs :: [Int] -> QC.Property
propertyCodecs numbers = QC.conjoin
  [ check (codecFor "thread/list" False Nothing) Nothing KM.empty
  , check (codecFor "thread/list" False (Just (object ["type" .= String "null"]))) Nothing KM.empty
  , check (codecFor "thread/list" False (Just (object ["type" .= String "null"]))) (Just Null) (KM.singleton "params" Null)
  , check (codecFor "thread/read" True (Just objectType)) (Just (Object fields)) fields
  , check (codecFor "thread/read" True (Just arrayRule)) (Just values) (KM.singleton "params" values)
  , check (codecFor "thread/read" True (Just (object ["allOf" .= [objectType]])))
      (Just (Object fields)) (KM.singleton "params" (Object fields))
  , case codecFor "thread/read" True (Just arrayRule) of
      Right codec -> QC.property (invalid (decodeArguments codec (KM.singleton "params" (toJSON [String "not an integer"]))))
      Left err -> QC.counterexample err False
  ]
  where
    values = toJSON numbers
    fields = KM.singleton "numbers" values
    arrayRule = object ["type" .= String "array", "items" .= integerType]
    check (Left err) _ _ = QC.counterexample err False
    check (Right codec) params arguments = decodeArguments codec arguments QC.=== Valid params

propertyAdmission :: Bool -> Bool -> Bool -> QC.Property
propertyAdmission textInput addOverride nonempty =
  case buildRegistry (bundle [request "turn/start" True (Just upstream)]) of
    Left err -> QC.counterexample err False
    Right registry ->
      let outcome = lookupTool "codex_turn_start" registry >>= either (const Nothing) Just . (`admit` args)
          expected = textInput && not addOverride && nonempty
      in fmap requestParts outcome QC.===
        if expected then Just ("turn/start", Just (Object args)) else Nothing
  where
    upstream = object
      [ "type" .= String "object"
      , "properties" .= object
        [ "threadId" .= stringType
        , "permissions" .= Bool True
        , "input" .= object ["type" .= String "array", "minItems" .= (1 :: Int)]
        ]
      , "required" .= [String "threadId", String "input"]
      , "additionalProperties" .= False
      ]
    item = object ["type" .= String (if textInput then "text" else "localImage")]
    args = KM.fromList $ ["threadId" .= String "test", "input" .= [item | nonempty]]
                       ++ ["permissions" .= Null | addOverride]

accepted :: Validation a -> Bool
accepted (Valid _) = True
accepted _ = False

invalid :: Validation a -> Bool
invalid (Invalid _) = True
invalid _ = False

testDialect :: IO ()
testDialect = do
  let method params = JsonRpcMessageRequest (JsonRpcRequest (RequestIdNumber 5) "turn/start" params)
  forM_ [Nothing, Just Null] $ \params ->
    decodeCodex (encodeCodex (method params)) @?= Right (method params)
  eitherDecode (encodeCodex (method (Just Null))) @?= Right
    (object ["method" .= String "turn/start", "id" .= (5 :: Int), "params" .= Null])
  decodeCodex "{\"id\":5,\"result\":null}" @?=
    Right (JsonRpcMessageResponse (makeSuccessResponse (RequestIdNumber 5) Null))
  forM_ ["{\"id\":5,\"result\":null,\"error\":null}", "{\"jsonrpc\":\"1.0\",\"method\":\"turn/started\"}"] $
    assertBool "Malformed RPC message accepted" . isLeft . decodeCodex

withRequests :: (AdmittedRequest -> AdmittedRequest -> IO a) -> IO a
withRequests run = do
  let docs = bundle [request "thread/list" False Nothing, request "thread/read" False Nothing]
  registry <- expectRight (buildRegistry docs)
  first <- getTool registry "codex_thread_list" >>= \tool -> expectRight (admit tool KM.empty)
  second <- getTool registry "codex_thread_read" >>= \tool -> expectRight (admit tool KM.empty)
  run first second

withTestConnection :: RpcWire -> (RpcEvent -> IO ()) -> (Connection -> Async () -> IO a) -> IO a
withTestConnection wire report test = do
  ready <- newEmptyTMVarIO
  let serve = withConnection wire report $ \connection -> do
        atomically (putTMVar ready connection)
        atomically retry
  withAsync serve $ \worker -> do
    connection <- atomically (takeTMVar ready)
    test connection worker

data WireFixture = WireFixture RpcWire (TQueue (Either String BL.ByteString)) (TQueue BL.ByteString)

newWireFixture :: IO WireFixture
newWireFixture = do
  rx <- newTQueueIO
  tx <- newTQueueIO
  pure (WireFixture (RpcWire (atomically (readTQueue rx) >>= either fail pure) (atomically . writeTQueue tx)) rx tx)

respond :: TQueue (Either String BL.ByteString) -> RequestId -> Value -> IO ()
respond rx i value = atomically (writeTQueue rx (Right (encodeCodex (JsonRpcMessageResponse (makeSuccessResponse i value)))))

nextRequest :: TQueue BL.ByteString -> IO JsonRpcRequest
nextRequest tx = do
  sent <- atomically (readTQueue tx) >>= expectRight . decodeCodex
  case sent of
    JsonRpcMessageRequest out -> pure out
    _ -> fail "Expected an outgoing request"

testConcurrent :: IO ()
testConcurrent = withRequests $ \first second -> do
  WireFixture wire rx tx <- newWireFixture
  events <- newTQueueIO
  withTestConnection wire (atomically . writeTQueue events) $ \connection _ -> do
    withAsync (dispatch 4 connection first) $ \a -> do
      i <- requestId <$> nextRequest tx
      withAsync (dispatch 4 connection second) $ \b -> do
        j <- requestId <$> nextRequest tx
        respond rx j (String "second")
        respond rx i (String "first")
        wait a >>= (@?= Responded (String "first"))
        wait b >>= (@?= Responded (String "second"))
    atomically (writeTQueue rx (Right "{\"id\":\"new\",\"method\":\"future/userDecision\"}"))
    atomically (readTQueue events) >>= (@?= DeferredServerRequest)
    atomically (isEmptyTQueue tx) >>= assertBool "A shared callback received a response"
    withAsync (dispatch 0.25 connection first) $ \late -> do
      i <- requestId <$> nextRequest tx
      wait late >>= (@?= Indeterminate TimedOut)
      respond rx i (String "too late")
      withAsync (dispatch 4 connection second) $ \current -> do
        j <- requestId <$> nextRequest tx
        assertBool "An expired ID was reused" (j /= i)
        respond rx j Null
        wait current >>= (@?= Responded Null)

testWithdrawal :: IO ()
testWithdrawal = withRequests $ \first second -> do
  WireFixture base rx tx <- newWireFixture
  release <- newEmptyTMVarIO
  events <- newTQueueIO
  let wire = base { send = \frame -> send base frame >> atomically (readTMVar release) }
  withTestConnection wire (atomically . writeTQueue events) $ \connection _ ->
    withAsync (dispatch 4 connection first) $ \inFlight -> do
      initial <- nextRequest tx
      withAsync (dispatch 4 connection second) $ \queued -> do
        let waitUntilRegistered = do
              status <- threadStatus (asyncThreadId queued)
              case status of
                ThreadBlocked BlockedOnSTM -> pure ()
                _ -> yield >> waitUntilRegistered
        waitUntilRegistered
        case requestId initial of
          RequestIdNumber i -> respond rx (RequestIdNumber (i + 1)) (String "unclaimed")
          _ -> fail "Expected an integer request ID"
        atomically (writeTQueue rx (Right "{\"id\":\"marker\",\"method\":\"fixture/marker\"}"))
        atomically (readTQueue events) >>= (@?= DeferredServerRequest)
        timeout 50000 (wait queued) >>= (@?= Nothing)
        cancel queued
      dispatch 0.05 connection second >>= (@?= NotDispatched TimedOut)
      atomically (putTMVar release ())
      respond rx (requestId initial) Null
      wait inFlight >>= (@?= Responded Null)
      withAsync (dispatch 4 connection first) $ \after -> do
        out <- nextRequest tx
        requestMethod out @?= "thread/list"
        respond rx (requestId out) Null
        wait after >>= (@?= Responded Null)

testDisconnect :: IO ()
testDisconnect = withRequests $ \first second -> do
  WireFixture wire rx tx <- newWireFixture
  withTestConnection wire (const (pure ())) $ \connection worker ->
    withAsync (dispatch 4 connection first) $ \pending -> do
      _ <- nextRequest tx
      atomically (writeTQueue rx (Left "fixture disconnected"))
      wait pending >>= (@?= Indeterminate Disconnected)
      _ <- waitCatch worker
      dispatch 4 connection second >>= (@?= NotDispatched Disconnected)
  WireFixture fresh freshRx freshTx <- newWireFixture
  withTestConnection fresh (const (pure ())) $ \connection _ ->
    withAsync (dispatch 4 connection second) $ \requested -> do
      out <- nextRequest freshTx
      requestMethod out @?= "thread/read"
      respond freshRx (requestId out) Null
      wait requested >>= (@?= Responded Null)
      atomically (isEmptyTQueue freshTx) >>= assertBool "A dispatched request was replayed"

testCapacity :: IO ()
testCapacity = withRequests $ \first second -> do
  WireFixture wire rx tx <- newWireFixture
  withTestConnection wire (const (pure ())) $ \connection _ ->
    withAsync (mapConcurrently (const (dispatch 4 connection first)) [1..32 :: Int]) $ \batch -> do
      ids <- map requestId <$> replicateM 32 (nextRequest tx)
      length (nub ids) @?= 32
      dispatch 4 connection second >>= (@?= NotDispatched Saturated)
      atomically (writeTQueue rx (Left "fixture disconnected"))
      results <- wait batch
      assertBool "Disconnect left pending calls" (all (== Indeterminate Disconnected) results)

testTurnObservation :: IO ()
testTurnObservation = do
  WireFixture wire rx tx <- newWireFixture
  withTestConnection wire (const (pure ())) $ \connection worker -> do
    let observer = turnObserver connection
        deliver bytes = atomically (writeTQueue rx (Right bytes))
        thread text = expectRight (eitherDecode (encode (String text)))
        view key = atomically $ do
          current <- Turn.readTurn observer key
          pure (Turn.renderTurn key Turn.Snapshot Turn.Observing (maybe Turn.emptyKnowledge Turn.knowledgeOf current) current Nothing)
        waitReady key = atomically $ do
          current <- Turn.readTurn observer key >>= maybe retry pure
          maybe retry pure (readyView current)
        status (Object fields) = KM.lookup "status" fields
        status _ = Nothing
        field (Object fields) name = KM.lookup name fields
        field _ _ = Nothing
    a <- thread "a"
    b <- thread "b"
    x <- thread "x"
    y <- thread "y"
    let first = Turn.TurnKey a x
        second = Turn.TurnKey b y
    void $ Turn.watchSubmission observer a $ \firstSubmission -> Turn.watchSubmission observer b $ \_ -> do
      deliver "{\"method\":\"turn/started\",\"params\":{\"threadId\":\"b\",\"turn\":{\"id\":\"y\",\"status\":\"inProgress\",\"items\":[]}}}"
      deliver "{\"id\":\"approval\",\"method\":\"item/fileChange/requestApproval\",\"params\":{\"threadId\":\"b\",\"turnId\":\"y\",\"itemId\":\"i\"}}"
      waitReady second >>= (@?= Turn.NeedsAttention)
      view second >>= \v -> field v "action" @?= Just (String "Open this thread in an official Codex client to respond.")
      atomically (isEmptyTQueue tx) >>= assertBool "Observer wrote a callback response"
      deliver "{\"method\":\"serverRequest/resolved\",\"params\":{\"threadId\":\"b\",\"requestId\":\"approval\"}}"
      deliver "{\"method\":\"item/completed\",\"params\":{\"threadId\":\"a\",\"turnId\":\"x\",\"item\":{\"type\":\"agentMessage\",\"id\":\"answer-a\",\"text\":\"answer A\",\"phase\":\"final_answer\"}}}"
      deliver "{\"method\":\"turn/completed\",\"params\":{\"threadId\":\"a\",\"turn\":{\"id\":\"x\",\"status\":\"completed\",\"items\":[]}}}"
      waitReady first >>= (@?= Turn.FinishedWaiting)
      let ack = object ["turn" .= object ["id" .= String "x", "status" .= String "inProgress", "items" .= ([] :: [Value])]]
      started <- expectJust (Turn.parseStartedTurn ack)
      _ <- atomically (Turn.acknowledgeTurn firstSubmission started)
      view first >>= \v -> do
        status v @?= Just (String "completed")
        field v "finalMessage" @?= Just (String "answer A")
      view second >>= \v -> do
        status v @?= Just (String "inProgress")
        field v "pendingRequests" @?= Just (toJSON ([] :: [Value]))
        field v "finalMessage" @?= Just Null
      timeout 10000 (waitReady second) >>= (@?= Nothing)
      deliver "{\"method\":\"turn/completed\",\"params\":{\"threadId\":\"b\",\"turn\":{\"id\":\"y\",\"status\":\"interrupted\",\"items\":[]}}}"
      waitReady second >>= (@?= Turn.FinishedWaiting)
      view second >>= ((@?= Just (String "interrupted")) . status)
    atomically (writeTQueue rx (Left "fixture disconnected"))
    _ <- waitCatch worker
    WireFixture fresh _ _ <- newWireFixture
    withTestConnection fresh (const (pure ())) $ \next _ ->
      atomically (Turn.readTurn (turnObserver next) first) >>= \cached ->
        assertBool "The new connection inherited stale observations" (maybe True (const False) cached)

testCapabilities :: IO ()
testCapabilities = withRequests $ \first second -> do
  WireFixture wire rx tx <- newWireFixture
  let reject i code = atomically (writeTQueue rx (Right (encodeCodex
        (JsonRpcMessageResponse (makeErrorResponse i (JsonRpcError code "fixture rejection" Nothing))))))
  withTestConnection wire (const (pure ())) $ \connection _ -> do
    withAsync (dispatch 3 connection first) $ \call -> do
      i <- requestId <$> nextRequest tx
      reject i (-32601)
      _ <- wait call
      pure ()
    withAsync (dispatch 3 connection second) $ \call -> do
      i <- requestId <$> nextRequest tx
      reject i (-32600)
      _ <- wait call
      pure ()
    atomically (methodAvailability connection) >>= (@?= Map.singleton "thread/list" (MethodUnsupported "fixture rejection"))
    withAsync (dispatch 3 connection first) $ \call -> do
      i <- requestId <$> nextRequest tx
      respond rx i Null
      wait call >>= (@?= Responded Null)
    atomically (methodAvailability connection) >>= (@?= Map.singleton "thread/list" Confirmed)
  withTestConnection wire (const (pure ())) $ \connection _ ->
    atomically (methodAvailability connection) >>= (@?= Map.empty)

expectJust :: Maybe a -> IO a
expectJust = maybe (fail "Missing expected observation") pure

nativeTurn :: Text -> Text -> [Value] -> IO Turn.NativeTurn
nativeTurn ident status items =
  expectRight (fromResult (fromJSON (object ["id" .= ident, "status" .= status, "items" .= items])))
  where
    fromResult (Success result) = Right result
    fromResult (Error reason) = Left reason

turnIdentifiers :: Text -> Text -> IO (Turn.ThreadId, Turn.TurnKey)
turnIdentifiers thread turn = do
  owner <- expectRight (eitherDecode (encode thread))
  ident <- expectRight (eitherDecode (encode turn))
  pure (owner, Turn.TurnKey owner ident)

emitObservation :: Turn.Observer -> Text -> Value -> IO ()
emitObservation observer method params =
  atomically (Turn.observeMessage observer (JsonRpcMessageNotification (makeNotification method (Just params))))

turnItem :: Text -> Text -> Value
turnItem ident answer = object ["id" .= ident, "type" .= String "agentMessage", "phase" .= String "final_answer", "text" .= answer]

jsonField :: Value -> Key.Key -> Maybe Value
jsonField (Object fields) name = KM.lookup name fields
jsonField _ _ = Nothing

testTurnRetention :: IO ()
testTurnRetention = do
  observer <- atomically Turn.newObserver
  (thread, key) <- turnIdentifiers "persistently-active" "target"
  (waitThread, nextKey) <- turnIdentifiers "persistently-active" "next"
  let readView wanted = atomically (Turn.readTurn observer wanted) >>= expectJust
      render wanted view = Turn.renderTurn wanted Turn.Snapshot Turn.Observing (Turn.knowledgeOf view) (Just view) Nothing
      turnEvent method ident status items =
        emitObservation observer method (object ["threadId" .= thread, "turn" .=
          object ["id" .= String ident, "status" .= String status, "items" .= (items :: [Value])]])
      markApproval = emitObservation observer "thread/status/changed" (object ["threadId" .= thread,
        "status" .= object ["type" .= String "active", "activeFlags" .= [String "waitingOnApproval"]]])
      completeItem ident message =
        emitObservation observer "item/completed" (object ["threadId" .= thread, "turnId" .= String ident,
          "item" .= turnItem "live-item" message])
      fillCache offset =
        forM_ [offset .. offset + (193 :: Int)] $ \n -> do
          (other, _) <- turnIdentifiers "completed-thread" "unused"
          native <- nativeTurn (T.pack (show n)) "completed" [turnItem "item" "a result"]
          expectJust =<< Turn.watchSubmission observer other (\submission ->
            void (atomically (Turn.acknowledgeTurn submission native)))
  expectJust =<< Turn.watchSubmission observer thread (\submission -> do
    markApproval
    ack <- nativeTurn "target" "inProgress" []
    _ <- atomically (Turn.acknowledgeTurn submission ack)
    readView key >>= \view -> readyView view @?= Just Turn.NeedsAttention)
  fillCache 1
  readView key >>= \view -> readyView view @?= Just Turn.NeedsAttention
  turnEvent "turn/completed" "target" "completed" []
  ended <- readView key
  readyView ended @?= Nothing
  jsonField (render key ended) "answerAvailability" @?= Just (String "notYetObserved")
  fillCache 201
  expectJust =<< Turn.watchTurn observer key (do
    completeItem "target" "the live answer"
    oldHistory <- nativeTurn "target" "completed" [turnItem "old-item" "an older answer"]
    atomically (Turn.mergeSnapshot observer key oldHistory)
    lagging <- nativeTurn "target" "inProgress" []
    atomically (Turn.mergeSnapshot observer key lagging)
    final <- readView key
    readyView final @?= Just Turn.FinishedWaiting
    jsonField (render key final) "finalMessage" @?= Just (String "the live answer")
    jsonField (render key final) "pendingRequests" @?= Just (toJSON ([] :: [Value])))
  expectJust =<< Turn.watchSubmission observer waitThread (\submission -> do
    next <- nativeTurn "next" "inProgress" []
    _ <- atomically (Turn.acknowledgeTurn submission next)
    readView nextKey >>= \view -> readyView view @?= Nothing
    markApproval
    turnEvent "turn/completed" "target" "completed" []
    readView nextKey >>= \view -> readyView view @?= Just Turn.NeedsAttention)
  (_, oldest) <- turnIdentifiers "completed-thread" "1"
  atomically (Turn.readTurn observer oldest) >>= \recent ->
    assertBool "Finished-cache pressure must evict only old finished records" (maybe True (const False) recent)

testAcknowledgedDisconnect :: IO ()
testAcknowledgedDisconnect = do
  WireFixture wire rx _ <- newWireFixture
  registry <- expectRight (buildRegistry (bundle [request "thread/list" False Nothing]))
  (thread, key) <- turnIdentifiers "acknowledged-thread" "acknowledged-turn"
  withTestConnection wire (const (pure ())) $ \connection worker -> do
    let observer = turnObserver connection
    ack <- nativeTurn "acknowledged-turn" "inProgress" []
    known <- expectJust =<< Turn.watchSubmission observer thread (\submission -> do
      emitObservation observer "thread/status/changed" (object ["threadId" .= thread,
        "status" .= object ["type" .= String "active", "activeFlags" .= [String "waitingOnApproval"]]])
      emitObservation observer "error" (object ["threadId" .= thread, "turnId" .= String "acknowledged-turn",
        "willRetry" .= False, "error" .= object ["message" .= String "preserved evidence"]])
      atomically (Turn.acknowledgeTurn submission ack))
    observed <- expectJust =<< atomically (Turn.readTurn observer key)
    readyView observed @?= Just Turn.NeedsAttention
    atomically (writeTQueue rx (Left "disconnect directly after acknowledgement"))
    _ <- waitCatch worker
    forM_ [0, 5 :: Int] $ \millis -> do
      let args = KM.fromList ["threadId" .= thread, "turnId" .= String "acknowledged-turn", "timeoutMs" .= millis]
      (budget, _) <- expectRight (TurnControl.parseWait args)
      result <- TurnControl.waitForTurn 2 (pure Nothing) (Just (connection, registry)) known key budget
      jsonField result "threadId" @?= Just (String "acknowledged-thread")
      jsonField result "turnId" @?= Just (String "acknowledged-turn")
      jsonField result "status" @?= Just (String "inProgress")
      jsonField result "observation" @?= Just (String "lost")
      jsonField result "waitOutcome" @?= Just (String "observationLost")
      jsonField result "threadAttention" @?= Just (toJSON ([] :: [Value]))
      jsonField result "action" @?= Just Null

    WireFixture fresh _ _ <- newWireFixture
    withTestConnection fresh (const (pure ())) $ \next _ -> do
      _ <- expectJust =<< Turn.watchSubmission (turnObserver next) thread (\submission ->
        atomically (Turn.acknowledgeTurn submission ack))
      let args = KM.fromList ["threadId" .= thread, "turnId" .= String "acknowledged-turn", "timeoutMs" .= (0 :: Int)]
      (budget, _) <- expectRight (TurnControl.parseWait args)
      let current = Just (next, registry)
      result <- TurnControl.waitForTurn 2 (pure current) current known key budget
      jsonField result "status" @?= Just (String "inProgress")
      jsonField result "observation" @?= Just (String "observing")
      jsonField result "error" @?= Just (object ["message" .= String "preserved evidence"])
      jsonField result "threadAttention" @?= Just (toJSON ([] :: [Value]))
      jsonField result "action" @?= Just Null

testHistoryHorizon :: IO ()
testHistoryHorizon = do
  WireFixture wire rx tx <- newWireFixture
  registry <- expectRight (buildRegistry (bundle [request "thread/turns/list" True (Just objectType)]))
  let args = KM.fromList ["threadId" .= String "stored", "turnId" .= String "very-old", "timeoutMs" .= (3000 :: Int)]
  (budget, key) <- expectRight (TurnControl.parseWait args)
  withTestConnection wire (const (pure ())) $ \connection _ -> do
    let active = Just (connection, registry)
    withAsync (TurnControl.waitForTurn 2 (pure active) active Turn.emptyKnowledge key budget) $ \result -> do
      forM_ ["page-2", "page-3", "page-4" :: Text] $ \next -> do
        wireRequest <- nextRequest tx
        requestMethod wireRequest @?= "thread/turns/list"
        respond rx (requestId wireRequest) (object ["data" .= ([] :: [Value]), "nextCursor" .= next])
      value <- wait result
      jsonField value "waitOutcome" @?= Just (String "observationLost")
      case jsonField value "diagnostic" of
        Just (String reason) -> hasText "48 turns" reason
        _ -> fail "Expected a history budget diagnostic"
      atomically (isEmptyTQueue tx) >>= assertBool "The wait requested an extra history page"

readyView :: Turn.TurnView -> Maybe Turn.WaitOutcome
readyView view = Turn.observationReady (Turn.knowledgeOf view) (Just view)

testObservationReclaim :: IO ()
testObservationReclaim = do
  observer <- atomically Turn.newObserver
  (thread, first) <- turnIdentifiers "missing-completions" "1"
  (_, second) <- turnIdentifiers "missing-completions" "2"
  (_, recent) <- turnIdentifiers "missing-completions" "200"
  let start n = do
        native <- nativeTurn n "inProgress" []
        expectJust =<< Turn.watchSubmission observer thread (\submission ->
          void (atomically (Turn.acknowledgeTurn submission native)))
  start "1"
  expectJust =<< Turn.watchTurn observer first (do
    forM_ [2 .. 200 :: Int] (start . T.pack . show)
    firstView <- expectJust =<< atomically (Turn.readTurn observer first)
    assertBool "A held observation was evicted" (Turn.hasStatus (Turn.knowledgeOf firstView))
    secondView <- atomically (Turn.readTurn observer second)
    assertBool "An unleased observation without completion was never reclaimed" (maybe True (const False) secondView)
    recentView <- expectJust =<< atomically (Turn.readTurn observer recent)
    assertBool "A new submission lost its observation" (Turn.hasStatus (Turn.knowledgeOf recentView)))

testAnswerEvidence :: IO ()
testAnswerEvidence = do
  observer <- atomically Turn.newObserver
  (thread, key) <- turnIdentifiers "evidence-thread" "answer"
  let native ident itemView items =
        case fromJSON (object (["id" .= String ident, "status" .= String "completed", "items" .= (items :: [Value])]
                                ++ ["itemsView" .= String tag | Just tag <- [itemView]])) of
          Success turn -> pure turn
          Error reason -> fail reason
      render wanted = do
        view <- expectJust =<< atomically (Turn.readTurn observer wanted)
        pure (Turn.renderTurn wanted Turn.Snapshot Turn.Observing (Turn.knowledgeOf view) (Just view) Nothing)
      summarize = native "answer" (Just "summary") [turnItem "old" "candidate"]
      complete = native "answer" (Just "full") [turnItem "new" "full history answer"]
  expectJust =<< Turn.watchTurn observer key (do
    summarize >>= atomically . Turn.mergeSnapshot observer key
    complete >>= atomically . Turn.mergeSnapshot observer key
    summarize >>= atomically . Turn.mergeSnapshot observer key
    value <- render key
    jsonField value "finalMessage" @?= Just (String "full history answer")
    emitObservation observer "item/completed" (object ["threadId" .= thread, "turnId" .= String "answer",
      "item" .= turnItem "realtime" "complete realtime answer"])
    complete >>= atomically . Turn.mergeSnapshot observer key
    live <- render key
    jsonField live "finalMessage" @?= Just (String "complete realtime answer"))
  let cases =
        [ ("implicit", Nothing, [], "notYetObserved")
        , ("unknown", Just "full", [object ["type" .= String "newItem"]], "notYetObserved")
        , ("malformed", Just "full", [object ["type" .= String "agentMessage", "phase" .= String "final_answer"]], "notYetObserved")
        , ("non-answer", Just "full", [object ["type" .= String "userMessage"]], "noAnswer")
        ]
  forM_ cases $ \(ident, completeness, items, expected) -> do
    (_, fresh) <- turnIdentifiers "evidence-thread" ident
    expectJust =<< Turn.watchTurn observer fresh (do
      native ident completeness items >>= atomically . Turn.mergeSnapshot observer fresh
      result <- render fresh
      jsonField result "answerAvailability" @?= Just (String expected))
