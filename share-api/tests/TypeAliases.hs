{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- Run against a disposable local Share database with all migrations applied.
-- Every fixture is rolled back, including on a failed assertion.
module Main (main) where

import Control.Lens (toListOf, traversed)
import Control.Monad (forM_, unless, void)
import Data.Bifunctor (bimap)
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Share.App qualified as App
import Share.Backend qualified as Backend
import Share.BackgroundJobs.Search.DefinitionSync qualified as Search
import Share.BackgroundJobs.Search.DefinitionSync.Types (Arity (..), DefnSearchToken (..), OccurrenceKind (..))
import Share.Codebase qualified as Codebase
import Share.Codebase.CodeCache qualified as Cache
import Share.Codebase.Types (CodebaseEnv (..))
import Share.Env qualified as Env
import Share.IDs (UserId)
import Share.NamespaceDiffs qualified as Diffs
import Share.Postgres qualified as PG
import Share.Postgres.Causal.Queries qualified as Causal
import Share.Postgres.Cursors qualified as Cursor
import Share.Postgres.NameLookups.Queries qualified as Lookups
import Share.Postgres.NamesPerspective.Ops qualified as NPOps
import Share.Postgres.Sync.Queries qualified as Sync
import Share.Utils.Postgres (RawLazyBytes (..))
import Share.Web.UCM.Sync.Impl qualified as Download
import Share.Web.UCM.SyncV2.Queries qualified as Streaming
import System.Environment (lookupEnv)
import U.Codebase.Branch qualified as Branch
import U.Codebase.Decl qualified as Decl
import U.Codebase.HashTags (BranchHash (..))
import U.Codebase.Reference qualified as R2
import U.Codebase.Referent qualified as Referent
import U.Codebase.Sqlite.LocalIds qualified as LocalIds
import U.Codebase.Sqlite.Queries qualified as Q
import U.Codebase.Sqlite.Serialization qualified as Serialization
import U.Codebase.TypeAlias qualified as Alias2
import U.Util.Serialization (putBytes)
import Unison.Builtin qualified as Builtin
import Unison.Codebase.Editor.DisplayObject (DisplayObject (..))
import Unison.Codebase.SqliteCodebase.Conversions qualified as Cv
import Unison.FileParsers qualified as Files
import Unison.Hash32 qualified as Hash32
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.LabeledDependency qualified as LD
import Unison.Merge qualified as Merge
import Unison.Merge.Diffblob qualified as Diffblob
import Unison.Merge.TypeDefinition qualified as TD
import Unison.Parser.Ann (Ann (External))
import Unison.Parsers qualified as Parsers
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Result qualified as Result
import Unison.Server.Types (Suffixify (..))
import Unison.Symbol (Symbol)
import Unison.Sync.Common qualified as Common
import Unison.Sync.EntityValidation qualified as Validation
import Unison.Sync.Types qualified as Wire
import Unison.SyncV2.Types qualified as SyncV2
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.NameSegment qualified as Segment
import Unison.Syntax.Parser qualified as Parser
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.TypeAlias qualified as Alias
import Unison.UnconflictedLocalDefnsView qualified
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.AnnotatedText (AnnotatedText (..), Segment (..))
import Unison.Util.Defns qualified as Defns
import Unison.Var qualified as Var

main :: IO ()
main = do
  deployment <- lookupEnv "SHARE_DEPLOYMENT"
  unless (deployment == Just "local") $ fail "Type-alias integration tests require SHARE_DEPLOYMENT=local"
  let parsing = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing mempty False
      parsed = runIdentity (Parsers.parseFile "aliases.u" "type alias Count = Nat\ntype alias Outer = Count\ntype alias Box a = [a]\ntype alias Convert = Boolean -> Nat" parsing) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann)
  file <- either (fail . show) pure parsed
  let implicitParsing = parsing {Parser.allowImplicitSyntax = True}
      source = "type alias Callback = Boolean => Nat -> Nat\ntype alias AliasCallback = Callback\nstructural type Handler = Handler (Nat => Nat)\nstructural class Counter = { value : Nat }\ngiven counter : Counter = Counter.Counter 17\npicked : Nat\npicked = Counter.value"
      parsedClass = runIdentity (Parsers.parseFile "counter.u" source implicitParsing) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann)
  classFile <- either (fail . show) pure parsedClass
  let tcEnv = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes implicitParsing) [] (const (pure Builtin.typeLookup)) classFile)
  checked <- case Files.synthesizeFileWithGivens tcEnv [] classFile of
    Result.Result _ (Just result) -> pure result
    _ -> fail "failed to check the dictionary fixture"
  Env.withEnv \env -> do
    result <- App.runAppM env (PG.tryRunTransaction (checkAliases file checked))
    case result of
      Left "passed" -> putStrLn "Alias and implicit arrow storage, sync, rendering, search and diff tests passed (fixtures rolled back)."
      Left failure -> fail failure
      Right () -> fail "Test transaction unexpectedly committed"

check :: String -> Bool -> PG.Transaction String ()
check message condition = unless condition (PG.rollback message)

checkAliases :: UF.UnisonFile Symbol Ann -> UF.TypecheckedUnisonFile Symbol Ann -> PG.Transaction String ()
checkAliases file checked = do
  owner <- newUser "alias-test-owner"
  stranger <- newUser "alias-test-stranger"
  let codebase = CodebaseEnv owner
      other = CodebaseEnv stranger
      names = UF.toNames file <> Builtin.names
      pped = PPED.makePPED (PPE.namer names) (PPE.suffixifyByHash names)
      entry name = UF.typeAliasesId file Map.! Var.named name
      count = entry "Count"
      outer = entry "Outer"
      box = entry "Box"
      convert = entry "Convert"
      entries = [count, outer, box, convert]
      hashes = map (hashOf . fst) entries
      countHash = hashOf (fst count)
      outerHash = hashOf (fst outer)
      wireEntries = [(hashOf ref, (if ref == fst box then wireAliasWithPadding else wireAlias) alias) | (ref, alias) <- [outer, box, convert, count]]
      otherEntries = [(hashOf ref, (if ref == fst count then wireAliasWithPadding else wireAlias) alias) | (ref, alias) <- [outer, box, convert, count]]
  -- Stage a dependent before its dependency. This exercises the real typed
  -- temp-entity codec, enum mapping, and missing-dependency bookkeeping.
  forM_ (wireEntries <> otherEntries) \(hash, entity) ->
    check "padded alias fixture failed ordinary upload validation" (isNothing (Validation.validateEntity hash entity))
  Sync.saveTempEntities codebase wireEntries
  ready <- Sync.getEntitiesReadyToFlush codebase
  check "outer alias became flushable before its dependency" (outerHash `notElem` ready)
  check "builtin-only alias was not flushable" (countHash `elem` ready)
  flush codebase countHash
  countKind <-
    PG.queryExpect1Col @Text
      [PG.sql|
    SELECT kind::text FROM main_hashes_for_user WHERE user_id = #{owner} AND hash = #{countHash}
  |]
  check "alias lost its entity kind after flushing" (countKind == "type_alias_component")
  readyAfterCount <- Sync.getEntitiesReadyToFlush codebase
  check "dependent alias did not become flushable" (outerHash `elem` readyAfterCount)
  flush codebase outerHash
  flush codebase (hashOf (fst box))
  flush codebase (hashOf (fst convert))
  forM_ entries \(ref, original) -> do
    downloaded <- Sync.expectEntity codebase (hashOf ref)
    check "downloaded alias no longer validates against its hash" (isNothing (Validation.validateEntity (hashOf ref) downloaded))
    loaded <- Codebase.loadV1TypeAliasesByRefIdsOf codebase id ref
    check "alias parameters or body changed during persistence" (fmap (Alias.amap (const ())) loaded == Just (Alias.amap (const ()) original))
    absent <- Codebase.loadV1TypeAliasesByRefIdsOf other id ref
    check "alias body leaked across owners" (isNothing absent)
    declaration <- Codebase.loadV1TypeDeclarationsByRefIdsOf codebase id ref
    check "alias was decoded as a declaration" (isNothing declaration)
    -- Sync v2 has a separate serialized-component download path.
    checkSerialized owner (hashOf ref) downloaded
  -- Copy through public wire form into a second owner's codebase, exercising
  -- global local-reference reuse alongside owner-specific byte ownership.
  -- Equivalent valid uploads may use different local-table layouts. Both
  -- first and later owners must get bytes compatible with shared local IDs.
  Sync.saveTempEntities other otherEntries
  forM_ hashes (flush other)
  forM_ entries \(ref, original) -> do
    copied <- Codebase.loadV1TypeAliasesByRefIdsOf other id ref
    check "alias changed when copied to another owner" (fmap (Alias.amap (const ())) copied == Just (Alias.amap (const ()) original))
    downloaded <- Sync.expectEntity other (hashOf ref)
    check "second owner's download has incompatible local tables" (isNothing (Validation.validateEntity (hashOf ref) downloaded))
    checkSerialized stranger (hashOf ref) downloaded
  definitions <- Codebase.loadV1TypeDefinitionsByRefIdsOf codebase traversed (map fst entries)
  check "generic definition loader dropped an alias" (all (\case Just (TD.Alias _) -> True; _ -> False) definitions)
  header <- Backend.typeDeclHeader codebase (PPED.suffixifiedPPE pped) (Reference.fromId (fst count))
  check "alias header was not rendered" (rendered header == Just "type alias Count")
  let outerRef = Reference.fromId (fst outer)
      outerDisplay = UserObject (TD.Alias (snd outer))
      renderedDefinitions = Backend.typesToSyntax (Suffixify True) 80 pped [(outerRef, outerDisplay)]
      dependencies = Backend.definitionResultsDependencies (Backend.DefinitionResults mempty (Map.singleton outerRef outerDisplay) [])
  check "alias body was not rendered" (map (rendered . snd) renderedDefinitions == [Just "type alias Outer = Count"])
  check "alias display lost body dependencies" (dependencies == Set.fromList [LD.TypeReference outerRef, LD.TypeReference (Reference.fromId (fst count))])
  constructors <-
    PG.queryExpect1Col @Int64
      [PG.sql|
    SELECT count(*) FROM constructors c JOIN types t ON t.id = c.type_id
      WHERE t.kind = 'alias'
  |]
  check "aliases acquired constructors" (constructors == 0)
  -- Diff two versions of the same name using the production name lookup,
  -- coherency check, hydration, and syntactic hashing paths.
  let resultType = Type.arrow External (Type.nat External) (Type.nat External)
      explicit = Type.arrow External (Type.boolean External) resultType
      implicit = Type.implicitArrow External (Type.boolean External) resultType
      (tokens, arity) = Search.typeSigTokens implicit
      upload env user typ = do
        let (ref, entity) = wireFunction typ
            hash = hashOf ref
        check "term upload failed validation" (isNothing (Validation.validateEntity hash entity))
        Sync.saveTempEntities env [(hash, entity)]
        flush env hash
        downloaded <- Sync.expectEntity env hash
        check "downloaded term failed validation" (isNothing (Validation.validateEntity hash downloaded))
        checkSerialized user hash downloaded
        loaded <- Codebase.loadV1TermAndTypeByRefIdsOf env id ref
        check "arrow changed during storage" (fmap snd loaded == Just typ)
        pure ref
  check "implicit premise increased the visible arity" (arity == Arity 1 && snd (Search.typeSigTokens explicit) == Arity 2)
  check "constraint not searchable" (Set.member (TypeMentionToken Type.booleanRef (Count 1)) tokens)
  check "constraint indexed as a result" (Set.notMember (TypeMentionToken Type.booleanRef ReturnPosition) tokens)
  check "actual result not indexed" (Set.member (TypeMentionToken Type.natRef ReturnPosition) tokens)
  let AnnotatedText signature = Backend.formatSuffixedType pped 80 implicit
  check "implicit signature rendered incorrectly" (foldMap segment signature == "Boolean => Nat -> Nat")
  explicitRef <- upload codebase owner explicit
  implicitRef <- upload other stranger implicit
  check "missing feature header enabled implicit arrows" (not (Download.supportsImplicitArrows Nothing))
  check "feature name matched a substring" (not (Download.supportsImplicitArrows (Just "no-implicit-arrows")))
  check "feature list ignored implicit arrows" (Download.supportsImplicitArrows (Just "other, implicit-arrows , future"))
  blocked <- Sync.firstImplicitComponent other [hashOf implicitRef]
  check "legacy client could download an implicit term" (blocked == Just (hashOf implicitRef, True))
  allowed <- Sync.firstImplicitComponent codebase [hashOf explicitRef, hashOf implicitRef]
  check "explicit term blocked by a different owner's implicit term" (isNothing allowed)
  check "explicit and implicit arrows hash identically" (explicitRef /= implicitRef)
  hidden <- Codebase.loadV1TermAndTypeByRefIdsOf codebase id implicitRef
  check "implicit definition leaked across owners" (isNothing hidden)
  -- Test markers separately so they cannot account for the arrow-only diff.
  let termName = Segment.unsafeParseText "choose"
      typeName = Segment.unsafeParseText "Measure"
      namespaceFor env termRef typeRef givenMarks classMarks =
        Causal.saveV2BranchShallow env $
          Branch.Branch
            (Map.singleton termName (Map.singleton (Referent.Ref (Reference.fromId termRef)) (pure (Branch.MdValues givenMarks))))
            (Map.singleton typeName (Map.singleton (Reference.fromId typeRef) (pure (Branch.MdValues classMarks))))
            mempty
            mempty
      given = Set.singleton (Reference.Builtin "Builtin.Given")
      klass = Set.singleton (Reference.Builtin "Builtin.Class")
  (old, _) <- namespaceFor codebase explicitRef (fst count) mempty mempty
  (new, unmarkedHash) <- namespaceFor other implicitRef (fst convert) mempty mempty
  (marked, markedHash@(BranchHash h)) <- namespaceFor other implicitRef (fst convert) given klass
  check "markers did not affect namespace identity" (markedHash /= unmarkedHash && marked /= new)
  markedBranch <- Causal.expectNamespace marked
  termMarks <- (Branch.terms markedBranch Map.! termName) Map.! Referent.Ref (Reference.fromId implicitRef)
  typeMarks <- (Branch.types markedBranch Map.! typeName) Map.! Reference.fromId (fst convert)
  check "namespace lost the given marker" (termMarks == Branch.MdValues given)
  check "namespace lost the class marker" (typeMarks == Branch.MdValues klass)
  namespace <- Sync.expectEntity other (Hash32.fromHash h)
  check "marked namespace failed sync validation" (isNothing (Validation.validateEntity (Hash32.fromHash h) namespace))
  let expectedMarks = (Set.singleton (Name.unsafeParseText "choose"), Set.singleton (Name.unsafeParseText "Measure"))
  markerDiff <- Lookups.changedMarkers new marked
  check "marker additions missing from diff" (markerDiff == expectedMarks)
  removal <- Lookups.changedMarkers marked new
  check "marker removals missing from diff" (removal == expectedMarks)
  replaced <- Lookups.changedMarkers old marked
  check "reference changes duplicated as marker edits" (replaced == mempty)
  let markerRoots = Merge.TwoOrThreeWay (Just new) new marked
  markerReceipts <- traverse Lookups.ensureNameLookupForBranchId markerRoots
  markerResult <- PG.catchTransaction $
    Cache.withCodeCache other \cache ->
      Diffs.computeThreeWayNamespaceDiff (Merge.TwoWay other other) cache cache markerRoots markerReceipts
  case markerResult of
    Left _ -> PG.rollback "marker-only namespace diff failed"
    Right d -> do
      let tree = Diffs.makeNamespaceDiffTree markerDiff d.defns.lca.defns d.diffsFromLCA.bob d.propagatedUpdates.bob d.simpleRenames.bob
      check "given missing from rendered diff tree" (toListOf Diffs.namespaceTreeDiffTermDiffs_ tree == [Name.unsafeParseText "choose"])
      check "class missing from rendered diff tree" (toListOf Diffs.namespaceTreeDiffTypeDiffs_ tree == [Name.unsafeParseText "Measure"])
  let roots = Merge.TwoOrThreeWay (Just old) old new
  receipts <- traverse Lookups.ensureNameLookupForBranchId roots
  result <- PG.catchTransaction $
    Cache.withCodeCache codebase \alice ->
      Cache.withCodeCache other \bob ->
        Diffs.computeThreeWayNamespaceDiff (Merge.TwoWay codebase other) alice bob roots receipts
  case result of
    Left _ -> PG.rollback "alias namespace diff failed"
    Right diff -> do
      check "alias change missing from namespace diff" (Map.member (Name.unsafeParseText "Measure") (Defns.types diff.diffsFromLCA.bob))
      check "arrow-only change missing from namespace diff" (Map.member (Name.unsafeParseText "choose") (Defns.terms diff.diffsFromLCA.bob))
      fast <-
        Diffblob.makeFastForwardDiffblob
          (const (pure diff.hydratedNarrowedDefns))
          (const (pure (Merge.Updated names names)))
          (Merge.Updated diff.defns.alice diff.defns.bob)
          diff.libdeps
          (Merge.Updated diff.declNameLookups.alice diff.declNameLookups.bob)
      check "arrow-only change classified as propagation on fast-forward" (Map.member (Name.unsafeParseText "choose") (Defns.terms fast.diffsFromLCA.bob))
  -- The class declaration references only itself and the builtin Nat.
  let (classId@(Reference.Id classHash _), classDecl) = UF.dataDeclarationsId' checked Map.! Var.named "Counter"
      classRef = Reference.fromId classId
      rawDecl = Cv.decl1to2 classHash (Right classDecl)
      localDecl = Decl.rmap (bimap (\name -> if name == "Nat" then 0 else error "unexpected builtin") (fmap (const (error "unexpected dependency")))) rawDecl
      classEntity = Wire.DC (Wire.DeclComponent [(Wire.LocalIds ["Nat"] [], putBytes Serialization.putDeclElement localDecl)])
      classNames = UF.typecheckedToNames checked <> Builtin.names
      sourceEnv = PPED.makePPED (PPE.namer classNames) (PPE.suffixifyByHash classNames)
      uploadOne ref entity = do
        let hash = hashOf ref
        check "invalid dictionary fixture" (isNothing (Validation.validateEntity hash entity))
        Sync.saveTempEntities other [(hash, entity)]
        flush other hash
      uploadBinding key = do
        let (_, rid, _, body, ty) = UF.hashTermsId checked Map.! Var.named key
        uploadOne rid (wireTerm rid body ty)
        pure (Reference.fromId rid)
  -- The public type is Nat. Only an annotation inside the stored body
  -- requires an implicit-aware decoder.
  let nat = Type.nat External
      arg = Var.named "d"
      identity = Term.lam External (External, arg) (Term.var External arg)
      qualified = Term.ann External identity (Type.implicitArrow External nat nat)
      applied = Term.app External qualified (Term.nat External 42)
      name = Var.named "applied" :: Symbol
      (appliedId, _, _, _) = Hashing.crashOnHashingWarning (Hashing.hashTermComponents (Map.singleton name (applied, nat, ()))) Map.! name
  uploadOne appliedId (wireTerm appliedId applied nat)
  annotation <- Sync.firstImplicitComponent other [hashOf appliedId]
  check "nested term annotation escaped detection" (annotation == Just (hashOf appliedId, True))
  let (handlerId@(Reference.Id handlerHash _), handler) = UF.dataDeclarationsId' checked Map.! Var.named "Handler"
      handlerDecl = Cv.decl1to2 handlerHash (Right handler)
      localHandler = Decl.rmap (bimap (\builtin -> if builtin == "Nat" then 0 else error "unexpected builtin") (fmap (const (error "unexpected dependency")))) handlerDecl
  uploadOne handlerId (Wire.DC (Wire.DeclComponent [(Wire.LocalIds ["Nat"] [], putBytes Serialization.putDeclElement localHandler)]))
  constructor <- Sync.firstImplicitComponent other [hashOf handlerId]
  check "implicit arrow inside constructor escaped detection" (constructor == Just (hashOf handlerId, False))
  let callback = UF.typeAliasesId' checked Map.! Var.named "Callback"
      nestedCallback = UF.typeAliasesId' checked Map.! Var.named "AliasCallback"
      (callbackId, callbackEntity) = wireFunction (Type.ref External (Reference.fromId (fst nestedCallback)))
  forM_ [callback, nestedCallback] $ \(rid, a) -> uploadOne rid (wireAlias a)
  blockedAlias <- Sync.firstImplicitComponent other [hashOf (fst nestedCallback), hashOf (fst callback)]
  check "implicit arrow in alias body escaped detection" (blockedAlias == Just (hashOf (fst callback), False))
  allowedAlias <- Sync.firstImplicitComponent other [hashOf (fst nestedCallback)]
  check "indirect reference incorrectly flagged as an implicit encoding" (isNothing allowedAlias)
  uploadOne callbackId callbackEntity
  -- Neither visible definition contains the tag. The only unsupported
  -- encoding is in the transitive dependency of AliasCallback.
  (root, _) <- namespaceFor other callbackId (fst nestedCallback) mempty mempty
  (causal, _) <- Causal.saveCausal other Nothing Nothing root mempty
  cursor <- Streaming.allSerializedDependenciesOfCausalCursor other causal mempty False
  first <- Cursor.fetchN cursor 1
  check "stream would emit data before the unsupported dependency" $
    case maybe [] toList first of
      [(_, hash, Just False)] -> hash == hashOf (fst callback)
      _ -> False
  uploadOne classId classEntity
  _ <- uploadBinding "Counter.value"
  dictionaryRef <- uploadBinding "counter"
  pickedRef <- uploadBinding "picked"
  let termMapping n ref marks = (Segment.unsafeParseText n, Map.singleton (Referent.Ref ref) (pure (Branch.MdValues marks)))
      sourceBranch =
        Branch.Branch
          (Map.fromList [termMapping "counter" dictionaryRef given, termMapping "picked" pickedRef mempty])
          (Map.singleton (Segment.unsafeParseText "Counter") (Map.singleton classRef (pure (Branch.MdValues klass))))
          mempty
          mempty
  (sourceRoot, _) <- Causal.saveV2BranchShallow other sourceBranch
  np <- NPOps.namesPerspectiveForRoot sourceRoot
  let counterName = Name.unsafeParseText "counter"
      pickedName = Name.unsafeParseText "picked"
      className = Name.unsafeParseText "Counter"
  scoped <- Lookups.markedDefinitions sourceRoot [(counterName, dictionaryRef), (counterName, pickedRef), (pickedName, dictionaryRef), (className, classRef)]
  check "a marker escaped its exact name/reference pair" (scoped == (Set.singleton (counterName, dictionaryRef), Set.singleton (className, classRef)))
  Cache.withCodeCache other \cache -> do
    termInputs <- Backend.displayTermsOf cache traversed [dictionaryRef, pickedRef]
    results <- Backend.renderTerms cache np (Suffixify False) 80 sourceEnv (zip3 [Just counterName, Just pickedName] [dictionaryRef, pickedRef] termInputs)
    let linesOf = map (maybe "" id . rendered) results
    case linesOf of
      [dictionary, call] -> do
        check ("missing given in " <> show dictionary) ("given counter" `Text.isInfixOf` dictionary)
        check ("lost dictionary call in " <> show call) ("give " `Text.isInfixOf` call && "counter" `Text.isInfixOf` call)
      _ -> PG.rollback "wrong number of displayed terms"
    let callbackRef = Reference.fromId callbackId
    callbackInput <- Backend.displayTermsOf cache id callbackRef
    callbacks <- Backend.renderTerms cache np (Suffixify False) 80 sourceEnv [(Nothing, callbackRef, callbackInput)]
    check ("implicit binder lost under alias " <> show (map rendered callbacks)) (any (maybe False (Text.isInfixOf "give ") . rendered) callbacks)
    displayClass <- Backend.displayTypesOf cache id classRef
    classes <- Backend.renderTypes np (Suffixify False) 80 sourceEnv (const (pure sourceEnv)) [(Just className, classRef, displayClass)]
    check ("missing class marker or getter in " <> show (map rendered classes)) (any (maybe False (\t -> "class Counter" `Text.isInfixOf` t && "value" `Text.isInfixOf` t) . rendered) classes)
  PG.rollback "passed"
  where
    checkSerialized owner hash entity = do
      stored <-
        PG.queryExpect1Col @Bool
          [PG.sql|
        SELECT EXISTS (
          SELECT FROM serialized_components sc
            JOIN component_hashes ch ON ch.id = sc.component_hash_id
            JOIN bytes b ON b.id = sc.bytes_id
          WHERE sc.user_id = #{owner} AND ch.base32 = #{hash}
            AND b.bytes = #{serializedBytes entity}
        )
      |]
      check "sync v2 bytes differ from the canonical download" stored
    newUser handle =
      PG.queryExpect1Col @UserId
        [PG.sql|
      INSERT INTO users (handle, primary_email, email_verified)
        VALUES (#{handle :: Text}, #{handle <> "@example.invalid" :: Text}, false) RETURNING id
    |]
    flush codebase hash =
      Sync.tryPopFlushableTempEntity codebase hash >>= \case
        Nothing -> PG.rollback "expected a flushable entity"
        Just (actualHash, entity) -> void (Sync.saveTempEntityInMain codebase actualHash entity)
    rendered = \case
      UserObject (AnnotatedText segments) -> Just (foldMap segment segments)
      _ -> Nothing

-- Hold the body fixed so only the arrow changes between the two namespaces.
wireFunction :: Type.Type Symbol Ann -> (Reference.Id, Wire.Entity Text Hash32.Hash32 Hash32.Hash32)
wireFunction typ =
  let name = Var.named "choose" :: Symbol
      x = Var.named "x"
      body = Term.lam External (External, Var.named "dictionary") (Term.lam External (External, x) (Term.var External x))
      hashed = Hashing.crashOnHashingWarning (Hashing.hashTermComponents (Map.singleton name (body, typ, ())))
      (ref, _, _, _) = hashed Map.! name
   in (ref, wireTerm ref body typ)

wireTerm :: Reference.Id -> Term.Term Symbol Ann -> Type.Type Symbol Ann -> Wire.Entity Text Hash32.Hash32 Hash32.Hash32
wireTerm (Reference.Id h _) body typ =
  case runIdentity (Q.c2xTerm pure (pure . Hash32.fromHash) (Cv.term1to2 h body) (Just (Cv.ttype1to2 typ))) of
    (LocalIds.LocalIds texts hashes, tm, Just ty) ->
      Wire.TC (Wire.TermComponent [(Wire.LocalIds (toList texts) (toList hashes), putBytes Serialization.putTermAndType (tm, ty))])
    _ -> error "missing type in term fixture"

hashOf :: Reference.Id -> Hash32.Hash32
hashOf (Reference.Id hash _) = Hash32.fromHash hash

-- Localize references just as a source codebase does before sync. Param names
-- remain in the serialized entry; builtin names and derived hashes use tables.
wireAlias :: Alias.TypeAlias Symbol Ann -> Wire.Entity Text Hash32.Hash32 Hash32.Hash32
wireAlias = wireAliasUsing []

wireAliasWithPadding :: Alias.TypeAlias Symbol Ann -> Wire.Entity Text Hash32.Hash32 Hash32.Hash32
wireAliasWithPadding = wireAliasUsing ["unused"]

wireAliasUsing :: [Text] -> Alias.TypeAlias Symbol Ann -> Wire.Entity Text Hash32.Hash32 Hash32.Hash32
wireAliasUsing extraTexts alias =
  let converted = Cv.typeAlias1to2 alias
      dependencies = Set.toList (Alias2.dependencies converted)
      texts = extraTexts <> Set.toList (Set.fromList [name | R2.ReferenceBuiltin name <- dependencies])
      hashes = Set.toList (Set.fromList [hash | R2.ReferenceDerived (R2.Id hash _) <- dependencies])
      index xs value = fromIntegral (length (takeWhile (/= value) xs))
      local = Alias2.rmap (bimap (index texts) (index hashes)) converted
   in Wire.TAC (Wire.TypeAliasComponent (Wire.LocalIds texts (map Hash32.fromHash hashes)) (putBytes Serialization.putTypeAliasEntry local))

serializedBytes :: Wire.Entity Text Hash32.Hash32 Hash32.Hash32 -> RawLazyBytes
serializedBytes entity = case SyncV2.serialiseCBORBytes (Common.entityToTempEntity id entity) of
  SyncV2.CBORBytes bytes -> RawLazyBytes bytes
