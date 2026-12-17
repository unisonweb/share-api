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

import Control.Lens (traversed)
import Control.Monad (forM_, unless, void)
import Data.Bifunctor (bimap)
import Data.Functor.Identity (runIdentity)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Share.App qualified as App
import Share.Backend qualified as Backend
import Share.Codebase qualified as Codebase
import Share.Codebase.CodeCache qualified as Cache
import Share.Codebase.Types (CodebaseEnv (..))
import Share.Env qualified as Env
import Share.IDs (UserId)
import Share.NamespaceDiffs qualified as Diffs
import Share.Postgres qualified as PG
import Share.Postgres.IDs (BranchHashId)
import Share.Postgres.NameLookups.Queries qualified as Lookups
import Share.Postgres.Sync.Queries qualified as Sync
import Share.Utils.Postgres (RawLazyBytes (..))
import System.Environment (lookupEnv)
import U.Codebase.Reference qualified as R2
import U.Codebase.Sqlite.Serialization qualified as Serialization
import U.Codebase.TypeAlias qualified as Alias2
import U.Util.Serialization (putBytes)
import Unison.Builtin qualified as Builtin
import Unison.Codebase.Editor.DisplayObject (DisplayObject (..))
import Unison.Codebase.SqliteCodebase.Conversions qualified as Cv
import Unison.Hash32 qualified as Hash32
import Unison.LabeledDependency qualified as LD
import Unison.Merge qualified as Merge
import Unison.Merge.TypeDefinition qualified as TD
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Server.Types (Suffixify (..))
import Unison.Symbol (Symbol)
import Unison.Sync.Common qualified as Common
import Unison.Sync.EntityValidation qualified as Validation
import Unison.Sync.Types qualified as Wire
import Unison.SyncV2.Types qualified as SyncV2
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.TypeAlias qualified as Alias
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.AnnotatedText (AnnotatedText (..), Segment (..))
import Unison.Util.Defns qualified as Defns
import Unison.Var qualified as Var

main :: IO ()
main = do
  deployment <- lookupEnv "SHARE_DEPLOYMENT"
  unless (deployment == Just "local") $ fail "Type-alias integration tests require SHARE_DEPLOYMENT=local"
  let parsing = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing mempty
      parsed = runIdentity (Parsers.parseFile "aliases.u" "type alias Count = Nat\ntype alias Outer = Count\ntype alias Box a = [a]\ntype alias Convert = Boolean -> Nat" parsing) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann)
  file <- either (fail . show) pure parsed
  Env.withEnv \env -> do
    result <- App.runAppM env (PG.tryRunTransaction (checkAliases file))
    case result of
      Left "passed" -> putStrLn "Type alias storage, sync, ownership, and rendering tests passed (fixtures rolled back)."
      Left failure -> fail failure
      Right () -> fail "Test transaction unexpectedly committed"

check :: String -> Bool -> PG.Transaction String ()
check message condition = unless condition (PG.rollback message)

checkAliases :: UF.UnisonFile Symbol Ann -> PG.Transaction String ()
checkAliases file = do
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
  old <- namespaceFor "a" owner countHash
  new <- namespaceFor "b" stranger (hashOf (fst convert))
  let roots = Merge.TwoOrThreeWay (Just old) old new
  receipts <- traverse Lookups.ensureNameLookupForBranchId roots
  result <- PG.catchTransaction $
    Cache.withCodeCache codebase \alice ->
      Cache.withCodeCache other \bob ->
        Diffs.computeThreeWayNamespaceDiff (Merge.TwoWay codebase other) alice bob roots receipts
  case result of
    Left _ -> PG.rollback "alias namespace diff failed"
    Right diff -> check "alias change missing from namespace diff" (Map.member (Name.unsafeParseText "Measure") (Defns.types diff.diffsFromLCA.bob))
  PG.rollback "passed"
  where
    namespaceFor :: Text -> UserId -> Hash32.Hash32 -> PG.Transaction String BranchHashId
    namespaceFor seed owner hash = do
      root <-
        PG.queryExpect1Col @BranchHashId
          [PG.sql|
        INSERT INTO branch_hashes(base32) VALUES (repeat(#{seed}, 52)) RETURNING id
      |]
      PG.execute_
        [PG.sql|
        INSERT INTO namespaces(namespace_hash_id, contained_terms, deep_contained_terms, contained_types, deep_contained_types, contained_constructors, deep_contained_constructors)
        VALUES (#{root}, 0, 0, 1, 1, 0, 0)
      |]
      PG.execute_ [PG.sql| INSERT INTO namespace_ownership(namespace_hash_id, user_id) VALUES (#{root}, #{owner}) |]
      PG.execute_ [PG.sql| INSERT INTO text(text) VALUES ('Measure') ON CONFLICT DO NOTHING |]
      PG.execute_
        [PG.sql|
        INSERT INTO namespace_types(namespace_hash_id, name_segment_id, type_id)
          SELECT #{root}, name.id, t.id FROM types t
          JOIN component_hashes ch ON t.component_hash_id = ch.id
          CROSS JOIN text name WHERE name.text = 'Measure' AND ch.base32 = #{hash}
      |]
      pure root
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
        Nothing -> PG.rollback "expected a flushable typed alias"
        Just (actualHash, entity) -> void (Sync.saveTempEntityInMain codebase actualHash entity)
    rendered = \case
      UserObject (AnnotatedText segments) -> Just (foldMap segment segments)
      _ -> Nothing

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
