{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module Share.Postgres.NameLookups.Queries
  ( termNamesForRefsWithinNamespaceOf,
    typeNamesForRefsWithinNamespaceOf,
    NameSearchScope (..),
    ShouldSuffixify (..),
    termRefsForExactNamesOf,
    typeRefsForExactNamesOf,
    fuzzySearchTerms,
    fuzzySearchTypes,
    FuzzySearchScore,
    ensureNameLookupForBranchId,

    -- * Cursors
    projectTermsWithinRoot,
    projectTermsWithinRootV1,
    projectTypesWithinRoot,
    projectConstructorCountsWithinRoot,

    -- * Name lookup management
    listNameLookupMounts,
    checkBranchHashNameLookupExists,
    deleteNameLookupsExceptFor,
    markedDefinitions,
    changedMarkers,
  )
where

import Control.Lens hiding (from)
import Data.Foldable qualified as Foldable
import Data.Generics.Product (HasField (..))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Hasql.Decoders qualified as Decoders
import Hasql.Interpolate qualified as Hasql
import Share.Postgres
import Share.Postgres qualified as PG
import Share.Postgres.Cursors (PGCursor)
import Share.Postgres.Cursors qualified as Cursors
import Share.Postgres.Definitions.Types (pgComponentIndex)
import Share.Postgres.IDs
import Share.Postgres.NameLookups.Types
import Share.Postgres.NamesPerspective.Queries qualified as NPQ
import Share.Postgres.NamesPerspective.Types (NamesPerspective, perspectiveCurrentMountBranchHashId, qualifyNameToPerspective)
import Share.Postgres.Refs.Types (PGReference, PGReferent, referenceFields, referentFields)
import Share.Prelude
import Share.Utils.Postgres (ordered)
import U.Codebase.Referent (ConstructorType)
import U.Codebase.Referent qualified as V2
import Unison.Codebase.SqliteCodebase.Conversions qualified as Cv
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment.Internal (NameSegment (..))
import Unison.Reference (TypeReference, TypeReferenceId)
import Unison.Reference qualified as Ref
import Unison.Referent qualified as V1
import Unison.Util.Monoid qualified as Monoid

data ShouldSuffixify = Suffixify | NoSuffixify

data NameSearchScope
  = ProjectDefinitions
  | Dependencies
  | TransitiveDependencies
  deriving (Show, Eq, Ord)

-- | Get the list of term names and suffixifications for a given Referent within a given root namespace perspective.
-- Considers one level of dependencies, but not transitive dependencies.
--
-- If NoSuffixify is provided, the suffixified name will be the same as the fqn.
termNamesForRefsWithinNamespaceOf ::
  (PG.QueryM m) => NamesPerspective m -> Maybe ReversedName -> ShouldSuffixify -> NameSearchScope -> Traversal s t PGReferent [NameWithSuffix] -> s -> m t
termNamesForRefsWithinNamespaceOf np maySuffix shouldSuffixify nameScope trav s = do
  s & asListOf trav \refs -> do
    let refsTable :: [(Int32, Maybe Text, Maybe ComponentHashId, Maybe Int32, Maybe Int32)]
        refsTable =
          zip [0 :: Int32 ..] refs <&> \(ord, ref) ->
            let (refBuiltin, refComponentHash, refComponentIndex, refConstructorIndex) = referentFields ref
             in (ord, refBuiltin, refComponentHash, refComponentIndex, refConstructorIndex)
    PG.queryListCol @[NameWithSuffix]
      [PG.sql|
        WITH refs(ord, referent_builtin, referent_component_hash_id, referent_component_index, referent_constructor_index) AS (
          SELECT * FROM ^{PG.toTable refsTable}
        )
        SELECT (
          -- Need COALESCE because array_agg will return NULL rather than the empty array
          -- if there are no results.
          SELECT COALESCE(array_agg((names.reversed_name, names.suffixified_name) ORDER BY length(names.reversed_name) ASC), '{}')
          FROM term_names_for_ref(
            #{bhId},
            #{namespacePrefix},
            #{reversedNamePrefix},
            #{shouldSuffixifyArg},
            refs.referent_builtin,
            refs.referent_component_hash_id,
            refs.referent_component_index,
            refs.referent_constructor_index,
            #{includeDependencies},
            #{includeTransitiveDependencies}
          ) AS names(reversed_name, suffixified_name)
        ) AS ref_names
        FROM refs
        ORDER BY refs.ord ASC
      |]
      <&> over (traversed . traversed . field @"reversedName") (qualifyNameToPerspective np)
  where
    (includeDependencies, includeTransitiveDependencies) = case nameScope of
      ProjectDefinitions -> (False, False)
      Dependencies -> (True, False)
      TransitiveDependencies -> (True, True)
    -- Look in the current mount.
    bhId = perspectiveCurrentMountBranchHashId np
    shouldSuffixifyArg = case shouldSuffixify of
      Suffixify -> True
      NoSuffixify -> False
    namespacePrefix = toNamespacePrefix mempty
    reversedNamePrefix = case maySuffix of
      Just suffix -> toReversedNamePrefix suffix
      Nothing -> ""

-- | Get the list of type names for a given Reference within a given namespace.
-- Considers one level of dependencies, but not transitive dependencies.
--
-- If NoSuffixify is provided, the suffixified name will be the same as the fqn.
typeNamesForRefsWithinNamespaceOf :: (PG.QueryM m) => NamesPerspective m -> Maybe ReversedName -> ShouldSuffixify -> NameSearchScope -> Traversal s t PGReference [NameWithSuffix] -> s -> m t
typeNamesForRefsWithinNamespaceOf np maySuffix shouldSuffixify nameScope trav s = do
  s & asListOf trav \refs -> do
    let refsTable :: [(Int32, Maybe Text, Maybe ComponentHashId, Maybe Int32)]
        refsTable =
          zip [0 :: Int32 ..] refs <&> \(ord, ref) ->
            let (refBuiltin, refComponentHash, refComponentIndex) = referenceFields ref
             in (ord, refBuiltin, refComponentHash, refComponentIndex)
    PG.queryListCol @[NameWithSuffix]
      [PG.sql|
        WITH refs(ord, reference_builtin, reference_component_hash_id, reference_component_index) AS (
          SELECT * FROM ^{PG.toTable refsTable}
        )
        SELECT (
          -- Need COALESCE because array_agg will return NULL rather than the empty array
          -- if there are no results.
          SELECT COALESCE(array_agg((names.reversed_name, names.suffixified_name) ORDER BY length(names.reversed_name) ASC), '{}')
          FROM type_names_for_ref(
            #{bhId},
            #{namespacePrefix},
            #{reversedNamePrefix},
            #{shouldSuffixifyArg},
            refs.reference_builtin,
            refs.reference_component_hash_id,
            refs.reference_component_index,
            #{includeDependencies},
            #{includeTransitiveDependencies}
          ) AS names(reversed_name, suffixified_name)
        ) AS ref_names
        FROM refs
        ORDER BY refs.ord ASC
      |]
      <&> over (traversed . traversed . field @"reversedName") (qualifyNameToPerspective np)
  where
    (includeDependencies, includeTransitiveDependencies) = case nameScope of
      ProjectDefinitions -> (False, False)
      Dependencies -> (True, False)
      TransitiveDependencies -> (True, True)
    bhId = perspectiveCurrentMountBranchHashId np
    shouldSuffixifyArg = case shouldSuffixify of
      Suffixify -> True
      NoSuffixify -> False
    namespacePrefix = toNamespacePrefix mempty
    reversedNamePrefix = case maySuffix of
      Just suffix -> toReversedNamePrefix suffix
      Nothing -> ""

newtype NamedReferentResult = NamedReferentResult (NamedRef (PGReferent, (Maybe ConstructorType)))
  deriving (Show)

instance Hasql.DecodeValue NamedReferentResult where
  decodeValue = Decoders.composite $ do
    name <- Decoders.field $ Hasql.decodeField @ReversedName
    ref <- decodeComposite
    ct <- (Decoders.field $ Hasql.decodeField @(Maybe ConstructorType))
    pure $ NamedReferentResult (NamedRef name (ref, ct))

newtype NamedReferenceResult = NamedReferenceResult (NamedRef PGReference)

instance Hasql.DecodeValue NamedReferenceResult where
  decodeValue = Decoders.composite $ do
    name <- Decoders.field $ Hasql.decodeField @ReversedName
    ref <- decodeComposite
    pure $ NamedReferenceResult (NamedRef name ref)

-- | Get the set of refs for an exact name.
termRefsForExactNamesOf :: (PG.QueryM m) => NamesPerspective m -> Traversal s t ReversedName [NamedRef (PGReferent, Maybe ConstructorType)] -> s -> m t
termRefsForExactNamesOf np trav s = do
  s
    & asListOf trav %%~ \fqns -> do
      relocatedNames <- NPQ.relocateReversedNamesToMountsOf np traversed fqns
      let (scopedPerspectives, _) = unzip relocatedNames
      let scopedNamesTable =
            ordered relocatedNames
              <&> \(ord, (np, scopedReversedName)) ->
                let mountRoot = perspectiveCurrentMountBranchHashId np
                 in (ord, mountRoot, scopedReversedName)
      results <-
        PG.queryListCol @([NamedReferentResult])
          [PG.sql|
          WITH scoped_names(ord, mount_branch_hash_id, reversed_name) AS (
            SELECT * FROM ^{PG.toTable scopedNamesTable} AS t(ord, mount_branch_hash_id, reversed_name)
          )
          SELECT (
            SELECT COALESCE(array_agg((stnl.reversed_name, stnl.referent_builtin, stnl.referent_component_hash_id, stnl.referent_component_index, stnl.referent_constructor_index, stnl.referent_constructor_type)), '{}')
            FROM scoped_term_name_lookup stnl
            WHERE stnl.root_branch_hash_id = scoped_names.mount_branch_hash_id
                  AND stnl.reversed_name = scoped_names.reversed_name
          ) FROM scoped_names
          ORDER BY scoped_names.ord ASC
        |]
      results
        & coerce @[[NamedReferentResult]] @[[(NamedRef (PGReferent, (Maybe ConstructorType)))]]
        & zipWith (\np namedRefs -> over (traversed . namedRefReversedName_) (qualifyNameToPerspective np) namedRefs) scopedPerspectives
        & pure

-- | Get the set of refs for an exact name.
-- This will only return results which are within the name lookup for the provided branch hash
-- id. It's the caller's job to select the correct name lookup for your exact name.
--
-- See termRefsForExactName in U.Codebase.Sqlite.Operations
typeRefsForExactNamesOf :: (PG.QueryM m) => NamesPerspective m -> Traversal s t ReversedName [NamedRef PGReference] -> s -> m t
typeRefsForExactNamesOf np trav s = do
  s
    & asListOf trav %%~ \fqns -> do
      relocatedNames <- NPQ.relocateReversedNamesToMountsOf np traversed fqns
      let (scopedPerspectives, _) = unzip relocatedNames
      let scopedNamesTable =
            ordered relocatedNames
              <&> \(ord, (np, scopedReversedName)) ->
                let mountRoot = perspectiveCurrentMountBranchHashId np
                 in (ord, mountRoot, scopedReversedName)
      results <-
        PG.queryListCol @([NamedReferenceResult])
          [PG.sql|
          WITH scoped_names(ord, mount_branch_hash_id, reversed_name) AS (
            SELECT * FROM ^{PG.toTable scopedNamesTable} AS t(ord, mount_branch_hash_id, reversed_name)
          ) SELECT (
            -- Need COALESCE because array_agg will return NULL rather than the empty array
            -- if there are no results.
              SELECT COALESCE(array_agg((stnl.reversed_name, stnl.reference_builtin, stnl.reference_component_hash_id, stnl.reference_component_index)), '{}')
              FROM scoped_type_name_lookup stnl
              WHERE stnl.root_branch_hash_id = scoped_names.mount_branch_hash_id
                    AND stnl.reversed_name = scoped_names.reversed_name
          ) FROM scoped_names
          ORDER BY scoped_names.ord ASC
        |]
      results
        & coerce @[[NamedReferenceResult]] @[[NamedRef PGReference]]
        & zipWith (\np namedRefs -> over (traversed . namedRefReversedName_) (qualifyNameToPerspective np) namedRefs) scopedPerspectives
        & pure

-- | Check if we've already got an index for the desired root branch hash.
checkBranchHashNameLookupExists :: (PG.QueryM m) => BranchHashId -> m Bool
checkBranchHashNameLookupExists hashId = do
  PG.queryExpect1Col
    [PG.sql|
      SELECT EXISTS (
        SELECT 1
        FROM name_lookups
        WHERE root_branch_hash_id = #{hashId}
        LIMIT 1
      )
    |]

-- | Delete any name lookup that's not in the provided list.
--
-- This can be used to garbage collect unreachable name lookups.
deleteNameLookupsExceptFor :: [BranchHashId] -> PG.Transaction e ()
deleteNameLookupsExceptFor hashIds = do
  case hashIds of
    [] -> PG.execute_ [PG.sql| DELETE FROM name_lookups |]
    _ -> do
      let hashIdRows = PG.Only <$> hashIds
      PG.execute_
        [PG.sql|
          WITH RECURSIVE reachable(branch_hash_id) AS (
            SELECT * FROM ^{PG.toTable hashIdRows}
            -- Any name lookup that's mounted on a reachable name lookup is also reachable
            UNION ALL
            SELECT mounted_root_branch_hash_id FROM name_lookup_mounts JOIN reachable ON branch_hash_id = parent_root_branch_hash_id
          )
          DELETE FROM name_lookups
            WHERE root_branch_hash_id NOT IN (SELECT branch_hash_id FROM reachable);
        |]

-- | Fetch the name lookup mounts for a given name lookup index.
listNameLookupMounts :: (PG.QueryM m) => NameLookupReceipt -> BranchHashId -> m [(PathSegments, BranchHashId)]
listNameLookupMounts !_nameLookupReceipt rootBranchHashId =
  do
    PG.queryListRows
      [PG.sql|
        SELECT mount_path, mounted_root_branch_hash_id
        FROM name_lookup_mounts
        WHERE parent_root_branch_hash_id = #{rootBranchHashId}
      |]
    <&> fmap
      \(mountPathText, mountedRootBranchHashId) ->
        let mountPath = textToPathSegments (Text.init mountPathText)
         in (mountPath, mountedRootBranchHashId)

-- | Larger is better.
data FuzzySearchScore = FuzzySearchScore
  { exactLastSegmentMatch :: Bool,
    lastSegmentInfixMatch :: Bool,
    lastSegmentMatchPos :: Int32,
    inverseNameLength :: Int32
  }
  deriving (Show, Eq)

instance Ord FuzzySearchScore where
  compare (FuzzySearchScore exact1 infix1 pos1 len1) (FuzzySearchScore exact2 infix2 pos2 len2) =
    exact1
      `compare` exact2
      <> infix1
        `compare` infix2
      <> pos1
        `compare` pos2
      <> len1
        `compare` len2

instance DecodeRow FuzzySearchScore where
  decodeRow =
    FuzzySearchScore
      <$> PG.decodeField
      <*> PG.decodeField
      <*> PG.decodeField
      <*> PG.decodeField

-- | Searches for all names within the given name lookup which contain the provided list of segments
-- in order.
-- Search is case insensitive.
fuzzySearchTerms :: (PG.QueryA m) => NamesPerspective m -> Bool -> Int64 -> PathSegments -> NonEmpty Text -> Text -> m [(FuzzySearchScore, NamedRef (PGReferent, Maybe ConstructorType))]
fuzzySearchTerms np includeDependencies limit namespace querySegments lastSearchTerm = do
  PG.queryListRows
    [PG.sql|
      SELECT matches.reversed_name, matches.referent_builtin, matches.referent_component_hash_id, matches.referent_component_index, matches.referent_constructor_index, matches.referent_constructor_type,
      matches.exact_last_segment_match, matches.last_segment_infix_match, matches.last_segment_match_pos, matches.inverse_name_length
      FROM (
        SELECT reversed_name, referent_builtin, referent_component_hash_id, referent_component_index, referent_constructor_index, referent_constructor_type, last_name_segment,
              (last_name_segment = #{lastSearchTerm}) AS exact_last_segment_match,
              (last_name_segment ILIKE ('%' || like_escape(#{lastSearchTerm}) || '%')) AS last_segment_infix_match,
              (-POSITION(#{lastSearchTerm} IN last_name_segment)) AS last_segment_match_pos,
              (-length(reversed_name)) AS inverse_name_length
          FROM scoped_term_name_lookup
        WHERE
          root_branch_hash_id = #{bhId}
          AND namespace LIKE like_escape(#{namespacePrefix}) || '%'
          AND (namespace || last_name_segment) ILIKE #{preparedQuery}
        ^{Monoid.whenM includeDependencies dependenciesSql}
      ) as matches
      -- Exact last-segment matches first, then last-segment infix matches sorting prefix
      -- matches first, then prefer shorter names.
      ORDER BY (last_name_segment = #{lastSearchTerm},
               (#{lastSearchTerm} ILIKE ('%' || like_escape(last_name_segment) || '%')),
               (-POSITION(#{lastSearchTerm} IN last_name_segment)),
               (-length(reversed_name))
               ) DESC
      LIMIT #{limit}
            |]
    <&> fmap unRow
    <&> over (traversed . traversed . namedRefReversedName_) (qualifyNameToPerspective np)
  where
    bhId = perspectiveCurrentMountBranchHashId np
    namespacePrefix = toNamespacePrefix namespace
    -- Union in the dependencies if required.
    dependenciesSql =
      [PG.sql|
      UNION ALL
        SELECT (names.reversed_name || mount.reversed_mount_path) AS reversed_name, referent_builtin, referent_component_hash_id, referent_component_index, referent_constructor_index, referent_constructor_type, last_name_segment,
             (last_name_segment = #{lastSearchTerm}) AS exact_last_segment_match,
             (last_name_segment ILIKE ('%' || like_escape(#{lastSearchTerm}) || '%')) AS last_segment_infix_match,
             (-POSITION(#{lastSearchTerm} IN last_name_segment)) AS last_segment_match_pos,
             (-length(reversed_name)) AS inverse_name_length
        FROM name_lookup_mounts mount
          INNER JOIN scoped_term_name_lookup names ON names.root_branch_hash_id = mount.mounted_root_branch_hash_id
        WHERE
          mount.parent_root_branch_hash_id = #{bhId}
          -- We have a pre-condition that the namespace must not be within any of the mounts,
          -- so this is sufficient to determine whether the entire sub-index is within the
          -- required namespace prefix.
          AND mount.mount_path LIKE like_escape(#{namespacePrefix}) || '%'
          AND (mount.mount_path || namespace || last_name_segment) ILIKE #{preparedQuery}
          |]
    preparedQuery = prepareFuzzyQuery querySegments
    unRow :: (NamedRef (PGReferent PG.:. PG.Only (Maybe ConstructorType)) PG.:. FuzzySearchScore) -> (FuzzySearchScore, NamedRef (PGReferent, Maybe ConstructorType))
    unRow (namedRef PG.:. score) =
      (score, namedRef <&> \(a PG.:. PG.Only b) -> (a, b))

-- | Searches for all names within the given name lookup which contain the provided list of segments
-- in order.
--
-- Search is case insensitive.
fuzzySearchTypes :: (PG.QueryA m) => NamesPerspective m -> Bool -> Int64 -> PathSegments -> NonEmpty Text -> Text -> m [(FuzzySearchScore, NamedRef PGReference)]
fuzzySearchTypes np includeDependencies limit namespace querySegments lastSearchTerm = do
  PG.queryListRows
    [PG.sql|

      SELECT matches.reversed_name, matches.reference_builtin, matches.reference_component_hash_id, matches.reference_component_index,
      matches.exact_last_segment_match, matches.last_segment_infix_match, matches.last_segment_match_pos, matches.inverse_name_length
      FROM (
        SELECT reversed_name, reference_builtin, reference_component_hash_id, reference_component_index, last_name_segment,
             (last_name_segment = #{lastSearchTerm}) AS exact_last_segment_match,
             (last_name_segment ILIKE ('%' || like_escape(#{lastSearchTerm}) || '%')) AS last_segment_infix_match,
             (-POSITION(#{lastSearchTerm} IN last_name_segment)) AS last_segment_match_pos,
             (-length(reversed_name)) AS inverse_name_length
        FROM scoped_type_name_lookup
      WHERE
        root_branch_hash_id = #{bhId}
        AND namespace LIKE like_escape(#{namespacePrefix}) || '%'
        AND (namespace || last_name_segment) ILIKE #{preparedQuery}
      ^{Monoid.whenM includeDependencies dependenciesSql}
      ) as matches
      -- Exact last-segment matches first, then last-segment prefix matches, then prefer
      -- shorter names.
      ORDER BY (last_name_segment = #{lastSearchTerm},
               (#{lastSearchTerm} ILIKE ('%' || like_escape(last_name_segment) || '%')),
               (-POSITION(#{lastSearchTerm} IN last_name_segment)),
               (-length(reversed_name))
               ) DESC
      LIMIT #{limit}
          |]
    <&> fmap unRow
    <&> over (traversed . traversed . namedRefReversedName_) (qualifyNameToPerspective np)
  where
    bhId = perspectiveCurrentMountBranchHashId np
    unRow :: (NamedRef PGReference PG.:. FuzzySearchScore) -> (FuzzySearchScore, NamedRef PGReference)
    unRow (namedRef PG.:. score) = (score, namedRef)
    namespacePrefix = toNamespacePrefix namespace
    -- Union in the dependencies if required.
    dependenciesSql =
      [PG.sql|
      UNION ALL
        SELECT (names.reversed_name || mount.reversed_mount_path) AS reversed_name, reference_builtin, reference_component_hash_id, reference_component_index, last_name_segment,
             (last_name_segment = #{lastSearchTerm}) AS exact_last_segment_match,
             (last_name_segment ILIKE ('%' || like_escape('%' || #{lastSearchTerm}) || '%')) AS last_segment_infix_match,
             (-POSITION(#{lastSearchTerm} IN last_name_segment)) AS last_segment_match_pos,
             (-length(reversed_name)) AS inverse_name_length
        FROM name_lookup_mounts mount
          INNER JOIN scoped_type_name_lookup names ON names.root_branch_hash_id = mount.mounted_root_branch_hash_id
        WHERE
          mount.parent_root_branch_hash_id = #{bhId}
          -- We have a pre-condition that the namespace must not be within any of the mounts,
          -- so this is sufficient to determine whether the entire sub-index is within the
          -- required namespace prefix.
          AND mount.mount_path LIKE like_escape(#{namespacePrefix}) || '%'
          AND (mount.mount_path || namespace || last_name_segment) ILIKE #{preparedQuery}
          |]
    preparedQuery = prepareFuzzyQuery querySegments

-- | >>> prepareFuzzyQuery ["foo", "bar"]
-- "%foo%bar%"
--
-- >>> prepareFuzzyQuery ["foo", "", "bar"]
-- "%foo%bar%"
--
-- >>> prepareFuzzyQuery ["foo%", "bar "]
-- "%foo\\%%bar%"
prepareFuzzyQuery :: NonEmpty Text -> Text
prepareFuzzyQuery query =
  query
    & Foldable.toList
    & filter (not . Text.null)
    & map (PG.likeEscape . Text.strip)
    & \q -> "%" <> Text.intercalate "%" q <> "%"

-- | Convert a namespace into the appropriate prefix for searching within that namespace
-- Use this instead of toNamespacePattern if you're using a query or function which
-- builds its own LIKE patterns from a prefix.
--
-- >>> toNamespacePrefix $ PathSegments ["foo", "bar"]
-- "foo.bar."
--
-- >>> toNamespacePrefix $ PathSegments []
-- ""
toNamespacePrefix :: PathSegments -> Text
toNamespacePrefix = \case
  PathSegments [] -> ""
  namespace -> pathSegmentsToText namespace <> "."

-- | Convert reversed name segments into a string suitable for prefix searching.
-- Use this instead of toSuffixPattern if you're using a query or function which
-- builds its own LIKE patterns from a prefix.
--
-- >>> toReversedNamePrefix (ReversedName ("foo" NonEmpty.:| ["bar"]))
-- "foo.bar."
toReversedNamePrefix :: ReversedName -> Text
toReversedNamePrefix suffix = Text.intercalate "." (into @[Text] suffix) <> "."

-- | Get a cursor over all non-lib terms within the given root branch.
projectTermsWithinRootV1 :: (QueryM m) => NameLookupReceipt -> BranchHashId -> m (PGCursor (Name, V1.Referent))
projectTermsWithinRootV1 !_nlReceipt bhId = do
  Cursors.newRowCursor @(NamedRef (V2.Referent PG.:. PG.Only (Maybe ConstructorType)))
    "termsForSearchSyncCursor"
    [sql|
        SELECT reversed_name, referent_builtin, referent_component_hash.base32, referent_component_index, referent_constructor_index, referent_constructor_type
        FROM scoped_term_name_lookup
        LEFT JOIN component_hashes referent_component_hash ON referent_component_hash.id = referent_component_hash_id
        WHERE root_branch_hash_id = #{bhId}
    |]
    <&> fmap
      ( \NamedRef {reversedSegments, ref} -> (reversedNameToName reversedSegments, referent2to1 ref)
      )

-- | Get a cursor over all non-lib terms within the given root branch.
projectTermsWithinRoot :: (QueryM m) => NameLookupReceipt -> BranchHashId -> m (PGCursor (Name, V2.Referent))
projectTermsWithinRoot !nlr bhId = projectTermsWithinRootV1 nlr bhId <&> fmap (over _2 Cv.referent1to2)

referent2to1 :: (HasCallStack) => (V2.Referent PG.:. PG.Only (Maybe V2.ConstructorType)) -> V1.Referent
referent2to1 (r PG.:. PG.Only mayCT) = Cv.referent2to1UsingCT (fromMaybe (error "Required constructor type for constructor but it was null") mayCT) r

-- | Get a cursor over all non-lib types within the given root branch.
projectTypesWithinRoot :: (QueryM m) => NameLookupReceipt -> BranchHashId -> m (PGCursor (Name, TypeReference))
projectTypesWithinRoot !_nlReceipt bhId = do
  Cursors.newRowCursor @(NamedRef TypeReference)
    "typesForSearchSyncCursor"
    [sql|
        SELECT reversed_name, reference_builtin, reference_component_hash.base32, reference_component_index
        FROM scoped_type_name_lookup
        LEFT JOIN component_hashes reference_component_hash ON reference_component_hash.id = reference_component_hash_id
        WHERE root_branch_hash_id = #{bhId}
    |]
    <&> fmap (\NamedRef {reversedSegments, ref} -> (reversedNameToName reversedSegments, ref))

-- | Get a cursor over all non-lib, non-builtin types and their corresponding constructor counts, within the given root branch.
projectConstructorCountsWithinRoot :: (QueryM m) => NameLookupReceipt -> BranchHashId -> m (PGCursor (TypeReferenceId :. Only Int32))
projectConstructorCountsWithinRoot !_ bhId =
  Cursors.newRowCursor
    "constructorCountsCursor"
    [sql|
      WITH x AS (
        SELECT DISTINCT ON (scoped_type_name_lookup.type_id)
          scoped_type_name_lookup.type_id,
          component_hashes.base32,
          scoped_type_name_lookup.reference_component_index
        FROM scoped_type_name_lookup
        JOIN component_hashes
          ON scoped_type_name_lookup.reference_component_hash_id = component_hashes.id
        WHERE scoped_type_name_lookup.root_branch_hash_id = #{bhId}
          AND scoped_type_name_lookup.reference_builtin IS NULL
      )
      SELECT
        x.base32 AS hash,
        x.reference_component_index AS component_index,
        COALESCE(y.constructor_index + 1, 0) AS constructor_count
      FROM x
      LEFT JOIN LATERAL (
        SELECT constructors.constructor_index
        FROM constructors
        WHERE x.type_id = constructors.type_id
        ORDER BY constructors.constructor_index DESC
        LIMIT 1
      ) y ON true;
    |]

ensureNameLookupForBranchId :: (QueryM m) => BranchHashId -> m NameLookupReceipt
ensureNameLookupForBranchId branchHashId = PG.transactionSpan "ensureNameLookupForBranchId" mempty do
  UnsafeNameLookupReceipt
    <$ PG.execute_ [PG.sql| SELECT ensure_name_lookup(#{branchHashId}) |]

-- Marks belong to the exact namespace and referent. Walking only requested
-- paths avoids loading entire branches or applying a mark to an unrelated
-- namespace containing the same definition. Names here are root-relative.
markedDefinitions ::
  (PG.QueryM m) =>
  BranchHashId ->
  [(Name, Ref.Reference)] ->
  m (Set (Name, Ref.Reference), Set (Name, Ref.Reference))
markedDefinitions root inputs
  | null rows = pure (mempty, mempty)
  | otherwise = do
      marks <-
        PG.queryListRows @(Int32, Bool)
          [PG.sql|
          WITH RECURSIVE
          requested(ord, hash, idx) AS (SELECT * FROM ^{PG.toTable rows}),
          segments(ord, pos, segment) AS (SELECT * FROM ^{PG.toTable segments}),
          paths(ord, pos, ns) AS (
            SELECT ord, 0::integer, #{root}::integer FROM requested
            UNION ALL
            SELECT p.ord, p.pos + 1, c.namespace_hash_id
            FROM paths p
            JOIN segments s ON (s.ord, s.pos) = (p.ord, p.pos)
            JOIN text n ON n.text = s.segment
            JOIN namespace_children child ON child.parent_namespace_hash_id = p.ns AND child.name_segment_id = n.id
            JOIN causals c ON c.id = child.child_causal_id
          ),
          bindings AS (
            SELECT p.ord, p.ns, n.id AS name_id, ch.id AS component, r.idx
            FROM paths p
            JOIN requested r USING (ord)
            JOIN segments s ON (s.ord, s.pos) = (p.ord, p.pos)
            JOIN text n ON n.text = s.segment
            JOIN component_hashes ch ON ch.base32 = r.hash
            WHERE NOT EXISTS (SELECT FROM segments more WHERE more.ord = p.ord AND more.pos = p.pos + 1)
          )
          SELECT b.ord, true FROM bindings b
          JOIN terms t ON (t.component_hash_id, t.component_index) = (b.component, b.idx)
          JOIN namespace_terms nt ON (nt.namespace_hash_id, nt.name_segment_id, nt.term_id) = (b.ns, b.name_id, t.id)
          JOIN namespace_term_metadata m ON m.named_term = nt.id
          JOIN text marker ON marker.id = m.metadata_builtin_id AND marker.text = 'Builtin.Given'
          UNION ALL
          SELECT b.ord, false FROM bindings b
          JOIN types t ON (t.component_hash_id, t.component_index) = (b.component, b.idx)
          JOIN namespace_types nt ON (nt.namespace_hash_id, nt.name_segment_id, nt.type_id) = (b.ns, b.name_id, t.id)
          JOIN namespace_type_metadata m ON m.named_type = nt.id
          JOIN text marker ON marker.id = m.metadata_builtin_id AND marker.text = 'Builtin.Class'
        |]
      let found = Set.fromList marks
          selected term = Set.fromList [pair | (i, pair) <- indexed, Set.member (i, term) found]
      pure (selected True, selected False)
  where
    indexed = zip [0 :: Int32 ..] inputs
    rows = [(i, ComponentHash hash, pgComponentIndex pos) | (i, (_, Ref.DerivedId (Ref.Id hash pos))) <- indexed]
    segments = [(i, j, part) | (i, (name, _)) <- indexed, let PathSegments parts = nameToPathSegments name, (j, part) <- zip [0 :: Int32 ..] parts]

-- Definitions with unchanged references can change source syntax. Walk only
-- common namespace paths whose hashes differ. New and removed names are
-- already handled by the ordinary definition diff.
changedMarkers :: (PG.QueryM m) => BranchHashId -> BranchHashId -> m (Set Name, Set Name)
changedMarkers old new
  | old == new = pure (mempty, mempty)
  | otherwise = do
      rows <-
        PG.queryListRows @(Bool, Text, [Text])
          [PG.sql|
        WITH RECURSIVE paths(a,b,rev) AS (
          SELECT #{old}::integer, #{new}::integer, ARRAY[]::text[]
          UNION ALL
          SELECT ac.namespace_hash_id, bc.namespace_hash_id, array_prepend(n.text, p.rev)
          FROM paths p
          JOIN namespace_children x ON x.parent_namespace_hash_id = p.a
          JOIN namespace_children y ON y.parent_namespace_hash_id = p.b AND y.name_segment_id = x.name_segment_id
          JOIN text n ON n.id = x.name_segment_id
          JOIN causals ac ON ac.id = x.child_causal_id
          JOIN causals bc ON bc.id = y.child_causal_id
          WHERE ac.namespace_hash_id <> bc.namespace_hash_id AND (cardinality(p.rev) > 0 OR n.text <> 'lib')
        )
        SELECT true, n.text, p.rev FROM paths p
        JOIN namespace_terms x ON x.namespace_hash_id = p.a
        JOIN namespace_terms y ON y.namespace_hash_id = p.b AND (y.term_id,y.name_segment_id) = (x.term_id,x.name_segment_id)
        JOIN text n ON n.id = x.name_segment_id
        JOIN text mark ON mark.text = 'Builtin.Given'
        WHERE EXISTS (SELECT FROM namespace_term_metadata WHERE named_term = x.id AND metadata_builtin_id = mark.id)
           <> EXISTS (SELECT FROM namespace_term_metadata WHERE named_term = y.id AND metadata_builtin_id = mark.id)
        UNION ALL
        SELECT false, n.text, p.rev FROM paths p
        JOIN namespace_types x ON x.namespace_hash_id = p.a
        JOIN namespace_types y ON y.namespace_hash_id = p.b AND (y.type_id,y.name_segment_id) = (x.type_id,x.name_segment_id)
        JOIN text n ON n.id = x.name_segment_id
        JOIN text mark ON mark.text = 'Builtin.Class'
        WHERE EXISTS (SELECT FROM namespace_type_metadata WHERE named_type = x.id AND metadata_builtin_id = mark.id)
           <> EXISTS (SELECT FROM namespace_type_metadata WHERE named_type = y.id AND metadata_builtin_id = mark.id)
      |]
      let names term = Set.fromList [Name.fromReverseSegments (NameSegment <$> (n :| rev)) | (isTerm, n, rev) <- rows, isTerm == term]
      pure (names True, names False)
