-- The enum additions in the previous migration must commit before use.
-- Preserve the upload kind when an alias moves from staging to main storage.
CREATE OR REPLACE VIEW main_hashes_for_user(user_id, hash, kind) AS (
    SELECT causal_ownership.user_id, causal.hash, 'causal'::entity_kind
      FROM causal_ownership JOIN causals causal ON causal_ownership.causal_id = causal.id
    UNION ALL
    SELECT namespace_ownership.user_id, branch_hashes.base32, 'namespace'::entity_kind
      FROM namespace_ownership
        JOIN namespaces ON namespace_ownership.namespace_hash_id = namespaces.namespace_hash_id
        JOIN branch_hashes ON namespaces.namespace_hash_id = branch_hashes.id
    UNION ALL
    SELECT patch_ownership.user_id, patch.hash, 'patch'::entity_kind
      FROM patch_ownership JOIN patches patch ON patch_ownership.patch_id = patch.id
    UNION ALL
    SELECT sandboxed_terms.user_id, component_hashes.base32, 'term_component'::entity_kind
      FROM sandboxed_terms
        JOIN terms ON sandboxed_terms.term_id = terms.id
        JOIN component_hashes ON terms.component_hash_id = component_hashes.id
    UNION ALL
    SELECT sandboxed_types.user_id, component_hashes.base32,
           CASE WHEN types.kind = 'alias' THEN 'type_alias_component'::entity_kind
                ELSE 'decl_component'::entity_kind END
      FROM sandboxed_types
        JOIN types ON sandboxed_types.type_id = types.id
        JOIN component_hashes ON types.component_hash_id = component_hashes.id
);
