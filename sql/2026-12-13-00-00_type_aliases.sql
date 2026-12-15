-- Add reader support before clients begin uploading type aliases.
-- Aliases share type IDs, ownership, and dependency tables with declarations,
-- but have a distinct kind and serialized entity format; they have no constructors.
ALTER TYPE decl_kind ADD VALUE 'alias';
ALTER TYPE entity_kind ADD VALUE 'type_alias_component';
