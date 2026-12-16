-- Install before enabling any implicit-arrow uploads. The same component
-- hash may have different serialized annotations for different owners.
-- Owner copies reuse bytes_id, so they also retain this classification.
CREATE TABLE implicit_arrow_components (
    bytes_id INTEGER PRIMARY KEY REFERENCES bytes(id) ON DELETE CASCADE,
    is_term BOOLEAN NOT NULL
);
