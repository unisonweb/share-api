#!/usr/bin/env bash
# Run rollback-only database tests with local service configuration.
set -euo pipefail
: "${SHARE_POSTGRES:?Set SHARE_POSTGRES to a disposable local database with all sql/*.sql migrations applied}"
: "${SHARE_REDIS:?Set SHARE_REDIS to a local Redis instance}"
export SHARE_DEPLOYMENT=local SHARE_SERVER_PORT=0
export SHARE_POSTGRES_CONN_MAX=2 SHARE_MIGRATE_ON_STARTUP=false
export SHARE_GITHUB_CLIENTID=local-alias-test SHARE_GITHUB_CLIENT_SECRET=local-alias-test
export SHARE_HMAC_KEY=local-alias-test-key-for-isolated-db
export SHARE_EDDSA_KEY=01234567890123456789012345678901
export SHARE_COMMIT=local-alias-regression SHARE_LOG_LEVEL=ERROR
export SHARE_MAX_PARALLELISM_PER_DOWNLOAD_REQUEST=2 SHARE_MAX_PARALLELISM_PER_UPLOAD_REQUEST=2
export OTEL_TRACES_EXPORTER=none OTEL_METRICS_EXPORTER=none OTEL_LOGS_EXPORTER=none
unset SHARE_SENTRY_DSN SHARE_SUPPORT_TICKET_WEBHOOK_URI
for origin in API_ORIGIN SHARE_UI_ORIGIN HOMEPAGE_ORIGIN CLOUD_UI_ORIGIN CLOUD_HOMEPAGE_ORIGIN CLOUD_API_ORIGIN CLOUD_API_JWKS_ENDPOINT; do
  export "SHARE_${origin}=http://127.0.0.1:1"
done
stack test --fast share-api:type-alias-integration "$@"
