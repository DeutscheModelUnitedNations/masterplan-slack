#!/bin/sh
# Erst Migrationen und Startrollen (legt nur an, solange es keine Rolle gibt), dann der Server.
set -e
node ./migrate.mjs
node ./seed.mjs
exec node build
