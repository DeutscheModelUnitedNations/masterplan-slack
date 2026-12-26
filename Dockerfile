FROM oven/bun:1.4-slim AS build
WORKDIR /app
COPY package.json bun.lock ./
RUN bun install --frozen-lockfile
COPY . .
RUN bun run build
# Migrationen und Startrollen als eigene, SvelteKit-freie Bündel für Node (siehe docker-entrypoint.sh)
RUN bun build ./src/api/db/migrate.ts --target=node --external pg --external 'drizzle-orm' --external 'drizzle-orm/*' --outfile=migrate.mjs \
	&& bun build ./src/api/db/seed.ts --target=node --external pg --external 'drizzle-orm' --external 'drizzle-orm/*' --outfile=seed.mjs

FROM oven/bun:1.4-slim AS deps
WORKDIR /app
COPY package.json bun.lock ./
RUN bun install --frozen-lockfile --production

FROM node:24-alpine
WORKDIR /app
ENV NODE_ENV=production
COPY --from=build /app/build ./build
COPY --from=build /app/migrate.mjs /app/seed.mjs ./
COPY --from=deps /app/node_modules ./node_modules
COPY package.json docker-entrypoint.sh ./
COPY drizzle ./drizzle

ENV PORT=8888
# Standard sind 512K - zu knapp fuer hochgeladene Masterplan-Tabellen (Import).
ENV BODY_SIZE_LIMIT=10M
EXPOSE 8888
HEALTHCHECK --interval=30s --timeout=5s --start-period=30s CMD wget -qO- http://127.0.0.1:8888/healthz || exit 1
# Über sh: im Git-Checkout (CI) fehlt dem Skript das Ausführrecht.
CMD ["sh", "./docker-entrypoint.sh"]
