#!/bin/sh
# Startet ein gebautes Image wie im Betrieb (leere Postgres, Migrationen, Startrollen) und verlangt,
# dass /healthz antwortet. CI pusht das Image nur danach; lokal: sh scripts/check-image.sh <image>
set -eu
IMAGE=${1:?Image angeben}
NAME=tmk-image-check
cleanup() { docker rm -f "$NAME-app" "$NAME-db" >/dev/null 2>&1 || true; docker network rm "$NAME" >/dev/null 2>&1 || true; }
trap cleanup EXIT
cleanup

docker network create "$NAME" >/dev/null
docker run -d --name "$NAME-db" --network "$NAME" -e POSTGRES_DB=masterplan -e POSTGRES_USER=masterplan \
	-e POSTGRES_PASSWORD=check postgres:17 >/dev/null
until docker exec "$NAME-db" pg_isready -U masterplan -d masterplan >/dev/null 2>&1; do sleep 1; done

docker run -d --name "$NAME-app" --network "$NAME" \
	-e DATABASE_URL=postgres://masterplan:check@$NAME-db:5432/masterplan \
	-e AUTH_SECRET=image-check-image-check-image-check -e ORIGIN=http://localhost:8888 \
	-e AUTH_PROVIDER=oidc -e AUTH_OIDC_ISSUER=http://example.invalid -e AUTH_OIDC_ID=x -e AUTH_OIDC_SECRET=y \
	-e ADMIN_EMAILS=admin@example.invalid "$IMAGE" >/dev/null

for _ in $(seq 60); do
	if docker exec "$NAME-app" wget -qO- http://127.0.0.1:8888/healthz 2>/dev/null | grep -q ok; then
		# Das Handbuch wird beim Build gebündelt; fehlt docs/handbuch im Image, gibt /hilfe nur 404.
		if ! docker exec "$NAME-app" wget -qO- http://127.0.0.1:8888/hilfe/einstieg 2>/dev/null | grep -q 'Einstieg'; then
			echo "Handbuch fehlt im Image (/hilfe/einstieg)" >&2
			exit 1
		fi
		# Auch Dockers eigener HEALTHCHECK (Dockerfile) muss das Image für gesund halten.
		for _ in $(seq 30); do
			case "$(docker inspect -f '{{.State.Health.Status}}' "$NAME-app")" in
			healthy) echo "Image startet: Migrationen, Startrollen, /healthz ok, Handbuch da, healthy"; exit 0 ;;
			unhealthy) break 2 ;;
			esac
			sleep 2
		done
		break
	fi
	if [ "$(docker inspect -f '{{.State.Running}}' "$NAME-app")" != true ]; then break; fi
	sleep 2
done
echo "Image startet nicht:" >&2
docker logs "$NAME-app" >&2
exit 1
