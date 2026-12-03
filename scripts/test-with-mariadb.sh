#!/bin/sh
# Run the test suite against a throwaway MariaDB server: its own data directory, socket and port,
# all removed afterwards. Needs mariadbd, mariadb-install-db and mariadb-admin
# (macOS: `brew install mariadb`, Debian: the mariadb-server package). Arguments are passed on to
# `clojure -M:test`, e.g. `scripts/test-with-mariadb.sh --namespace plauna.database-test`.
set -eu

dir=$(mktemp -d "${TMPDIR:-/tmp}/plauna-test-db.XXXXXX")
port=${PLAUNA_TEST_DB_PORT:-33306}
socket="$dir/mariadb.sock"
# mariadbd refuses to run as root unless told to (the Docker build runs as root).
as_root=""
if [ "$(id -u)" = "0" ]; then as_root="--user=root"; fi

stop() {
  mariadb-admin --no-defaults --socket="$socket" -u root shutdown >/dev/null 2>&1 || true
  rm -rf "$dir"
}
trap stop EXIT INT TERM

mariadb-install-db --no-defaults --datadir="$dir/data" --auth-root-authentication-method=normal \
  $as_root >"$dir/install.log" 2>&1 || { cat "$dir/install.log"; exit 1; }
mariadbd --no-defaults --datadir="$dir/data" --socket="$socket" --port="$port" \
  --bind-address=127.0.0.1 --character-set-server=utf8mb4 --collation-server=utf8mb4_unicode_ci \
  $as_root >"$dir/server.log" 2>&1 &

tries=0
until mariadb-admin --no-defaults --socket="$socket" -u root ping >/dev/null 2>&1; do
  tries=$((tries + 1))
  if [ "$tries" -gt 60 ]; then cat "$dir/server.log"; echo "MariaDB did not start." >&2; exit 1; fi
  sleep 0.5
done

# Also for 'localhost': an anonymous ''@'localhost' would otherwise take the TCP connection from 127.0.0.1.
mariadb --no-defaults --socket="$socket" -u root -e \
  "CREATE USER 'plauna'@'%' IDENTIFIED BY 'plauna'; GRANT ALL ON *.* TO 'plauna'@'%';
   CREATE USER 'plauna'@'localhost' IDENTIFIED BY 'plauna'; GRANT ALL ON *.* TO 'plauna'@'localhost';"

PLAUNA_TEST_DB_HOST=127.0.0.1 PLAUNA_TEST_DB_PORT="$port" \
PLAUNA_TEST_DB_USER=plauna PLAUNA_TEST_DB_PASSWORD=plauna \
  clojure -M:test "$@"
