{
  pkgs,
  lib,
  ...
}:

# Launches the kopia web UI in a browser without the Electron app:
# starts a local `kopia server --ui` with a random password, opens the
# browser with credentials embedded in the URL and stops the server on exit.
pkgs.writeShellScriptBin "kopia-web" ''
  set -euo pipefail

  PORT=51515
  STATE_DIR="''${XDG_CACHE_HOME:-$HOME/.cache}/kopia-web"
  CERT="$STATE_DIR/server.crt"
  KEY="$STATE_DIR/server.key"
  mkdir -p "$STATE_DIR"
  chmod 700 "$STATE_DIR"

  # Stable self-signed certificate, so the browser security exception
  # (fixed port + fixed cert) only has to be accepted once.
  if [[ ! -f "$CERT" ]]; then
    ${pkgs.openssl}/bin/openssl req -x509 -newkey rsa:2048 -nodes -days 3650 \
      -keyout "$KEY" \
      -out "$CERT" \
      -subj "/CN=kopia-local" \
      -addext "subjectAltName=IP:127.0.0.1,DNS:localhost" >/dev/null 2>&1
  fi

  PASS="$(${pkgs.openssl}/bin/openssl rand -hex 24)"

  cleanup() {
    if [[ -n "''${SERVER_PID:-}" ]]; then
      kill "''${SERVER_PID}" 2>/dev/null || true
    fi
  }
  trap cleanup EXIT INT TERM

  ${pkgs.kopia}/bin/kopia server start --ui \
    --address="127.0.0.1:$PORT" \
    --async-repo-connect \
    --tls-cert-file="$CERT" \
    --tls-key-file="$KEY" \
    --server-username=kopia \
    --server-password="$PASS" \
    --server-control-username=server-control \
    --server-control-password="$PASS" &
  SERVER_PID=$!

  # Wait until the server accepts connections (up to ~10s).
  for _ in $(seq 1 50); do
    if (exec 3<>"/dev/tcp/127.0.0.1/$PORT") 2>/dev/null; then
      break
    fi
    if ! kill -0 "$SERVER_PID" 2>/dev/null; then
      echo "kopia server failed to start" >&2
      exit 1
    fi
    sleep 0.2
  done

  URL="https://kopia:$PASS@127.0.0.1:$PORT/"
  # Bold white output to make the access details stand out in the terminal
  echo -e "\033[1;37mKopia Web UI: https://127.0.0.1:$PORT\033[0m"
  echo -e "\033[1;37mLogin: kopia / $PASS\033[0m"
  echo -e "\033[1;37mPress Ctrl+C to stop the server\033[0m"

  # Firefox accepts embedded credentials for direct navigation;
  # otherwise the login above can be entered manually once.
  xdg-open "$URL" >/dev/null 2>&1 || true

  wait "$SERVER_PID"
''
