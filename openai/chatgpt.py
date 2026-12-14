"""Luv's single-account ChatGPT helper. Only `token` writes a bearer to stdout."""

import base64
from datetime import datetime
import fcntl
import hashlib
from http.client import HTTPException
from http.server import BaseHTTPRequestHandler, HTTPServer
import json
import os
from pathlib import Path
import secrets
import subprocess
import sys
import tempfile
import time
from urllib.error import HTTPError
from urllib.parse import parse_qs, urlencode
from urllib.request import urlopen
import uuid

ISSUER = "https://auth.openai.com"
RESOURCE = "https://api.openai.com/v1"
DYNAMIC = "dynamic_agent_client"
DIRECT = "chatgpt.tokens.use.direct"
SCOPES = f"openid profile email offline_access resource.invoke {DIRECT}"
CALLBACK = "/auth/callback"
UNUSABLE = {"invalid_grant", "invalid_refresh_token", "token_expired",
            "refresh_token_expired", "refresh_token_invalidated", "refresh_token_reused"}


class Failure(Exception):
    """Only fixed, user-facing messages may be returned to Lisp."""


def save(path, record):
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as out:
        try:
            out.write(json.dumps(record).encode())
            out.flush()
            os.fsync(out.fileno())
            os.replace(out.name, path)
        finally:
            Path(out.name).unlink(missing_ok=True)


def open_browser(url):
    # Never inherit Lisp's pipe or forward diagnostics from a browser launcher.
    launcher = "open" if sys.platform == "darwin" else "xdg-open"
    try:
        return subprocess.Popen([launcher, url], stdin=subprocess.DEVNULL,
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    except OSError:
        raise Failure("Set up a default desktop browser and try signing in again.")


def authorize(record, client):
    state = secrets.token_urlsafe(32)
    nonce = secrets.token_urlsafe(32)
    verifier = secrets.token_urlsafe(64)
    digest = hashlib.sha256(verifier.encode()).digest()
    # Keep the authorization URL (possibly including an ID hint) out of argv.
    start = "/start/" + secrets.token_urlsafe(32)
    result = {}

    class Handler(BaseHTTPRequestHandler):
        timeout = 3

        def log_message(self, *args):
            pass  # Request lines contain authorization codes.

        def do_GET(self):
            if self.headers.get("Host") != host:
                self.send_error(400)
                return
            if self.path == start:
                self.send_response(302)
                self.send_header("Location", url)
            else:
                path, _, query = self.path.partition("?")
                fields = parse_qs(query, keep_blank_values=True)
                if (path != CALLBACK or fields.get("state") != [state]
                        or any(len(v) != 1 for v in fields.values())):
                    self.send_error(400)
                    return
                result.update({k: v[0] for k, v in fields.items()})
                self.send_response(200)
            self.send_header("Cache-Control", "no-store")
            self.send_header("Referrer-Policy", "no-referrer")
            self.send_header("Content-Type", "text/plain; charset=utf-8")
            self.end_headers()
            self.wfile.write(b"Return to Luv to check sign-in. You can close this tab.")

    with HTTPServer(("127.0.0.1", 0), Handler) as server:
        host = f"127.0.0.1:{server.server_port}"
        redirect = f"http://{host}{CALLBACK}"
        params = dict(client_id=client, ext_agent_host_id=record["ext_agent_host_id"],
                      response_type="code", redirect_uri=redirect, scope=SCOPES,
                      resource=RESOURCE, state=state, nonce=nonce,
                      code_challenge_method="S256",
                      code_challenge=base64.urlsafe_b64encode(digest).decode().rstrip("="))
        if client == DYNAMIC:
            params["agent_name_hint"] = "Luv"
        elif "session" in record:
            params["id_token_hint"] = record["session"]["id_token"]
        url = ISSUER + "/api/accounts/authorize?" + urlencode(params)
        browser = open_browser(f"http://{host}{start}")
        deadline = time.monotonic() + 300
        server.timeout = 1
        while not result:
            if browser.poll():
                raise Failure("Cannot open the system browser. Check desktop settings.")
            if time.monotonic() >= deadline:
                raise Failure("ChatGPT sign-in timed out. Try signing in again.")
            server.handle_request()

    if "error" in result:
        raise Failure("ChatGPT authorization declined. Allow plan access to continue.")
    issued = result.get("client_id", client)
    if (not issued or issued == DYNAMIC or not result.get("code")
            or client not in (DYNAMIC, issued)):
        raise Failure("ChatGPT registration did not match. Try signing in again.")
    return nonce, dict(client_id=issued, code=result["code"], code_verifier=verifier,
                       redirect_uri=redirect, grant_type="authorization_code")


def verify(token, client, nonce, subject):
    import jwt

    try:
        header = jwt.get_unverified_header(token)
        if header.get("alg") != "RS256" or not header.get("kid"):
            raise ValueError
        keys = jwt.PyJWKClient(ISSUER + "/.well-known/jwks.json", timeout=10)
        key = keys.get_signing_key_from_jwt(token)
        claims = jwt.decode(token, key.key, algorithms=["RS256"], issuer=ISSUER,
                            audience=client, options={"require": ["iss", "aud", "sub", "iat", "exp"]})
        if (not claims["sub"].strip() or (subject and claims["sub"] != subject)
                or (nonce and not secrets.compare_digest(claims.get("nonce", ""), nonce))
                or claims.get("azp", client) != client
                or (isinstance(claims["aud"], list) and len(claims["aud"]) > 1
                    and "azp" not in claims)):
            raise ValueError
        return claims
    except (jwt.PyJWTError, ValueError, TypeError, AttributeError):
        raise Failure("Cannot verify ChatGPT identity. Check the account and sign in again.")


def exchange(grant):
    body = urlencode(dict(grant, resource=RESOURCE)).encode()
    try:
        with urlopen(ISSUER + "/api/accounts/oauth/token", body, timeout=15) as response:
            return json.load(response)
    except HTTPError as error:
        if error.code not in (400, 401, 403):
            raise
        data = json.load(error)
        reason = data.get("error", data)
        return {"error": reason.get("code") if isinstance(reason, dict) else reason}


def credentials(record, client, data, nonce=None):
    previous = {} if nonce else record["session"]
    scopes = data.get("scope", " ".join(previous.get("scopes", []))).split()
    if DIRECT not in scopes:
        raise Failure("Sign in again and allow Luv to use your ChatGPT plan.")
    refresh = data.get("refresh_token")
    access = data.get("access_token")
    lifetime = data.get("expires_in")
    if (data.get("token_type", "").lower() != "bearer"
            or not isinstance(lifetime, int) or lifetime <= 0
            or not all(isinstance(t, str) and t and not any(c.isspace() for c in t)
                       for t in (refresh, access))):
        raise Failure("Incomplete ChatGPT credentials. Sign in again.")
    updated = record.copy()
    if nonce or "id_token" in data:
        claims = verify(data["id_token"], client, nonce, record.get("subject"))
        updated.update(client_id=client, issuer=ISSUER, subject=claims["sub"],
                       email=claims.get("email", record.get("email")))
    earliest = data.get("earliest_refresh_at", 0)
    if isinstance(earliest, str):
        earliest = datetime.fromisoformat(earliest).timestamp()
    updated["session"] = dict(access_token=access, refresh_token=refresh,
                              id_token=data.get("id_token", previous.get("id_token")),
                              scopes=scopes, expires_at=time.time() + lifetime,
                              earliest_refresh_at=earliest)
    return updated


def revoke(record):
    body = urlencode(dict(client_id=record["client_id"], token_type_hint="refresh_token",
                          token=record["session"]["refresh_token"])).encode()
    for delay in (0, 1, 2):
        time.sleep(delay)
        try:
            with urlopen(ISSUER + "/.well-known/openid-configuration", timeout=5) as response:
                endpoint = json.load(response)["revocation_endpoint"]
            if not endpoint.startswith(ISSUER + "/"):
                return False
            with urlopen(endpoint, body, timeout=5) as response:
                return response.status == 200
        except HTTPError as error:
            if error.code < 500:
                break
        except (OSError, HTTPException):
            continue
        except (KeyError, TypeError, ValueError, AttributeError):
            break
    return False


def run(command, path, record):
    session = record.get("session")
    if command == "login":
        if not record:
            record["ext_agent_host_id"] = uuid.uuid4().urn
            save(path, record)
        client = record.get("client_id", DYNAMIC)
        for attempt in range(2):
            nonce, grant = authorize(record, client)
            client = grant["client_id"]
            data = exchange(grant)
            if data.get("error") != "invalid_grant" or attempt:
                break
        if "error" in data:
            raise Failure("ChatGPT rejected the sign-in. Try signing in again.")
        updated = credentials(record, client, data, nonce)
        save(path, updated)
        record.update(updated)
    elif command == "logout" and session:
        confirmed = revoke(record)
        del record["session"]
        save(path, record)
        if not confirmed:
            raise Failure("Signed out locally. Revocation unconfirmed; disconnect Luv in ChatGPT Settings.")
    elif command == "token":
        if not session or DIRECT not in session["scopes"]:
            raise Failure("Sign in with ChatGPT first.")
        now = time.time()
        if now < session["earliest_refresh_at"]:
            if now >= session["expires_at"]:
                raise Failure("ChatGPT cannot renew yet. Check your clock and retry shortly.")
        elif session["expires_at"] <= now + 60:
            client = record["client_id"]
            data = exchange(dict(client_id=client, grant_type="refresh_token",
                                 refresh_token=session["refresh_token"]))
            if data.get("error") in UNUSABLE:
                del record["session"]
                save(path, record)
                raise Failure("ChatGPT session expired. Sign in again.")
            if "error" in data:
                raise Failure("Cannot renew ChatGPT access. Retry later or sign in again.")
            # The previous grant has been consumed. Never retry it if the
            # replacement fails validation or no longer has plan permission.
            try:
                updated = credentials(record, client, data)
            except (Failure, ValueError, TypeError, AttributeError, KeyError):
                del record["session"]
                save(path, record)
                raise Failure("Cannot verify renewed ChatGPT access. Sign in again.")
            save(path, updated)
            record.update(updated)
        return record["session"]["access_token"]
    elif command not in ("logout", "status"):
        raise Failure("Choose login, logout, status or token.")


def main(command):
    record = {}
    reply = {}
    try:
        config = Path(os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config")
        directory = config / "luv" / "chatgpt"
        directory.mkdir(mode=0o700, parents=True, exist_ok=True)
        if directory.is_symlink() or directory.stat().st_uid != os.getuid():
            raise Failure("Check ownership of the Luv ChatGPT configuration directory.")
        directory.chmod(0o700)
        path = directory / "account.json"
        # Lock a separate inode: atomic replacement changes the credential inode.
        with (directory / "lock").open("a") as lock:
            if command != "status":
                fcntl.flock(lock, fcntl.LOCK_EX)
            if path.exists():
                if path.is_symlink() or path.stat().st_mode & 0o077:
                    raise Failure("Protect Luv's ChatGPT account.json with chmod 600.")
                record = json.loads(path.read_text())
            token = run(command, path, record)
            if token:
                reply["access_token"] = token
    except Failure as error:
        reply["error"] = str(error)
    except ImportError:
        reply["error"] = "Run Luv with Python 3, PyJWT and cryptography installed."
    except (OSError, HTTPException):
        reply["error"] = "Check network access and Luv configuration permissions, then retry."
    except Exception:
        reply["error"] = "Invalid ChatGPT response or local account data. Try signing in again."
    reply["status"] = "connected" if isinstance(record, dict) and record.get("session") else "disconnected"
    if isinstance(record, dict) and record.get("email"):
        reply["email"] = record["email"]
    return reply


if __name__ == "__main__":
    os.umask(0o077)
    print(json.dumps(main(sys.argv[1] if len(sys.argv) == 2 else "")))
