"""Offline: python3 -B -m unittest discover -s openai/tests"""

import base64
from concurrent.futures import ThreadPoolExecutor
from contextlib import closing
import hashlib
from http.client import HTTPConnection
import io
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest
from unittest.mock import Mock, patch
from urllib.error import HTTPError
from urllib.parse import parse_qsl, urlencode, urlsplit

from cryptography.hazmat.primitives.asymmetric import rsa
import jwt

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import chatgpt as app


class ChatGPT(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.key = rsa.generate_private_key(public_exponent=65537, key_size=2048)

    def setUp(self):
        config = self.enterContext(tempfile.TemporaryDirectory())
        self.enterContext(patch.dict(os.environ, XDG_CONFIG_HOME=config))
        self.path = Path(config) / "luv/chatgpt/account.json"
        self.network = self.enterContext(patch.object(app, "urlopen"))
        self.enterContext(patch.object(jwt.PyJWKClient, "get_signing_key_from_jwt",
                                       return_value=Mock(key=self.key.public_key())))
        self.authorize = self.enterContext(patch.object(app, "authorize", return_value=(
            "nonce", dict(client_id="issued", grant_type="authorization_code"))))
        self.data = dict(token_type="Bearer", expires_in=3600, scope=app.SCOPES,
                         access_token="access-private", refresh_token="refresh-private",
                         id_token=self.sign())

    def sign(self, **overrides):
        now = int(time.time())
        claims = dict(sub="user", email="user@example.org", aud=["issued"],
                      iss=app.ISSUER, nonce="nonce", iat=now, exp=now + 3600)
        return jwt.encode(claims | overrides, self.key, algorithm="RS256", headers={"kid": "key"})

    def login(self):
        self.network.return_value = io.BytesIO(json.dumps(self.data).encode())
        result = app.main("login")
        self.assertEqual(result, {"status": "connected", "email": "user@example.org"})
        return json.loads(self.path.read_text())

    def test_cli(self):
        self.login()
        self.assertEqual(self.path.stat().st_mode & 0o777, 0o600)
        self.assertEqual(self.path.parent.stat().st_mode & 0o777, 0o700)
        for command in ("status", "token"):
            process = subprocess.run([sys.executable, "-I", app.__file__, command],
                                     check=True, capture_output=True, text=True)
            self.assertEqual(process.stderr, "")
            expected = {"status": "connected", "email": "user@example.org"}
            if command == "token":
                expected["access_token"] = "access-private"
            self.assertEqual(json.loads(process.stdout), expected)

    def test_validation_preserves_previous_session(self):
        original = self.login()
        for change in [dict(id_token=self.sign(**claims)) for claims in (
                dict(sub="someone"), dict(iss="elsewhere"), dict(aud="another"),
                dict(exp=1), dict(nonce="other"))] + [dict(scope="openid"),
                                                      dict(id_token=self.sign() + "BAD")]:
            self.network.return_value = io.BytesIO(json.dumps(self.data | change).encode())
            result = app.main("login")
            self.assertIn("error", result)
            self.assertNotIn("private", str(result))
            self.assertEqual(json.loads(self.path.read_text()), original)

    def test_concurrent_refresh_rotates_once(self):
        self.data["expires_in"] = 10
        self.login()
        self.network.reset_mock()
        rotated = dict(token_type="bearer", expires_in=1800, access_token="replacement",
                       refresh_token="rotated")
        self.network.return_value = io.BytesIO(json.dumps(rotated).encode())
        with ThreadPoolExecutor(4) as pool:
            replies = list(pool.map(app.main, ["token"] * 4))
        self.assertEqual([r["access_token"] for r in replies], ["replacement"] * 4)
        self.network.assert_called_once()
        self.assertEqual(dict(parse_qsl(self.network.call_args.args[1].decode())),
                         dict(grant_type="refresh_token", refresh_token="refresh-private",
                              client_id="issued", resource=app.RESOURCE))
        saved = json.loads(self.path.read_text())["session"]
        self.assertEqual(saved["refresh_token"], "rotated")
        self.assertEqual(saved["id_token"], self.data["id_token"])

    def test_refresh_window_and_withdrawn_scope(self):
        now = time.time()
        self.data.update(expires_in=50, earliest_refresh_at=now + 25)
        self.login()
        self.network.reset_mock()
        self.assertEqual(app.main("token")["access_token"], "access-private")
        self.network.assert_not_called()
        self.network.return_value = io.BytesIO(b'{"scope":"openid"}')
        with patch.object(time, "time", return_value=now + 26):
            self.assertEqual(app.main("token")["status"], "disconnected")
        self.assertNotIn("session", json.loads(self.path.read_text()))

    def test_refresh_errors(self):
        self.data["expires_in"] = 1
        record = self.login()
        self.network.side_effect = OSError("private")
        self.assertNotIn("private", str(app.main("token")))
        self.assertEqual(json.loads(self.path.read_text()), record)
        self.network.side_effect = HTTPError("", 400, "private", {},
                                             io.BytesIO(b'{"error":{"code":"invalid_grant"}}'))
        result = app.main("token")
        self.assertIn("error", result)
        self.assertEqual(result["status"], "disconnected")
        self.assertNotIn("session", json.loads(self.path.read_text()))

    def test_logout_and_return(self):
        record = self.login()
        endpoint = app.ISSUER + "/revoke"
        response = io.BytesIO()
        response.status = 200
        self.network.side_effect = [io.BytesIO(json.dumps(dict(revocation_endpoint=endpoint)).encode()),
                                    response]
        result = app.main("logout")
        self.assertNotIn("error", result)
        self.assertEqual(result["status"], "disconnected")
        url, body = self.network.call_args.args
        self.assertEqual(url, endpoint)
        self.assertEqual(dict(parse_qsl(body.decode())), dict(client_id="issued",
                         token="refresh-private", token_type_hint="refresh_token"))
        del record["session"]
        self.assertEqual(json.loads(self.path.read_text()), record)
        self.network.side_effect = None
        self.assertEqual(self.login()["ext_agent_host_id"], record["ext_agent_host_id"])
        self.assertEqual(self.authorize.call_args.args[1], "issued")

    def test_offline_logout(self):
        self.login()
        self.network.reset_mock()
        self.network.side_effect = OSError("private")
        with patch.object(time, "sleep"):
            result = app.main("logout")
        self.assertEqual(self.network.call_count, 3)
        self.assertIn("ChatGPT Settings", result["error"])
        self.assertNotIn("session", json.loads(self.path.read_text()))


class Browser(unittest.TestCase):
    def test_loopback(self):
        record = {"ext_agent_host_id": "host"}
        with ThreadPoolExecutor(1) as pool, patch.object(app, "open_browser") as browser:
            browser.return_value.poll.return_value = None
            pending = pool.submit(app.authorize, record, app.DYNAMIC)
            try:
                for _ in range(200):
                    if browser.called:
                        break
                    time.sleep(0.01)
                local = urlsplit(browser.call_args.args[0])
                self.assertEqual(local.hostname, "127.0.0.1")

                def get(path):
                    with closing(HTTPConnection(local.netloc, timeout=3)) as connection:
                        connection.request("GET", path)
                        response = connection.getresponse()
                        response.read()
                        return response

                url = urlsplit(get(local.path).getheader("Location"))
                self.assertEqual(url.netloc, "auth.openai.com")
                params = dict(parse_qsl(url.query))
                self.assertEqual(params["agent_name_hint"], "Luv")
                self.assertEqual(params["client_id"], app.DYNAMIC)
                self.assertEqual(params["code_challenge_method"], "S256")
                self.assertEqual(get(app.CALLBACK + "?state=bad&error=access_denied").status, 400)
                query = urlencode(dict(state=params["state"], client_id="issued", code="code"))
                self.assertEqual(get(app.CALLBACK + "?" + query).status, 200)
                nonce, grant = pending.result(timeout=3)
                self.assertEqual(nonce, params["nonce"])
                self.assertEqual(grant["client_id"], "issued")
                self.assertEqual(grant["redirect_uri"], params["redirect_uri"])
                digest = hashlib.sha256(grant["code_verifier"].encode()).digest()
                self.assertEqual(base64.urlsafe_b64encode(digest).decode().rstrip("="),
                                 params["code_challenge"])
            finally:
                browser.return_value.poll.return_value = 1
