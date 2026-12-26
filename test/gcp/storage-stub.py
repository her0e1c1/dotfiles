"""Run the deletion client against a queue of HTTP responses without opening a socket."""

import http.client
import os
import runpy
from types import SimpleNamespace


class Storage:
    def __init__(self, host, timeout):
        assert host == "storage.googleapis.com"
        with open(os.environ["RESPONSES"]) as responses:
            self.responses = iter(responses.readlines())

    def request(self, method, url, headers):
        assert headers == {"Authorization": "Bearer stub-token"}
        with open(os.environ["CALLS"], "a") as calls:
            print(method, url, file=calls)

    def getresponse(self):
        status, _, body = next(self.responses).strip().partition(" ")
        return SimpleNamespace(status=int(status), read=lambda: body.encode())

    def close(self):
        pass


http.client.HTTPSConnection = Storage
runpy.run_path("delete/gcs.py", run_name="__main__")
