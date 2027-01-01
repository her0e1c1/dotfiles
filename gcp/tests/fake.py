import subprocess


class FakeCloud:
    def __init__(self):
        self.calls = []
        self.replies = {}

    def reply(self, *command, stdout="", code=0):
        self.replies[command] = (stdout, code)

    def settings(self, **values):
        stdout = "\0".join(f"{key}={value}" for key, value in values.items())
        self.reply("printenv", "-0", stdout=stdout)

    def invoke(self, *args, check=True, **options):
        self.calls.append(args)
        matches = [prefix for prefix in self.replies if args[: len(prefix)] == prefix]
        assert matches, f"Unexpected container command: {args}"
        stdout, code = self.replies[max(matches, key=len)]
        if check and code:
            raise subprocess.CalledProcessError(code, args)
        return subprocess.CompletedProcess(args, code, stdout, "")

    def commands(self, action):
        return [call for call in self.calls if action in call]
