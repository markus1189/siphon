# The module on a machine of its own, against test/mock-reddit.py.
module:
{ pkgs, ... }:

let
  mockPort = 8443;
  certificate = pkgs.runCommand "reddit-test-certificate" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out
    openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -days 36500 \
      -subj /CN=reddit.test -addext subjectAltName=DNS:reddit.test \
      -keyout $out/key.pem -out $out/cert.pem
  '';
in
{
  name = "siphon";

  nodes.machine = {
    imports = [ module ];

    services.siphon = {
      enable = true;
      port = 9998;
      environmentFile = "/run/siphon-login.env";
      # By name and with HTTPS, like the real one: that needs the resolver and the system's certificates.
      tokenUrl = "https://reddit.test:${toString mockPort}";
      listingUrl = "https://reddit.test:${toString mockPort}";
    };

    networking.hosts."127.0.0.1" = [ "reddit.test" ];
    security.pki.certificateFiles = [ "${certificate}/cert.pem" ];

    systemd.services.mock-reddit.serviceConfig = {
      ExecStart = "${pkgs.python3}/bin/python3 ${../test}/mock-reddit.py ${toString mockPort} ${certificate}/cert.pem ${certificate}/key.pem";
      EnvironmentFile = "/run/siphon-login.env";
    };
  };

  testScript = ''
    import hashlib
    import json
    import re

    # Made up here, so that no file contains them.
    login = {
        name: hashlib.sha256(name.encode()).hexdigest()
        for name in ("REDDIT_CLIENT_ID", "REDDIT_CLIENT_SECRET", "REDDIT_USER")
    }

    def show(unit, *properties):
        return [machine.succeed(f"systemctl show --property={p} --value {unit}").strip() for p in properties]

    def journal(unit):
        return [json.loads(line) for line in machine.succeed(f"journalctl --unit={unit} --output=json").splitlines()]

    def fetch(path):
        return machine.succeed(f"curl --silent --show-error --fail-with-body 'http://localhost:9998{path}'")

    def feed(subreddit):
        return fetch(f"/?subreddit={subreddit}&threshold=60&view=rss")

    def failed_units():
        # As the host health report in nixos-config asks for them.
        return [unit["unit"] for unit in json.loads(machine.succeed("systemctl --failed --output=json --no-pager"))]

    machine.wait_for_unit("multi-user.target")

    with subtest("comes up by itself after a failure, and the check waits for it"):
        machine.wait_until_succeeds("systemctl show --property=SubState siphon | grep auto-restart", timeout=60)
        machine.succeed("systemctl start --no-block siphon-check")
        content = "".join(f"{name}={value}\n" for name, value in login.items())
        machine.succeed(f"install -m 0400 /dev/null /run/siphon-login.env && echo -n '{content}' > /run/siphon-login.env")
        machine.wait_for_unit("siphon", timeout=60)
        machine.wait_until_succeeds("systemctl show --property=SubState siphon-check | grep -E 'dead|failed'", timeout=60)
        assert show("siphon-check", "SubState", "Result") == ["dead", "success"]
        assert show("siphon", "StartLimitIntervalUSec") == ["0"]

    with subtest("does not wait for a network"):
        dependencies = " ".join(show("siphon", "After", "Wants", "Requires"))
        assert "network" not in dependencies, dependencies

    with subtest("serves a feed"):
        machine.succeed("systemctl start mock-reddit")
        machine.wait_for_open_port(${toString mockPort})
        first = feed("emacs")
        assert first.count("<item>") == 7, first
        assert fetch("/health") == "ok\n"

    with subtest("keeps the feed after a restart, without Reddit and without a network"):
        machine.succeed("systemctl stop mock-reddit")
        machine.succeed("ip link set eth0 down && ip link set eth1 down")
        machine.succeed("systemctl restart siphon")
        machine.wait_for_open_port(9998)
        assert feed("emacs") == first
        machine.succeed("ip link set eth0 up && ip link set eth1 up")

    with subtest("listens on 127.0.0.1 only"):
        # From here and not from another machine, where the firewall would hide a mistake.
        listening = machine.succeed("ss --listening --tcp --numeric --no-header --processes | grep siphon").splitlines()
        assert len(listening) == 1 and "127.0.0.1:9998" in listening[0], listening
        addresses = machine.wait_until_succeeds("ip -4 -brief address show eth1 | grep -o '[0-9.]*/' | tr -d /").split()
        assert addresses
        for address in addresses:
            machine.fail(f"curl --silent --max-time 5 http://{address}:9998/health")

    with subtest("a missing subreddit makes the check fail"):
        machine.succeed("systemctl start mock-reddit")
        machine.wait_for_open_port(${toString mockPort})
        feed("missing")
        machine.fail("systemctl start siphon-check")
        assert show("siphon-check", "ActiveState") == ["failed"]
        assert failed_units() == ["siphon-check.service"]
        messages = [entry["MESSAGE"] for entry in journal("siphon-check")]
        assert messages.count("r/missing: subreddit does not exist") == 1, messages

    with subtest("the timer goes on after a failure"):
        machine.succeed("systemctl show siphon-check.timer | grep 'OnBootUSec=10min'")
        # Counted from the start of the machine, so an hour after the failure.
        machine.succeed("systemctl show siphon-check.timer | grep -E 'OnUnitActiveUSec=1h ; next_elapse=1h '")

    with subtest("the check notices that the service is down"):
        machine.succeed("systemctl stop siphon")
        machine.fail("systemctl start siphon-check")
        messages = [entry["MESSAGE"] for entry in journal("siphon-check")]
        assert any("Failed to connect" in message or "Could not connect" in message for message in messages[-5:]), messages

    with subtest("the next check after a recovery clears the failure"):
        # Another database stands in for three days without a request for the bad feed.
        machine.succeed("mv /var/lib/siphon/siphon.db /var/lib/siphon/old.db")
        machine.succeed("systemctl start siphon siphon-check")
        assert show("siphon-check", "ActiveState") == ["inactive"]
        assert failed_units() == []

    with subtest("severities reach the journal"):
        entries = {entry["MESSAGE"]: entry["PRIORITY"] for entry in journal("siphon")}
        assert entries["listening on 127.0.0.1:9998"] == "6", entries
        failure = [priority for message, priority in entries.items() if message.startswith("r/missing, ")]
        assert failure == ["3"], entries

    with subtest("the login is not visible"):
        pid = show("siphon", "MainPID")[0]
        # The variables are there, so the search would find them.
        machine.succeed(f"tr '\\0' '\\n' < /proc/{pid}/environ | grep --quiet {login['REDDIT_CLIENT_SECRET']}")
        units = machine.succeed("systemctl cat siphon siphon-check")
        files = " ".join(sorted(set(re.findall(r"/nix/store/[^\s\"/]+(?:siphon|dhall)[^\s\"/]*", units))))
        assert "siphon.dhall" in files, files
        for value in login.values():
            machine.fail(f"journalctl --output=export | grep --text {value}")
            machine.fail(f"tr '\\0' ' ' < /proc/{pid}/cmdline | grep {value}")
            machine.fail(f"systemctl show siphon | grep {value}")
            machine.fail(f"grep --recursive --text {value} {files} /etc/systemd/system/")

    with subtest("the sandbox is strict"):
        print(machine.succeed("systemd-analyze security --no-pager siphon.service"))
        machine.succeed("systemd-analyze security --no-pager --threshold=20 siphon.service siphon-check.service")
  '';
}
