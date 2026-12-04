{ pkgs
, dnscheck-nixos-module
}:
pkgs.testers.runNixOSTest (
  { lib, pkgs, ... }: {
    name = "dnscheck-module-test";
    nodes.machine = {
      imports = [ dnscheck-nixos-module ];
      # The test VM has no internet access, so dnscheck needs a local resolver to check against.
      services.dnsmasq = {
        enable = true;
        resolveLocalQueries = true;
        settings.address = "/dnscheck.test/192.0.2.1";
      };
      services.dnscheck.enable = true;
      services.dnscheck.config.checks = [
        {
          type = "a";
          domain = "dnscheck.test";
          ip = "192.0.2.1";
        }
      ];
    };
    testScript = ''
      machine.start()
      machine.wait_for_unit("multi-user.target")
      machine.wait_for_unit("dnsmasq.service")
      machine.succeed("systemctl start dnscheck.service --wait")
      # The module writes the check report to the service user's home directory.
      report = machine.succeed("cat /root/.dnscheck")
      assert "dnscheck.test" in report, report
    '';
  }
)
