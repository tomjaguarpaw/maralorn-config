var network = require("./network.json");
var hera = network.hera;
var aliasCnames = network.publicAliases.athene
  .concat(network.publicAliases.hera)
  .filter(function (alias) {
    return alias !== "lists";
  })
  .map(function (alias) {
    return CNAME(alias, "hera.maralorn.de.");
  });
var vpnOnlyAAAA = Object.keys(network.vpnOnlyAAAA).map(function (alias) {
  return AAAA(alias, network.vpnOnlyAAAA[alias]);
});

D(
  "maralorn.de",
  NewRegistrar("none"),
  DnsProvider(NewDnsProvider("inwx")),
  DefaultTTL(3600),
  IGNORE("athene", "A,AAAA"),
  IGNORE("_acme-challenge", "TXT"),
  IGNORE("_acme-challenge.**", "TXT"),
  A("hera", hera.A),
  A("lists", hera.A),
  A("@", hera.A),
  AAAA("hera", hera.AAAA),
  AAAA("lists", hera.AAAA),
  AAAA("@", hera.AAAA),
  aliasCnames,
  vpnOnlyAAAA,
  MX("lists", 25, "hera.maralorn.de."),
  MX("@", 25, "hera.maralorn.de."),
  TXT("lists", "v=spf1 a mx -all"),
  TXT(
    "mail._domainkey.lists",
    "v=DKIM1; p=MIGfMA0GCSqGSIb3DQEBAQUAA4GNADCBiQKBgQDCBumVWkk61PiIFkPkORNAmhNZKCSQc8eEcawhl0Dej/AkvOMKmzpa+dgVMfqa2G+1JN6unFRUAJ6sSM0UIGGSQb9v22/icCF78KOVG3papslUwRoJp/q5U+NLJdFPXwToRmV5qzq7U/N8QB0RgVlyQxI557hvBDiT3ErNkSFsewIDAQAB",
  ),
  TXT(
    "mail._domainkey",
    "v=DKIM1; p=MIGfMA0GCSqGSIb3DQEBAQUAA4GNADCBiQKBgQDHPQLvjgT+oq9J/SrrUjA+SmgBno8oTotZWDYvp//GFc7ipHrJWIKLOBtjytIJfVQNhbu4H4OVMDkT/3uKQKevM9kKVWWD+ET7PXUEyQCZcEJ3ia38ZyMtAb8c2HlYh1RT47OkciON4bFNHzgElX+sOODxgY6g/xLsDL+byRjcowIDAQAB",
  ),
  TXT("@", "v=spf1 a mx ~all"),
);
