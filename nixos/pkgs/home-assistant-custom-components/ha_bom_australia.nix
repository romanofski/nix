{ lib, buildHomeAssistantComponent, fetchFromGitHub, home-assistant }:

buildHomeAssistantComponent rec {
  owner = "safepay";
  domain = "ha_bom_australia";
  version = "2.2.0";

  src = fetchFromGitHub {
    owner = owner;
    repo = domain;
    rev = "v${version}";
    hash = "sha256-VFn4vwzS26Qtr2oK39waM9zs+40B+yYK2GDZEI1WHLg=";
  };

  dependencies = [
  ];

  meta = with lib; {
    description = "HA BOM Australia custom component";
    homepage = "https://github.com/${owner}/${domain}";
    license = licenses.mit;
  };
}
