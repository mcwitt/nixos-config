{
  lib,
  buildHomeAssistantComponent,
  fetchFromGitHub,
  gehomesdk,
  magicattr,
}:

buildHomeAssistantComponent rec {
  owner = "simbaja";
  domain = "ge_home";
  version = "2026.12.0";

  src = fetchFromGitHub {
    inherit owner;
    repo = "ha_gehome";
    rev = "v${version}";
    hash = "sha256-U0odw/dKxU/XmYQBdnYj5t7NxzDOi1+Ny0fWVCzb+jI=";
  };

  # The 0.1.7 patch preserves the API and fixes Python's removed AST aliases.
  postPatch = ''
    substituteInPlace custom_components/ge_home/manifest.json \
      --replace-fail 'magicattr==0.1.6' 'magicattr==${magicattr.version}'
  '';

  propagatedBuildInputs = [
    gehomesdk
    magicattr
  ];

  meta = with lib; {
    description = "GE Home Appliances (SmartHQ) for Home Assistant";
    homepage = "https://github.com/simbaja/ha_gehome";
    changelog = "https://github.com/simbaja/ha_gehome/blob/${src.rev}/CHANGELOG.md";
    license = licenses.mit;
    maintainers = with maintainers; [ ];
    mainProgram = "ha-gehome";
    platforms = platforms.all;
  };
}
