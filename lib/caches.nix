# Every binary cache kategory's CI trusts, grouped by who can read it.
# Plain data: flake.nix checks CI's copy against it.
{
  # Anyone can read these, no credentials.
  public = {
    numtide = {
      url = "https://cache.numtide.com";
      key = "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g=";
    };
  };

  # Cachix private caches: a read needs a token.
  private = {
    kategory = {
      url = "https://kategory.cachix.org";
      key = "kategory.cachix.org-1:m12yTjotE5LqxSiBEAz4oSoHV6CwtpJm/dFOxf7yCVs=";
    };
  };
}
