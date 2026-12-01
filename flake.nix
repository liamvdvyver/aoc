{
  description = "C++ development environment for Advent of Code solutions";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; };
          clangdWithNixIncludes = pkgs.writeShellScriptBin "clangd" ''
            exec ${pkgs.clang-tools}/bin/clangd \
              --query-driver=${pkgs.clang}/bin/clang++ "$@"
          '';
        in
        {
          default = pkgs.mkShell {
            packages = with pkgs; [
              clang
              cmake
              lld
              z3
            ];

            # find_package(Z3 CONFIG REQUIRED) needs Z3's CMake package config.
            CMAKE_PREFIX_PATH = "${pkgs.z3}";

            # mkShell inherits GCC from its default stdenv; prefer the supplied
            # Clang toolchain for CMake projects configured from this shell.
            # clangd must explicitly trust Nix's compiler wrapper before it can
            # query the wrapper for the C++ standard-library include paths.
            shellHook = ''
              export CC=clang
              export CXX=clang++
              export PATH="${clangdWithNixIncludes}/bin:$PATH"
            '';
          };
        });
    };
}
