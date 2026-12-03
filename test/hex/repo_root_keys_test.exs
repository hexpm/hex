defmodule Hex.RepoRootKeysTest do
  use HexTest.Case

  test "the hexpm repository is verified with the Hex.pm root keys" do
    assert %{
             root_keys: [_, _, _] = root_keys,
             root_threshold: 2,
             min_key_list_version: 1,
             public_key: nil
           } = Hex.Repo.default_hexpm_repo()

    assert Enum.uniq(root_keys) == root_keys

    for root_key <- root_keys do
      [{:SubjectPublicKeyInfo, der, :not_encrypted}] = :public_key.pem_decode(root_key)

      assert :mix_hex_registry.public_key_algorithm(der) ==
               {:ok, :KEY_ALGORITHM_ECDSA_P384_SHA384}
    end

    Hex.State.put(:repos, %{"hexpm" => Hex.Repo.default_hexpm_repo()})
    repos = Hex.Config.read_repos("$repos": %{"hexpm:acme" => %{}})

    for name <- ["hexpm", "hexpm:acme"] do
      assert %{root_keys: ^root_keys, root_threshold: 2, min_key_list_version: 1} = repos[name]
    end
  end

  test "a hexpm repository with keys of its own isn't verified with the Hex.pm root keys" do
    default = Hex.Repo.default_hexpm_repo()

    assert %{"hexpm" => %{public_key: "public"} = with_public_key} =
             Hex.Repo.merge_hexpm(%{"hexpm" => %{public_key: "public"}}, default)

    refute Map.has_key?(with_public_key, :root_keys)
    refute Map.has_key?(with_public_key, :root_threshold)
    refute Map.has_key?(with_public_key, :min_key_list_version)

    assert %{"hexpm" => %{root_keys: ["root"]} = with_root_keys} =
             Hex.Repo.merge_hexpm(%{"hexpm" => %{root_keys: ["root"]}}, default)

    refute Map.has_key?(with_root_keys, :root_threshold)
    refute Map.has_key?(with_root_keys, :min_key_list_version)

    # A threshold that equals the one of the Hex.pm root keys is stored
    repos = %{"hexpm" => Map.put(with_root_keys, :root_threshold, 2)}

    assert %{"hexpm" => %{root_keys: ["root"], root_threshold: 2} = stored} =
             Hex.Repo.clean_hexpm(repos)

    assert %{"hexpm" => %{root_keys: ["root"], root_threshold: 2}} =
             Hex.Repo.merge_hexpm(%{"hexpm" => stored}, default)
  end
end
