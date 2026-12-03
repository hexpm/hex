defmodule Mix.Tasks.Hex.RepoTest do
  use HexTest.Case

  @public_key """
  -----BEGIN PUBLIC KEY-----
  MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEApqREcFDt5vV21JVe2QNB
  Edvzk6w36aNFhVGWN5toNJRjRJ6m4hIuG4KaXtDWVLjnvct6MYMfqhC79HAGwyF+
  IqR6Q6a5bbFSsImgBJwz1oadoVKD6ZNetAuCIK84cjMrEFRkELtEIPNHblCzUkkM
  3rS9+DPlnfG8hBvGi6tvQIuZmXGCxF/73hU0/MyGhbmEjIKRtG6b0sJYKelRLTPW
  XgK7s5pESgiwf2YC/2MGDXjAJfpfCd0RpLdvd4eRiXtVlE9qO9bND94E7PgQ/xqZ
  J1i2xWFndWa6nfFnRxZmCStCOZWYYPlaxr+FZceFbpMwzTNs4g3d4tLNUcbKAIH4
  0wIDAQAB
  -----END PUBLIC KEY-----
  """

  @public_key_fingerprint "SHA256:O1LOYhHFW4kcrblKAxROaDEzLD8bn1seWbe5tq8TRsk"

  defp bypass_public_key() do
    bypass = Bypass.open()
    repos = Hex.State.fetch!(:repos)
    repos = put_in(repos["hexpm"].url, "http://localhost:#{bypass.port}")
    Hex.State.put(:repos, repos)

    Bypass.expect(bypass, fn %Plug.Conn{request_path: path} = conn ->
      case path do
        "/public_key" ->
          Plug.Conn.resp(conn, 200, @public_key)

        "/not_found/public_key" ->
          Plug.Conn.resp(conn, 404, "not found")
      end
    end)

    bypass
  end

  defp bypass_endpoint_url(bypass) do
    "http://localhost:#{bypass.port}"
  end

  test "add" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      File.write!("public_key.pem", @public_key)
      Mix.Tasks.Hex.Repo.run(["add", "reponame", "url", "--public-key", "public_key.pem"])

      assert [
               "$repos": %{
                 "reponame" => %{
                   auth_key: nil,
                   public_key: "-----BEGIN PUBLIC KEY" <> _,
                   url: "url"
                 }
               }
             ] = Hex.Config.read()

      File.write!("foo.pem", "INVALID PUBLIC KEY")

      assert_raise Mix.Error, fn ->
        Mix.Tasks.Hex.Repo.run(["add", "reponame", "url", "--public-key", "foo.pem"])
      end

      bypass = bypass_public_key()
      bypass_endpoint = bypass_endpoint_url(bypass)

      Mix.Tasks.Hex.Repo.run([
        "add",
        "another-reponame",
        bypass_endpoint,
        "--fetch-public-key",
        @public_key_fingerprint,
        "--auth-key",
        "AAAA"
      ])

      assert [
               "$repos": %{
                 "another-reponame" => %{
                   auth_key: "AAAA",
                   public_key: "-----BEGIN PUBLIC KEY" <> _,
                   url: ^bypass_endpoint
                 }
               }
             ] = Hex.Config.read()

      assert_raise Mix.Error, ~r/Public key fingerprint mismatch/, fn ->
        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame-wrong-fingerprint",
          bypass_endpoint,
          "--fetch-public-key",
          "WRONG-FINGERPRINT"
        ])
      end

      refute Keyword.get(Hex.Config.read(), :"$repos")["reponame-wrong-fingerprint"]

      assert catch_throw(
               Mix.Tasks.Hex.Repo.run([
                 "add",
                 "not-found-reponame",
                 "#{bypass_endpoint}/not_found",
                 "--fetch-public-key",
                 @public_key_fingerprint
               ])
             ) == {:exit_code, 1}

      assert_received {:mix_shell, :error, ["Downloading public key failed with code \"404\""]}

      Bypass.down(bypass)

      assert catch_throw(
               Mix.Tasks.Hex.Repo.run([
                 "add",
                 "reponame-connection-error",
                 bypass_endpoint,
                 "--fetch-public-key",
                 @public_key_fingerprint
               ])
             ) == {:exit_code, 1}

      assert_received {:mix_shell, :error, ["Downloading public key failed"]}
    end)
  end

  test "fetch public key uses netrc instead of the global OAuth token" do
    on_exit(fn -> System.delete_env("NETRC") end)

    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      File.write!(".netrc", """
      machine localhost
        login repo-user
        password repo-password
      """)

      System.put_env("NETRC", Path.join(File.cwd!(), ".netrc"))

      Hex.OAuth.store_token(%{
        access_token: "hexpm-user-token",
        refresh_token: "hexpm-refresh-token",
        expires_at: System.system_time(:second) + 3600
      })

      bypass = Bypass.open()

      Bypass.expect_once(bypass, "GET", "/public_key", fn conn ->
        assert Plug.Conn.get_req_header(conn, "authorization") == [
                 "Basic #{Base.encode64("repo-user:repo-password")}"
               ]

        Plug.Conn.resp(conn, 200, @public_key)
      end)

      Mix.Tasks.Hex.Repo.run([
        "add",
        "custom",
        "http://localhost:#{bypass.port}",
        "--fetch-public-key",
        @public_key_fingerprint
      ])

      assert Hex.Repo.get_repo("custom").public_key == @public_key
    end)
  end

  test "remove" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      Mix.Tasks.Hex.Repo.run(["add", "reponame", "url"])
      Mix.Tasks.Hex.Repo.run(["remove", "reponame"])
      assert ["$repos": %{}] = Hex.Config.read()
    end)
  end

  test "refuses a key for a Hex.pm organization repository" do
    assert_raise Mix.Error, ~r"mix hex.organization auth acme --key KEY", fn ->
      Mix.Tasks.Hex.Repo.run(["add", "hexpm:acme", "http://example.com", "--auth-key", "key"])
    end

    assert_raise Mix.Error, ~r"mix hex.organization auth acme --key KEY", fn ->
      Mix.Tasks.Hex.Repo.run(["set", "hexpm:acme", "--auth-key", "key"])
    end
  end

  test "refuses a key for the hexpm repository on repo.hex.pm when there is a user session" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      Mix.Tasks.Hex.Repo.run([
        "set",
        "hexpm",
        "--url",
        "https://repo.hex.pm",
        "--auth-key",
        "key"
      ])

      assert Hex.State.fetch!(:repos)["hexpm"].auth_key == "key"

      Hex.OAuth.store_token(%{
        access_token: "token",
        refresh_token: "refresh",
        expires_at: System.system_time(:second) + 3600
      })

      assert_raise Mix.Error, ~r"mix hex.user deauth", fn ->
        Mix.Tasks.Hex.Repo.run(["add", "hexpm", "https://repo.hex.pm/", "--auth-key", "key"])
      end

      assert_raise Mix.Error, ~r"mix hex.user deauth", fn ->
        Mix.Tasks.Hex.Repo.run(["set", "hexpm", "--auth-key", "key"])
      end

      Mix.Tasks.Hex.Repo.run(["set", "hexpm", "--url", "http://example.com"])
      assert Hex.State.fetch!(:repos)["hexpm"].url == "http://example.com"

      Mix.Tasks.Hex.Repo.run(["set", "hexpm", "--auth-key", "mirror_key"])
      assert Hex.State.fetch!(:repos)["hexpm"].auth_key == "mirror_key"

      assert_raise Mix.Error, ~r"mix hex.user deauth", fn ->
        Mix.Tasks.Hex.Repo.run([
          "set",
          "hexpm",
          "--url",
          "https://repo.hex.pm",
          "--auth-key",
          "key"
        ])
      end

      Mix.Tasks.Hex.Repo.run(["add", "hexpm", "http://example.com", "--auth-key", "mirror_key"])
      assert Hex.State.fetch!(:repos)["hexpm"].auth_key == "mirror_key"
    end)
  end

  test "set url" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      Mix.Tasks.Hex.Repo.run(["add", "reponame", "url"])
      Mix.Tasks.Hex.Repo.run(["set", "reponame", "--url", "other_url"])
      assert ["$repos": %{"reponame" => %{url: "other_url"}}] = Hex.Config.read()
    end)
  end

  test "show url" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      Mix.Tasks.Hex.Repo.run(["add", "reponame", "url"])
      Mix.Tasks.Hex.Repo.run(["show", "reponame", "--url"])

      assert_received {:mix_shell, :info, ["url"]}
    end)
  end

  test "show prints an empty line for a field without a value" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      Mix.Tasks.Hex.Repo.run(["add", "reponame", "url"])
      Mix.Tasks.Hex.Repo.run(["show", "reponame", "--public-key"])

      assert_received {:mix_shell, :info, [""]}
    end)
  end

  test "show prints repo config" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      Mix.Tasks.Hex.Repo.run(["add", "reponame", "url"])
      Mix.Tasks.Hex.Repo.run(["show", "reponame"])
      assert_received {:mix_shell, :info, [headers]}
      assert_received {:mix_shell, :info, [config]}
      assert headers =~ ~r{URL.*Public key.*Auth key}
      assert config =~ "url"
    end)
  end

  defp write_root_key(path, curve \\ :secp256r1) do
    {:ECPrivateKey, _, _, parameters, point, _} = :public_key.generate_key({:namedCurve, curve})

    entry = :public_key.pem_entry_encode(:SubjectPublicKeyInfo, {{:ECPoint, point}, parameters})
    pem = :public_key.pem_encode([entry])
    File.write!(path, pem)
    pem
  end

  describe "root keys" do
    test "add with --root-key configures the repo with root keys" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")

        Mix.Tasks.Hex.Repo.run(
          ~w(add reponame url --root-key root1.pem --root-key root2.pem --root-key root1.pem)
        )

        assert %{url: "url", root_keys: [^root1, ^root2]} = repo = Hex.Repo.get_repo("reponame")
        assert repo.public_key == nil

        assert %{root_keys: [^root1, ^root2], public_key: nil} =
                 repo = Hex.Config.read()[:"$repos"]["reponame"]

        refute Map.has_key?(repo, :root_key)

        assert Hex.Repo.root_trust("reponame") == {Enum.sort([root1, root2]), 1}
        assert Hex.Repo.root_trust("reponame:org") == {Enum.sort([root1, root2]), 1}
        assert Hex.Repo.root_trust("hexpm") == nil

        Hex.State.put(:unsafe_registry, true)
        assert Hex.Repo.root_trust("reponame") == nil
      end)
    end

    test "an organization repository takes the root keys of its repository" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root = write_root_key("root.pem")

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root.pem))
        Mix.Tasks.Hex.Repo.run(~w(add reponame:org url))

        assert %{root_keys: [^root], repo_organization: "org"} = Hex.Repo.get_repo("reponame:org")
        refute Map.has_key?(Hex.Config.read()[:"$repos"]["reponame:org"], :root_keys)
      end)
    end

    test "--root-key can't be combined with a public key" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        write_root_key("root.pem")
        File.write!("public_key.pem", @public_key)

        assert_raise Mix.Error, "--root-key can't be combined with --public-key", fn ->
          Mix.Tasks.Hex.Repo.run(
            ~w(add reponame url --root-key root.pem --public-key public_key.pem)
          )
        end

        assert_raise Mix.Error, "--root-key can't be combined with --fetch-public-key", fn ->
          Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root.pem --fetch-public-key abc))
        end

        Mix.Tasks.Hex.Repo.run(~w(add reponame url))

        assert_raise Mix.Error, "--root-key can't be combined with --public-key", fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame --root-key root.pem --public-key public_key.pem))
        end
      end)
    end

    test "--root-key is refused for an organization repository" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        write_root_key("root.pem")
        File.write!("public_key.pem", @public_key)
        message = ~r"Set them with `mix hex.repo set reponame --root-key PATH` instead"

        Mix.Tasks.Hex.Repo.run(~w(add reponame url))

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(~w(add reponame:org url --root-key root.pem))
        end

        refute Map.has_key?(Hex.State.fetch!(:repos), "reponame:org")

        Mix.Tasks.Hex.Repo.run(~w(add reponame:org url --public-key public_key.pem))

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame:org --root-key root.pem))
        end

        assert Hex.Repo.get_repo("reponame:org").public_key == @public_key
        assert Hex.Config.read()[:"$repos"]["reponame:org"].public_key == @public_key
      end)
    end

    test "add with two P-384 root keys and --root-threshold 2" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem", :secp384r1)
        root2 = write_root_key("root2.pem", :secp384r1)
        File.write!("root1_crlf.pem", String.replace(root1, "\n", "\r\n"))
        Hex.Stdlib.ensure_application!(:ssh)
        fingerprint1 = List.to_string(:mix_hex_repo.fingerprint(root1))
        fingerprint2 = List.to_string(:mix_hex_repo.fingerprint(root2))

        Mix.Tasks.Hex.Repo.run(
          ~w(add reponame url --root-key root1.pem --root-key root1_crlf.pem) ++
            ~w(--root-key root2.pem --root-threshold 2)
        )

        assert %{root_keys: [^root1, ^root2], root_threshold: 2} = Hex.Repo.get_repo("reponame")

        assert %{root_keys: [^root1, ^root2], root_threshold: 2} =
                 Hex.Config.read()[:"$repos"]["reponame"]

        flush()
        Mix.Tasks.Hex.Repo.run(["show", "reponame"])
        assert_received {:mix_shell, :info, [_headers]}
        assert_received {:mix_shell, :info, [config]}
        assert config =~ "2 of 2: #{fingerprint1}, #{fingerprint2}"

        Mix.Tasks.Hex.Repo.run(["list"])
        {:messages, messages} = Process.info(self(), :messages)

        assert Enum.any?(messages, fn {:mix_shell, :info, [row]} ->
                 row =~ "reponame" and row =~ "2 of 2: #{fingerprint1}, #{fingerprint2}"
               end)
      end)
    end

    test "a root key has to be an ECDSA P-256, ECDSA P-384 or ML-DSA-65 public key" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        File.write!("public_key.pem", @public_key)
        File.write!("foo.pem", "INVALID PUBLIC KEY")
        write_root_key("p521.pem", :secp521r1)

        assert_raise Mix.Error,
                     "Root key p521.pem isn't an ECDSA P-256, ECDSA P-384 or ML-DSA-65 public key",
                     fn -> Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key p521.pem)) end

        assert_raise Mix.Error,
                     "Root key public_key.pem isn't an ECDSA P-256, ECDSA P-384 or ML-DSA-65 public key",
                     fn ->
                       Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key public_key.pem))
                     end

        refute Map.has_key?(Hex.State.fetch!(:repos), "reponame")

        assert_raise Mix.Error, ~r"Could not decode public key", fn ->
          Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key foo.pem))
        end
      end)
    end

    test "the Hex.pm root keys aren't stored in the config" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        default = Hex.Repo.default_hexpm_repo()
        Hex.State.put(:repos, %{"hexpm" => default})

        Mix.Tasks.Hex.Repo.run(~w(set hexpm --url http://example.com))
        assert Hex.Config.read()[:"$repos"]["hexpm"] == %{url: "http://example.com"}

        assert %{root_keys: root_keys, root_threshold: 2, min_key_list_version: 1} =
                 Hex.Config.read_repos(Hex.Config.read())["hexpm"]

        assert root_keys == default.root_keys
      end)
    end

    test "set hexpm with keys of its own replaces the Hex.pm root keys" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        Hex.State.put(:repos, %{"hexpm" => Hex.Repo.default_hexpm_repo()})
        root = write_root_key("root.pem")
        File.write!("public_key.pem", @public_key)

        Mix.Tasks.Hex.Repo.run(~w(set hexpm --root-key root.pem))
        stored = Hex.Config.read()[:"$repos"]["hexpm"]
        assert stored.root_keys == [root]
        refute Map.has_key?(stored, :root_threshold)
        refute Map.has_key?(stored, :min_key_list_version)

        assert %{root_keys: [^root]} = repo = Hex.State.fetch!(:repos)["hexpm"]
        assert Hex.Repo.root_threshold(repo) == 1
        refute Map.has_key?(repo, :min_key_list_version)

        Mix.Tasks.Hex.Repo.run(~w(set hexpm --public-key public_key.pem))
        stored = Hex.Config.read()[:"$repos"]["hexpm"]
        assert stored.public_key == @public_key
        refute Map.has_key?(stored, :root_keys)
        refute Map.has_key?(stored, :min_key_list_version)

        Hex.State.put(:repos, Hex.Config.read_repos(Hex.Config.read()))
        repo = Hex.State.fetch!(:repos)["hexpm"]
        assert repo.public_key == @public_key
        refute repo[:root_keys]
        refute Map.has_key?(repo, :min_key_list_version)
      end)
    end

    test "set replaces a public key with root keys and root keys with a public key" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root = write_root_key("root.pem")
        File.write!("public_key.pem", @public_key)

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --public-key public_key.pem))
        Mix.Tasks.Hex.Repo.run(~w(set reponame --root-key root.pem))
        assert %{root_keys: [^root], public_key: nil} = Hex.Repo.get_repo("reponame")
        assert %{root_keys: [^root], public_key: nil} = Hex.Config.read()[:"$repos"]["reponame"]

        Mix.Tasks.Hex.Repo.run(~w(set reponame --public-key public_key.pem))
        assert %{root_keys: nil, public_key: @public_key} = Hex.Repo.get_repo("reponame")

        assert %{root_keys: nil, public_key: @public_key} =
                 Hex.Config.read()[:"$repos"]["reponame"]
      end)
    end

    test "an ML-DSA-65 key is a root key and shows the hash of its encoding" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        der =
          Base.decode16!("308207B2300B0609608648016503040312038207A100") <>
            :binary.copy(<<1>>, 1952)

        pem = :public_key.pem_encode([{:SubjectPublicKeyInfo, der, :not_encrypted}])
        File.write!("root.pem", pem)
        fingerprint = "SHA256:" <> Base.encode64(:crypto.hash(:sha256, der), padding: false)

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root.pem))
        assert %{root_keys: [^pem]} = Hex.Repo.get_repo("reponame")

        Mix.Tasks.Hex.Repo.run(["show", "reponame"])
        assert_received {:mix_shell, :info, [_headers]}
        assert_received {:mix_shell, :info, [config]}
        assert config =~ "1 of 1: " <> fingerprint
      end)
    end

    test "show and list print the fingerprints of the root keys" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")
        Hex.Stdlib.ensure_application!(:ssh)
        fingerprint1 = List.to_string(:mix_hex_repo.fingerprint(root1))
        fingerprint2 = List.to_string(:mix_hex_repo.fingerprint(root2))

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root1.pem --root-key root2.pem))
        flush()

        Mix.Tasks.Hex.Repo.run(["show", "reponame"])
        assert_received {:mix_shell, :info, [headers]}
        assert_received {:mix_shell, :info, [config]}
        assert headers =~ ~r{URL.*Public key.*Root keys.*Auth key}
        assert config =~ "#{fingerprint1}, #{fingerprint2}"

        Mix.Tasks.Hex.Repo.run(["list"])
        assert_received {:mix_shell, :info, [headers]}
        assert headers =~ ~r{Name.*URL.*Public key.*Root keys.*Auth key}
        assert {:messages, messages} = Process.info(self(), :messages)
        assert Enum.any?(messages, &match?({:mix_shell, :info, [row]} when is_binary(row), &1))

        assert Enum.any?(messages, fn {:mix_shell, :info, [row]} ->
                 row =~ "reponame" and row =~ "#{fingerprint1}, #{fingerprint2}"
               end)

        flush()
        Mix.Tasks.Hex.Repo.run(["show", "reponame", "--root-key"])
        assert_received {:mix_shell, :info, [pems]}
        assert pems == root1 <> "\n" <> root2
      end)
    end
  end

  describe "root threshold" do
    test "add with --root-threshold requires that many root keys to sign" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")

        Mix.Tasks.Hex.Repo.run(
          ~w(add reponame url --root-key root1.pem --root-key root2.pem --root-threshold 2)
        )

        assert %{root_keys: [^root1, ^root2], root_threshold: 2} = Hex.Repo.get_repo("reponame")

        assert %{root_keys: [^root1, ^root2], root_threshold: 2} =
                 Hex.Config.read()[:"$repos"]["reponame"]

        assert Hex.Repo.root_trust("reponame") == {Enum.sort([root1, root2]), 2}
      end)
    end

    test "the threshold is 1 without the option" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root1.pem --root-key root2.pem))

        assert Hex.Repo.root_trust("reponame") == {Enum.sort([root1, root2]), 1}
        assert Hex.Config.read()[:"$repos"]["reponame"].root_threshold == nil
      end)
    end

    test "the threshold has to be an integer from 1 to the number of root keys" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        write_root_key("root1.pem")
        write_root_key("root2.pem")
        add = ~w(add reponame url --root-key root1.pem --root-key root2.pem --root-threshold)

        for threshold <- ~w(0 3 -1 abc 2x 1.5) do
          message =
            "--root-threshold has to be an integer from 1 to 2, the number of root keys " <>
              "of the repository, got: #{threshold}"

          assert_raise Mix.Error, message, fn -> Mix.Tasks.Hex.Repo.run(add ++ [threshold]) end
        end

        refute Map.has_key?(Hex.State.fetch!(:repos), "reponame")

        Mix.Tasks.Hex.Repo.run(add ++ ["2"])

        assert_raise Mix.Error, ~r"has to be an integer from 1 to 2", fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame --root-threshold 3))
        end

        assert_raise Mix.Error, ~r"has to be an integer from 1 to 1", fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame --root-key root1.pem --root-threshold 2))
        end

        assert Hex.Repo.get_repo("reponame").root_threshold == 2
      end)
    end

    test "set --root-key with fewer root keys than the threshold needs a new threshold" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        write_root_key("root2.pem")

        Mix.Tasks.Hex.Repo.run(
          ~w(add reponame url --root-key root1.pem --root-key root2.pem --root-threshold 2)
        )

        message =
          "The repository requires 2 root keys to sign and would have 1. " <>
            "Give the new threshold with --root-threshold N"

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame --root-key root1.pem))
        end

        assert %{root_threshold: 2, root_keys: [_, _]} = Hex.Repo.get_repo("reponame")

        Mix.Tasks.Hex.Repo.run(~w(set reponame --root-key root1.pem --root-threshold 1))
        assert %{root_threshold: 1, root_keys: [^root1]} = Hex.Repo.get_repo("reponame")
      end)
    end

    test "--root-threshold needs root keys" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        File.write!("public_key.pem", @public_key)
        message = ~r"--root-threshold needs a repository with root keys"

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-threshold 1))
        end

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --public-key public_key.pem))

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame --root-threshold 1))
        end
      end)
    end

    test "--root-threshold can't be combined with a public key" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        File.write!("public_key.pem", @public_key)
        write_root_key("root.pem")

        assert_raise Mix.Error, "--root-threshold can't be combined with --public-key", fn ->
          Mix.Tasks.Hex.Repo.run(
            ~w(add reponame url --public-key public_key.pem --root-threshold 1)
          )
        end

        assert_raise Mix.Error,
                     "--root-threshold can't be combined with --fetch-public-key",
                     fn ->
                       Mix.Tasks.Hex.Repo.run(
                         ~w(add reponame url --fetch-public-key abc --root-threshold 1)
                       )
                     end

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root.pem))

        assert_raise Mix.Error, "--root-threshold can't be combined with --public-key", fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame --public-key public_key.pem --root-threshold 1))
        end

        assert %{root_keys: [_], public_key: nil} = Hex.Repo.get_repo("reponame")
      end)
    end

    test "the same root key in two files counts as one" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")
        crlf = String.replace(root1, "\n", "\r\n")
        File.write!("root1_crlf.pem", crlf)
        refute crlf == root1
        Hex.Stdlib.ensure_application!(:ssh)
        fingerprint1 = List.to_string(:mix_hex_repo.fingerprint(root1))
        fingerprint2 = List.to_string(:mix_hex_repo.fingerprint(root2))

        message =
          "--root-threshold has to be an integer from 1 to 1, the number of root keys " <>
            "of the repository, got: 2"

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(
            ~w(add reponame url --root-key root1.pem --root-key root1_crlf.pem --root-threshold 2)
          )
        end

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root1.pem --root-key root2.pem))

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(
            ~w(set reponame --root-key root1.pem --root-key root1_crlf.pem --root-threshold 2)
          )
        end

        Mix.Tasks.Hex.Repo.run(~w(set reponame --root-key root1_crlf.pem --root-key root1.pem))
        assert Hex.Repo.get_repo("reponame").root_keys == [crlf]

        # Root keys that are already stored twice count as one too
        Hex.State.update!(:repos, &put_in(&1["reponame"].root_keys, [root1, crlf, root2]))

        assert_raise Mix.Error, ~r"has to be an integer from 1 to 2", fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame --root-threshold 3))
        end

        Mix.Tasks.Hex.Repo.run(~w(set reponame --root-threshold 2))
        flush()
        Mix.Tasks.Hex.Repo.run(["show", "reponame"])
        assert_received {:mix_shell, :info, [_headers]}
        assert_received {:mix_shell, :info, [config]}
        assert config =~ "2 of 2: #{fingerprint1}, #{fingerprint2}"
      end)
    end

    test "set changes the threshold and set --public-key clears it" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")
        File.write!("public_key.pem", @public_key)

        Mix.Tasks.Hex.Repo.run(~w(add reponame url --root-key root1.pem --root-key root2.pem))
        Mix.Tasks.Hex.Repo.run(~w(set reponame --root-threshold 2))
        assert Hex.Repo.root_trust("reponame") == {Enum.sort([root1, root2]), 2}
        assert Hex.Config.read()[:"$repos"]["reponame"].root_threshold == 2

        Mix.Tasks.Hex.Repo.run(~w(set reponame --url other))
        assert %{url: "other", root_threshold: 2} = Hex.Repo.get_repo("reponame")

        Mix.Tasks.Hex.Repo.run(~w(set reponame --public-key public_key.pem))

        assert %{root_keys: nil, root_threshold: nil, public_key: @public_key} =
                 Hex.Repo.get_repo("reponame")

        assert %{root_keys: nil, root_threshold: nil} = Hex.Config.read()[:"$repos"]["reponame"]
      end)
    end

    test "an organization repository takes the threshold of its repository" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")

        Mix.Tasks.Hex.Repo.run(
          ~w(add reponame url --root-key root1.pem --root-key root2.pem --root-threshold 2)
        )

        Mix.Tasks.Hex.Repo.run(~w(add reponame:org url))

        assert Hex.Repo.root_trust("reponame:org") == {Enum.sort([root1, root2]), 2}
        assert Hex.Repo.root_trust("reponame:other") == {Enum.sort([root1, root2]), 2}
        refute Map.has_key?(Hex.Config.read()[:"$repos"]["reponame:org"], :root_threshold)

        message = ~r"Set their threshold with `mix hex.repo set reponame --root-threshold N`"

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(~w(set reponame:org --root-threshold 1))
        end

        assert_raise Mix.Error, message, fn ->
          Mix.Tasks.Hex.Repo.run(~w(add reponame:new url --root-threshold 1))
        end

        assert Hex.Repo.root_trust("reponame:org") == {Enum.sort([root1, root2]), 2}

        Mix.Tasks.Hex.Repo.run(~w(set reponame --root-threshold 1))
        assert Hex.Repo.root_trust("reponame:other") == {Enum.sort([root1, root2]), 1}
      end)
    end

    test "show and list print the threshold with the root keys" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())
        root1 = write_root_key("root1.pem")
        root2 = write_root_key("root2.pem")
        Hex.Stdlib.ensure_application!(:ssh)
        fingerprint1 = List.to_string(:mix_hex_repo.fingerprint(root1))
        fingerprint2 = List.to_string(:mix_hex_repo.fingerprint(root2))

        Mix.Tasks.Hex.Repo.run(
          ~w(add reponame url --root-key root1.pem --root-key root2.pem --root-threshold 2)
        )

        flush()
        Mix.Tasks.Hex.Repo.run(["show", "reponame"])
        assert_received {:mix_shell, :info, [_headers]}
        assert_received {:mix_shell, :info, [config]}
        assert config =~ "2 of 2: #{fingerprint1}, #{fingerprint2}"

        Mix.Tasks.Hex.Repo.run(["list"])
        {:messages, messages} = Process.info(self(), :messages)

        assert Enum.any?(messages, fn {:mix_shell, :info, [row]} ->
                 row =~ "reponame" and row =~ "2 of 2: #{fingerprint1}, #{fingerprint2}"
               end)

        flush()
        Mix.Tasks.Hex.Repo.run(["show", "reponame", "--root-threshold"])
        assert_received {:mix_shell, :info, ["2"]}

        Mix.Tasks.Hex.Repo.run(~w(set reponame --root-threshold 1))
        Mix.Tasks.Hex.Repo.run(["show", "reponame", "--root-threshold"])
        assert_received {:mix_shell, :info, ["1"]}

        Mix.Tasks.Hex.Repo.run(["show", "hexpm", "--root-threshold"])
        assert_received {:mix_shell, :info, [""]}
      end)
    end
  end

  test "show raises an error when called with non-existant repo name" do
    in_tmp(fn ->
      Hex.State.put(:config_home, File.cwd!())

      assert_raise Mix.Error, "Config does not contain repo non-existant-reponame", fn ->
        Mix.Tasks.Hex.Repo.run(["show", "non-existant-reponame"])
      end
    end)
  end

  describe "OAuth exchange configuration" do
    test "add with --oauth-exchange enables OAuth token exchange" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame",
          "http://example.com",
          "--oauth-exchange"
        ])

        config = Hex.Config.read()
        repo = config[:"$repos"]["reponame"]
        assert repo.oauth_exchange == true
      end)
    end

    test "add without --oauth-exchange disables OAuth token exchange by default for non-hexpm repos" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame",
          "http://example.com"
        ])

        config = Hex.Config.read()
        repo = config[:"$repos"]["reponame"]
        assert repo.oauth_exchange == false
      end)
    end

    test "add with --oauth-exchange-url sets custom OAuth exchange URL" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame",
          "http://example.com",
          "--oauth-exchange-url",
          "http://custom-oauth.com"
        ])

        config = Hex.Config.read()
        repo = config[:"$repos"]["reponame"]
        assert repo.oauth_exchange_url == "http://custom-oauth.com"
      end)
    end

    test "add with both --oauth-exchange and --oauth-exchange-url" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame",
          "http://example.com",
          "--oauth-exchange",
          "--oauth-exchange-url",
          "http://custom-oauth.com"
        ])

        config = Hex.Config.read()
        repo = config[:"$repos"]["reponame"]
        assert repo.oauth_exchange == true
        assert repo.oauth_exchange_url == "http://custom-oauth.com"
      end)
    end

    test "set with --oauth-exchange enables OAuth token exchange" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run(["add", "reponame", "http://example.com"])
        Mix.Tasks.Hex.Repo.run(["set", "reponame", "--oauth-exchange"])

        config = Hex.Config.read()
        repo = config[:"$repos"]["reponame"]
        assert repo.oauth_exchange == true
      end)
    end

    test "set with --oauth-exchange-url updates custom OAuth exchange URL" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run(["add", "reponame", "http://example.com"])

        Mix.Tasks.Hex.Repo.run([
          "set",
          "reponame",
          "--oauth-exchange-url",
          "http://new-oauth.com"
        ])

        config = Hex.Config.read()
        repo = config[:"$repos"]["reponame"]
        assert repo.oauth_exchange_url == "http://new-oauth.com"
      end)
    end

    test "show with --oauth-exchange displays oauth_exchange setting" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame",
          "http://example.com"
        ])

        Mix.Tasks.Hex.Repo.run(["show", "reponame", "--oauth-exchange"])

        assert_received {:mix_shell, :info, ["false"]}
      end)
    end

    test "show with --oauth-exchange-url displays custom OAuth URL" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame",
          "http://example.com",
          "--oauth-exchange-url",
          "http://custom-oauth.com"
        ])

        Mix.Tasks.Hex.Repo.run(["show", "reponame", "--oauth-exchange-url"])

        assert_received {:mix_shell, :info, ["http://custom-oauth.com"]}
      end)
    end

    test "add with auth key defaults to no oauth exchange for non-hexpm repos" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "reponame",
          "http://example.com",
          "--auth-key",
          "my-api-key"
        ])

        config = Hex.Config.read()
        repo = config[:"$repos"]["reponame"]
        assert repo.auth_key == "my-api-key"
        assert repo.oauth_exchange == false
      end)
    end

    test "list displays repos with different OAuth exchange settings" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "repo1",
          "http://example1.com",
          "--oauth-exchange"
        ])

        Mix.Tasks.Hex.Repo.run(["add", "repo2", "http://example2.com"])

        Mix.Tasks.Hex.Repo.run(["list"])

        assert_received {:mix_shell, :info, [header]}
        assert header =~ "Name"

        messages =
          Stream.unfold(nil, fn _ ->
            receive do
              {:mix_shell, :info, [msg]} -> {msg, nil}
            after
              0 -> nil
            end
          end)
          |> Enum.to_list()

        all_output = Enum.join([header | messages], "\n")
        assert all_output =~ "repo1"
        assert all_output =~ "repo2"
      end)
    end

    test "add repo named 'hexpm' defaults to oauth_exchange enabled" do
      in_tmp(fn ->
        Hex.State.put(:config_home, File.cwd!())

        Mix.Tasks.Hex.Repo.run([
          "add",
          "hexpm",
          "http://example.com"
        ])

        # Check the actual repo state (after merging with defaults)
        # not the raw config (which may have oauth_exchange removed if it matches default)
        repo = Hex.State.fetch!(:repos)["hexpm"]
        assert repo.oauth_exchange == true
      end)
    end
  end
end
