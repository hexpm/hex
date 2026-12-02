defmodule Hex.Registry.ServerKeyListsTest do
  use HexTest.Case, async: false
  alias Hex.Registry.Server, as: Registry

  @day 24 * 60 * 60

  setup do
    bypass = Bypass.open()
    {:ok, files} = Agent.start_link(fn -> %{} end)
    {:ok, requests} = Agent.start_link(fn -> [] end)
    keys = %{root: generate_key(), intermediate: generate_key(), signing: generate_key()}

    Bypass.stub(bypass, "GET", "/:path", fn conn -> serve(conn, files, requests) end)
    Bypass.stub(bypass, "GET", "/:dir/:path", fn conn -> serve(conn, files, requests) end)
    Bypass.stub(bypass, "GET", "/:a/:b/:dir/:path", fn conn -> serve(conn, files, requests) end)

    put_repo("acme", %{
      url: "http://localhost:#{bypass.port}",
      public_key: nil,
      root_keys: [root_pem(keys.root)],
      auth_key: "secret",
      trusted: true,
      oauth_exchange: false
    })

    Hex.State.put(:shell_process, self())
    context = %{bypass: bypass, files: files, requests: requests, keys: keys}
    put_key_lists(context, 1)
    {:ok, context}
  end

  defp serve(conn, files, requests) do
    authorization = Plug.Conn.get_req_header(conn, "authorization")
    Agent.update(requests, &[{conn.request_path, authorization} | &1])

    case Agent.get(files, & &1[conn.request_path]) do
      nil -> Plug.Conn.resp(conn, 404, "")
      {etag, body} -> respond(conn, etag, body)
    end
  end

  defp respond(conn, etag, body) do
    if Plug.Conn.get_req_header(conn, "if-none-match") == [etag] do
      Plug.Conn.resp(conn, 304, "")
    else
      conn
      |> Plug.Conn.put_resp_header("etag", etag)
      |> Plug.Conn.resp(200, body)
    end
  end

  defp put_file(%{files: files}, path, body) do
    etag = inspect(Base.encode16(:crypto.hash(:sha256, body)))
    Agent.update(files, &Map.put(&1, path, {etag, body}))
  end

  defp delete_file(%{files: files}, path), do: Agent.update(files, &Map.delete(&1, path))

  defp requests(%{requests: requests}, path) do
    Agent.get(requests, fn list -> for {^path, authorization} <- list, do: authorization end)
  end

  defp put_repo(name, repo) do
    Hex.State.update!(:repos, &Map.put(&1, name, repo))
  end

  defp generate_key(), do: :public_key.generate_key({:namedCurve, :secp256r1})

  defp root_pem(key) do
    der = :mix_hex_registry.public_key_der(key)
    :public_key.pem_encode([{:SubjectPublicKeyInfo, der, :not_encrypted}])
  end

  defp key(key, fields \\ %{}) do
    Map.merge(
      %{
        algorithm: :KEY_ALGORITHM_ECDSA_P256_SHA256,
        public_key: :mix_hex_registry.public_key_der(key),
        status: :KEY_ACTIVE
      },
      fields
    )
  end

  # Serves both key lists at `version`. `opts` replaces the keys of a list or
  # the time the lists expire.
  defp put_key_lists(%{keys: keys} = context, version, opts \\ []) do
    expires_at = opts[:expires_at] || System.system_time(:second) + @day

    intermediate = %{
      version: version,
      expires_at: expires_at,
      intermediate_keys: [key(keys.intermediate)],
      root_keys: opts[:root_keys] || [key(keys.root)]
    }

    signing = %{
      version: version,
      expires_at: expires_at,
      signing_keys: opts[:signing_keys] || [key(keys.signing)]
    }

    put_file(
      context,
      "/keys/intermediate",
      :mix_hex_registry.build_intermediate_keys(intermediate, [keys.root])
    )

    put_file(
      context,
      "/keys/signing",
      :mix_hex_registry.build_signing_keys(signing, [keys.intermediate])
    )
  end

  defp put_package(context, path, repository, name, versions, signing_key) do
    releases =
      Enum.map(versions, fn version ->
        %{
          version: version,
          inner_checksum: :crypto.hash(:sha256, "inner #{version}"),
          outer_checksum: :crypto.hash(:sha256, "outer #{version}"),
          dependencies: []
        }
      end)

    package = %{repository: repository, name: name, releases: releases}
    put_file(context, path, :mix_hex_registry.build_package(package, :none, [signing_key]))
  end

  defp put_package(context, name, versions, signing_key \\ nil) do
    signing_key = signing_key || context.keys.signing
    put_package(context, "/packages/#{name}", "acme", name, versions, signing_key)
  end

  defp open(fun) do
    in_tmp(fn ->
      Hex.State.put(:cache_home, File.cwd!())
      reopen()
      fun.()
    end)
  end

  defp reopen() do
    Registry.close()
    Registry.open(check_version: false, registry_path: Path.join(File.cwd!(), "cache.bin"))
  end

  defp versions(repo, package) do
    with {:ok, versions} <- Registry.versions(repo, package) do
      Enum.map(versions, &to_string/1)
    end
  end

  # Makes the stored key lists as old as if they were last updated `seconds` ago
  defp age_key_lists(seconds) do
    :sys.replace_state(Registry, fn %{ets: tid} = state ->
      [{key, stored}] = :ets.match_object(tid, {{:key_lists, :_}, :_})
      :ets.insert(tid, {key, %{stored | updated_at: stored.updated_at - seconds}})
      state
    end)
  end

  defp cached_keys() do
    %{ets: tid} = :sys.get_state(Registry)
    for {key, _value} <- :ets.tab2list(tid), is_tuple(key), do: key
  end

  test "the first fetch updates the key lists and verifies the package", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      assert requests(context, "/keys/intermediate") == [[]]
      assert requests(context, "/keys/signing") == [[]]
      assert requests(context, "/packages/foo") == [["secret"]]

      put_package(context, "bar", ["2.0.0"])
      reopen()
      assert :ok = Registry.prefetch([{"acme", "bar"}])
      assert versions("acme", "bar") == ["2.0.0"]
      assert length(requests(context, "/keys/intermediate")) == 1
      refute_received {:mix_shell, :error, _}
    end)
  end

  test "key lists that were updated more than 24 hours ago are updated", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]
      age_key_lists(@day + 1)

      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]
      assert length(requests(context, "/keys/intermediate")) == 2
      assert length(requests(context, "/keys/signing")) == 2
    end)
  end

  test "an untrusted signature runs one key list update and fetches the file again", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      new_key = generate_key()
      put_key_lists(context, 2, signing_keys: [key(context.keys.signing), key(new_key)])
      put_package(context, "foo", ["1.0.0", "1.1.0"], new_key)
      put_package(context, "bar", ["2.0.0"], new_key)

      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}, {"acme", "bar"}])
      assert versions("acme", "foo") == ["1.0.0", "1.1.0"]
      assert versions("acme", "bar") == ["2.0.0"]

      assert length(requests(context, "/keys/intermediate")) == 2
      assert length(requests(context, "/keys/signing")) == 2
      assert length(requests(context, "/packages/foo")) == 3
      refute_received {:mix_shell, :error, _}
    end)
  end

  test "an untrusted signature after the update fails without the cached entry", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      put_package(context, "foo", ["1.0.0", "6.6.6"], generate_key())
      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])

      assert_raise Mix.Error,
                   ~r"Failed to fetch record for acme/foo from registry: untrusted_signature",
                   fn -> Registry.versions("acme", "foo") end

      assert_raise Mix.Error, ~r"untrusted_signature", fn ->
        Registry.outer_checksum("acme", "foo", "1.0.0")
      end

      assert length(requests(context, "/keys/signing")) == 2
      assert length(requests(context, "/packages/foo")) == 3

      # The stored state stays as it was
      put_package(context, "foo", ["1.0.0"])
      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]
    end)
  end

  test "a failed update with unexpired stored key lists warns and continues", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      age_key_lists(@day + 1)
      delete_file(context, "/keys/signing")
      put_package(context, "foo", ["1.0.0", "1.1.0"])

      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0", "1.1.0"]

      assert_received {:mix_shell, :error, [warning]}
      warning = IO.iodata_to_binary(warning)

      assert warning =~
               "Failed to update the registry key lists of repository acme: key_list_unavailable"

      assert warning =~ "Hex continues with the key lists it has stored"
    end)
  end

  test "a failed update without stored key lists fails", context do
    put_package(context, "foo", ["1.0.0"])
    delete_file(context, "/keys/intermediate")

    open(fn ->
      assert_raise Mix.Error,
                   ~r"Failed to update the registry key lists of repository acme: key_list_unavailable",
                   fn -> Registry.prefetch([{"acme", "foo"}]) end

      assert requests(context, "/packages/foo") == []
    end)
  end

  test "a failed update with expired stored key lists fails", context do
    put_package(context, "foo", ["1.0.0"])
    put_key_lists(context, 1, expires_at: System.system_time(:second) + 2)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      Process.sleep(2100)
      reopen()

      assert_raise Mix.Error,
                   ~r"key_list_expired, a key list expired at \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ and the local time is \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ",
                   fn -> Registry.prefetch([{"acme", "foo"}]) end
    end)
  end

  test "a signing key list that expires too far ahead fails with both times", context do
    put_package(context, "foo", ["1.0.0"])
    put_key_lists(context, 1, expires_at: System.system_time(:second) + 61 * @day)

    open(fn ->
      assert_raise Mix.Error,
                   ~r"key_list_expiry_too_far, the signing key list expires at \d{4}-.*Z, more than 60 days after the local time, which is \d{4}-.*Z",
                   fn -> Registry.prefetch([{"acme", "foo"}]) end
    end)
  end

  test "a revoked key drops the cached entries of the repositories with its root keys",
       context do
    put_package(context, "foo", ["1.0.0"])
    put_package(context, "bar", ["2.0.0"])
    put_package(context, "/repos/org/packages/baz", "org", "baz", ["3.0.0"], context.keys.signing)

    put_repo("other", %{
      url: "http://localhost:#{context.bypass.port}/other",
      public_key: nil,
      root_keys: [root_pem(generate_key())],
      auth_key: nil,
      trusted: true,
      oauth_exchange: false
    })

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}, {"acme", "bar"}, {"acme:org", "baz"}])
      assert versions("acme", "bar") == ["2.0.0"]
      assert versions("acme:org", "baz") == ["3.0.0"]

      :sys.replace_state(Registry, fn %{ets: tid} = state ->
        :ets.insert(tid, {{:repo, "other"}, "http://localhost:#{context.bypass.port}/other"})
        :ets.insert(tid, {{:versions, "other", "qux"}, ["4.0.0"]})
        :ets.insert(tid, {{:registry_etag, "other", "qux"}, "etag"})
        state
      end)

      new_key = generate_key()

      put_key_lists(context, 2,
        signing_keys: [key(context.keys.signing, %{status: :KEY_REVOKED}), key(new_key)]
      )

      put_package(context, "foo", ["1.0.0", "1.1.0"], new_key)
      age_key_lists(@day + 1)

      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0", "1.1.0"]

      keys = cached_keys()
      refute {:versions, "acme", "bar"} in keys
      refute {:registry_etag, "acme", "bar"} in keys
      refute {:versions, "acme:org", "baz"} in keys
      refute {:registry_etag, "acme:org", "baz"} in keys
      assert {:versions, "other", "qux"} in keys
      assert {:registry_etag, "other", "qux"} in keys
    end)
  end

  test "a key revoked after an entry was fetched fetches the entry again", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      new_key = generate_key()

      put_key_lists(context, 2,
        signing_keys: [key(context.keys.signing, %{status: :KEY_REVOKED}), key(new_key)]
      )

      put_package(context, "bar", ["2.0.0"], new_key)
      assert :ok = Registry.prefetch([{"acme", "bar"}])
      assert versions("acme", "bar") == ["2.0.0"]

      # foo is still signed by the revoked key
      assert_raise Mix.Error, ~r"acme/foo from registry: untrusted_signature", fn ->
        Registry.versions("acme", "foo")
      end

      refute {:versions, "acme", "foo"} in cached_keys()
    end)
  end

  test "retiring root keys print a warning with the time they retire", context do
    put_package(context, "foo", ["1.0.0"])

    put_key_lists(context, 1,
      root_keys: [key(context.keys.root, %{status: :KEY_RETIRING, retires_at: 1_900_000_000})]
    )

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      assert_received {:mix_shell, :error, [warning]}
      warning = IO.iodata_to_binary(warning)
      assert warning =~ "The root keys that Hex has for repository acme are being retired"
      assert warning =~ "at 2030-03-17T17:46:40Z"
      assert warning =~ "Update Hex with `mix local.hex`"
    end)
  end

  test "an organization repository uses the key lists of its repository", context do
    put_package(context, "foo", ["1.0.0"])
    put_package(context, "/repos/org/packages/baz", "org", "baz", ["3.0.0"], context.keys.signing)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme:org", "baz"}])
      assert versions("acme:org", "baz") == ["3.0.0"]

      assert requests(context, "/keys/intermediate") == [[]]
      assert requests(context, "/keys/signing") == [[]]
      assert requests(context, "/repos/org/keys/intermediate") == []
      assert requests(context, "/repos/org/packages/baz") == [["secret"]]

      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]
      assert length(requests(context, "/keys/intermediate")) == 1
    end)
  end

  test "a policy is verified with the key lists", context do
    policy = %{repository: "acme", name: "strict", visibility: :VISIBILITY_PUBLIC}
    signed = :mix_hex_registry.build_policy(policy, :none, [context.keys.signing])
    put_file(context, "/policies/strict", signed)

    forged =
      :mix_hex_registry.build_policy(Map.put(policy, :name, "forged"), :none, [generate_key()])

    put_file(context, "/policies/forged", forged)

    open(fn ->
      assert :ok = Registry.prefetch_policies([{"acme", "strict"}, {"acme", "forged"}])
      assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")

      assert_raise Mix.Error,
                   ~r"Failed to fetch policy acme/forged from registry: untrusted_signature",
                   fn -> Registry.policy("acme", "forged") end

      assert length(requests(context, "/keys/signing")) == 1
    end)
  end

  test "an unreachable repository falls back to the cached entry", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      Bypass.down(context.bypass)
      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      assert_received {:mix_shell, :error,
                       ["Failed to fetch record for acme/foo from registry (using cache instead)"]}

      Bypass.up(context.bypass)
    end)
  end

  test "HEX_UNSAFE_REGISTRY skips the key lists and the verification", context do
    put_package(context, "foo", ["1.0.0"], generate_key())
    Hex.State.put(:unsafe_registry, true)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]
      assert requests(context, "/keys/intermediate") == []
      assert requests(context, "/keys/signing") == []
    end)
  end
end
