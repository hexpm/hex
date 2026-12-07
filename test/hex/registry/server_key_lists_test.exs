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
      nil ->
        Plug.Conn.resp(conn, 404, "")

      {:unavailable_after, milliseconds} ->
        Process.sleep(milliseconds)
        Plug.Conn.resp(conn, 503, "")

      {:status, status} ->
        Plug.Conn.resp(conn, status, "")

      {etag, body} ->
        status = if Plug.Conn.get_req_header(conn, "if-none-match") == [etag], do: 304, else: 200
        Agent.update(requests, &[{{:status, conn.request_path}, status} | &1])
        freshness = Agent.get(files, & &1[{:freshness, status, conn.request_path}])

        conn
        |> put_freshness_header(freshness)
        |> respond(status, etag, body)
    end
  end

  defp put_freshness_header(conn, nil), do: conn

  defp put_freshness_header(conn, freshness),
    do: Plug.Conn.put_resp_header(conn, "x-hex-freshness", freshness)

  defp respond(conn, 304, _etag, _body), do: Plug.Conn.resp(conn, 304, "")

  defp respond(conn, 200, etag, body) do
    conn
    |> Plug.Conn.put_resp_header("etag", etag)
    |> Plug.Conn.resp(200, body)
  end

  # Runs the registry fetches one at a time, in the order they were started
  defp fetch_one_at_a_time() do
    %{max_jobs: max_jobs} = :sys.get_state(:hex_registry_fetcher)
    :sys.replace_state(:hex_registry_fetcher, &%{&1 | max_jobs: 1})
    on_exit(fn -> :sys.replace_state(:hex_registry_fetcher, &%{&1 | max_jobs: max_jobs}) end)
  end

  # The statuses of the responses for `path`, oldest first
  defp statuses(%{requests: requests}, path) do
    Agent.get(requests, fn list ->
      Enum.reverse(for {{:status, ^path}, status} <- list, do: status)
    end)
  end

  defp payload_hash(%{files: files}, path) do
    {_etag, body} = Agent.get(files, & &1[path])
    {:ok, signed} = :mix_hex_registry.gunzip(body, :infinity)
    %{payload: payload} = :mix_hex_registry.decode_signed(signed)
    :crypto.hash(:sha256, payload)
  end

  # Sends a freshness header with the responses for `path` that have one of
  # `statuses`. `opts` replaces the payload hash or the expiry time.
  defp put_freshness(context, path, key, statuses \\ [200, 304], opts \\ []) do
    hash = opts[:payload_hash] || payload_hash(context, path)
    expires_at = opts[:expires_at] || System.system_time(:second) + 3600
    header = :mix_hex_registry.build_freshness(hash, expires_at, [key])

    Agent.update(context.files, fn files ->
      Enum.reduce(statuses, files, &Map.put(&2, {:freshness, &1, path}, header))
    end)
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

  defp generate_key(curve \\ :secp256r1), do: :public_key.generate_key({:namedCurve, curve})

  defp root_pem(key) do
    der = :mix_hex_registry.public_key_der(key)
    :public_key.pem_encode([{:SubjectPublicKeyInfo, der, :not_encrypted}])
  end

  defp key(key, fields \\ %{}) do
    public_key = :mix_hex_registry.public_key_der(key)
    {:ok, algorithm} = :mix_hex_registry.public_key_algorithm(public_key)
    Map.merge(%{algorithm: algorithm, public_key: public_key, status: :KEY_ACTIVE}, fields)
  end

  # Serves both key lists at `version`. `opts` replaces the keys of a list or
  # the time the lists expire.
  defp put_key_lists(context, version, opts \\ []) do
    key_lists = build_key_lists(context, version, opts)
    put_file(context, "/keys/intermediate", key_lists.intermediate)
    put_file(context, "/keys/signing", key_lists.signing)
  end

  defp build_key_lists(%{keys: keys}, version, opts) do
    expires_at = opts[:expires_at] || System.system_time(:second) + @day

    intermediate = %{
      version: version,
      expires_at: expires_at,
      intermediate_keys: [key(keys.intermediate)],
      root_keys: opts[:root_keys] || [key(keys.root)]
    }

    intermediate =
      case opts[:min_signing_keys_version] do
        nil -> intermediate
        min_version -> Map.put(intermediate, :min_signing_keys_version, min_version)
      end

    signing = %{
      version: opts[:signing_version] || version,
      expires_at: expires_at,
      signing_keys: opts[:signing_keys] || [key(keys.signing)],
      freshness_keys: opts[:freshness_keys] || []
    }

    %{
      intermediate:
        :mix_hex_registry.build_intermediate_keys(
          intermediate,
          opts[:root_signers] || [keys.root]
        ),
      signing: :mix_hex_registry.build_signing_keys(signing, [keys.intermediate])
    }
  end

  # Stores key lists that expire at `expires_at` and were last updated more
  # than 24 hours ago
  defp store_key_lists(context, expires_at) do
    entry =
      context
      |> build_key_lists(1, expires_at: expires_at)
      |> Map.merge(%{updated_at: System.system_time(:second) - @day - 1, expires_at: expires_at})

    :sys.replace_state(Registry, fn %{ets: tid} = state ->
      :ets.insert(tid, {{:key_lists, {[root_pem(context.keys.root)], 1}}, entry})
      state
    end)
  end

  defp put_policy(context, name, signing_key) do
    policy = %{repository: "acme", name: name, visibility: :VISIBILITY_PUBLIC}
    signed = :mix_hex_registry.build_policy(policy, :none, [signing_key])
    put_file(context, "/policies/#{name}", signed)
  end

  defp revoke_signing_key(context, new_key) do
    put_key_lists(context, 2,
      signing_keys: [key(context.keys.signing, %{status: :KEY_REVOKED}), key(new_key)]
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

  test "a key list that a mirror doesn't serve names the mirror", context do
    url = "http://localhost:#{context.bypass.port}"
    put_repo("hexpm", %{Hex.Repo.get_repo("acme") | url: url})
    Hex.State.put(:mirror_url, url)
    put_package(context, "foo", ["1.0.0"])
    delete_file(context, "/keys/intermediate")

    open(fn ->
      assert_raise Mix.Error,
                   ~r"key_list_unavailable, a key list couldn't be fetched. The repository is fetched through the mirror that is configured for Hex, with HEX_MIRROR",
                   fn -> Registry.prefetch([{"hexpm", "foo"}]) end
    end)

    open(fn ->
      error =
        assert_raise Mix.Error, ~r"key_list_unavailable", fn ->
          Registry.prefetch([{"acme", "foo"}])
        end

      refute error.message =~ "mirror"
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

  test "a signing key list below the version the intermediate key list accepts fails",
       context do
    put_key_lists(context, 3, signing_version: 2, min_signing_keys_version: 3)
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert_raise Mix.Error,
                   ~r"key_list_rollback, .* or than the intermediate key list accepts",
                   fn ->
                     Registry.prefetch([{"acme", "foo"}])
                   end
    end)
  end

  test "a failed update with expired stored key lists fails", context do
    put_package(context, "foo", ["1.0.0"])
    expires_at = System.system_time(:second) - 10
    put_key_lists(context, 1, expires_at: expires_at)

    open(fn ->
      store_key_lists(context, expires_at)

      assert_raise Mix.Error,
                   ~r"key_list_expired, a key list expired at \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ and the local time is \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ",
                   fn -> Registry.prefetch([{"acme", "foo"}]) end

      assert requests(context, "/packages/foo") == []
    end)
  end

  test "stored key lists that expire while the update fails aren't used", context do
    put_package(context, "foo", ["1.0.0"])
    Agent.update(context.files, &Map.put(&1, "/keys/intermediate", {:unavailable_after, 1100}))

    open(fn ->
      store_key_lists(context, System.system_time(:second) + 1)

      assert_raise Mix.Error, ~r"key_list_unavailable", fn ->
        Registry.prefetch([{"acme", "foo"}])
      end

      refute_received {:mix_shell, :error, _}
    end)
  end

  test "new root keys drop the cached entries of the repository", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      root_keys = [root_pem(generate_key())]
      Hex.State.update!(:repos, &put_in(&1["acme"].root_keys, root_keys))
      Hex.State.put(:offline, true)
      reopen()

      assert_raise Mix.Error, ~r"package acme/foo is not cached locally", fn ->
        Registry.prefetch([{"acme", "foo"}])
      end

      keys = cached_keys()
      refute {:versions, "acme", "foo"} in keys
      refute {:registry_etag, "acme", "foo"} in keys
    end)
  end

  test "a higher lowest key list version drops the cached entries of the repository", context do
    put_package(context, "foo", ["1.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      Hex.State.update!(:repos, &put_in(&1["acme"][:min_key_list_version], 2))
      Bypass.down(context.bypass)
      reopen()

      Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == :error

      keys = cached_keys()
      refute {:versions, "acme", "foo"} in keys
      refute {:registry_etag, "acme", "foo"} in keys
      Bypass.up(context.bypass)
    end)
  end

  test "entries cached without root keys are dropped when the repository gets them", context do
    put_package(context, "foo", ["1.0.0"], generate_key())
    Hex.State.put(:unsafe_registry, true)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]

      Hex.State.put(:unsafe_registry, false)
      reopen()
      assert :ok = Registry.prefetch([{"acme", "foo"}])

      assert_raise Mix.Error, ~r"acme/foo from registry: untrusted_signature", fn ->
        Registry.versions("acme", "foo")
      end

      assert length(requests(context, "/packages/foo")) == 2
      refute {:versions, "acme", "foo"} in cached_keys()
    end)
  end

  test "a revocation is written to the cache before the command fails", context do
    put_package(context, "foo", ["1.0.0"])
    put_package(context, "bar", ["2.0.0"])

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}, {"acme", "bar"}])
      assert versions("acme", "bar") == ["2.0.0"]
      age_key_lists(@day + 1)
      reopen()

      revoke_signing_key(context, generate_key())
      put_package(context, "foo", ["1.0.0", "6.6.6"])

      assert :ok = Registry.prefetch([{"acme", "foo"}])

      assert_raise Mix.Error, ~r"untrusted_signature", fn ->
        Registry.versions("acme", "foo")
      end

      {:ok, tid} = Registry.read_cache(Path.join(File.cwd!(), "cache.bin"))
      written = Map.new(:ets.tab2list(tid))
      :ets.delete(tid)

      assert [stored] = for({{:key_lists, _}, stored} <- written, do: stored)
      {_etag, intermediate} = Agent.get(context.files, & &1["/keys/intermediate"])
      assert stored.intermediate == intermediate
      refute Map.has_key?(written, {:versions, "acme", "foo"})
      refute Map.has_key?(written, {:versions, "acme", "bar"})
      refute Map.has_key?(written, {:registry_etag, "acme", "bar"})
    end)
  end

  test "a policy that was read and is rejected after a revocation fails the command", context do
    put_package(context, "foo", ["1.0.0"])
    put_policy(context, "strict", context.keys.signing)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]
      reopen()

      assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
      assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")

      new_key = generate_key()
      revoke_signing_key(context, new_key)
      put_package(context, "bar", ["2.0.0"], new_key)
      assert :ok = Registry.prefetch([{"acme", "bar"}])

      message = ~r"Failed to fetch policy acme/strict from registry: untrusted_signature"
      assert_raise Mix.Error, message, fn -> Registry.versions("acme", "bar") end
      assert_raise Mix.Error, message, fn -> Registry.prefetch([{"acme", "baz"}]) end
      assert_raise Mix.Error, message, fn -> Registry.prefetch_policies([{"acme", "other"}]) end
    end)
  end

  test "a policy that was read and verifies after a revocation is replaced", context do
    put_package(context, "foo", ["1.0.0"])
    put_policy(context, "strict", context.keys.signing)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["1.0.0"]
      reopen()

      assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
      assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")

      new_key = generate_key()
      revoke_signing_key(context, new_key)
      put_policy(context, "strict", new_key)
      put_package(context, "bar", ["2.0.0"], new_key)

      assert :ok = Registry.prefetch([{"acme", "bar"}])
      assert versions("acme", "bar") == ["2.0.0"]
      assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")
      assert length(requests(context, "/policies/strict")) == 2
    end)
  end

  for days <- [61, 401] do
    test "key lists that expire #{days} days ahead fail with both times", context do
      put_package(context, "foo", ["1.0.0"])
      put_key_lists(context, 1, expires_at: System.system_time(:second) + unquote(days) * @day)

      open(fn ->
        assert_raise Mix.Error,
                     ~r"key_list_expiry_too_far, a key list expires at \d{4}-.*Z, more than 60 days \(the signing key list\) or 400 days \(the intermediate key list\) after the local time, which is \d{4}-.*Z",
                     fn -> Registry.prefetch([{"acme", "foo"}]) end
      end)
    end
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
      refute {:registry_hash, "acme", "bar"} in keys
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

  test "a package and a policy that aren't gzip data are failed fetches", context do
    public_key =
      :public_key.pem_encode([
        :public_key.pem_entry_encode(
          :RSAPublicKey,
          rsa_public_key(:public_key.generate_key({:rsa, 2048, 65537}))
        )
      ])

    Hex.State.update!(
      :repos,
      &put_in(&1["acme"], %{&1["acme"] | root_keys: nil, public_key: public_key})
    )

    put_file(context, "/packages/foo", "not gzip")
    put_file(context, "/policies/strict", "not gzip")

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == :error
      assert_received {:mix_shell, :error, ["Failed to fetch record for acme/foo from registry"]}

      assert :ok = Registry.prefetch_policies([{"acme", "strict"}])

      assert Registry.policy("acme", "strict") == :error
      assert_received {:mix_shell, :error, ["Failed to fetch policy acme/strict from registry"]}
    end)
  end

  test "a package that isn't gzip data is rejected with the root keys", context do
    put_file(context, "/packages/foo", "not gzip")

    open(fn ->
      assert_raise Mix.Error,
                   ~r"Failed to fetch record for acme/foo from registry: untrusted_signature",
                   fn -> Registry.prefetch([{"acme", "foo"}]) && versions("acme", "foo") end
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

  test "entries cached with HEX_NO_VERIFY_REPO_ORIGIN are dropped when the check is on again",
       context do
    put_package(context, "/packages/foo", "acme", "evil", ["6.6.6"], context.keys.signing)
    Hex.State.put(:no_verify_repo_origin, true)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == ["6.6.6"]

      Hex.State.put(:no_verify_repo_origin, false)
      reopen()
      Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == :error
      assert statuses(context, "/packages/foo") == [200, 200]
    end)
  end

  test "entries cached with HEX_UNSAFE_REGISTRY are dropped when a public key verifies again",
       context do
    public_key =
      :public_key.pem_encode([
        :public_key.pem_entry_encode(
          :RSAPublicKey,
          rsa_public_key(:public_key.generate_key({:rsa, 2048, 65537}))
        )
      ])

    Hex.State.update!(
      :repos,
      &put_in(&1["acme"], %{&1["acme"] | root_keys: nil, public_key: public_key})
    )

    package = %{repository: "acme", name: "foo", releases: []}
    other_key = :public_key.generate_key({:rsa, 2048, 65537})
    put_file(context, "/packages/foo", :mix_hex_registry.build_package(package, other_key))
    Hex.State.put(:unsafe_registry, true)

    open(fn ->
      assert :ok = Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == []

      Hex.State.put(:unsafe_registry, false)
      reopen()
      Registry.prefetch([{"acme", "foo"}])
      assert versions("acme", "foo") == :error
      assert statuses(context, "/packages/foo") == [200, 200]
    end)
  end

  defp rsa_public_key({:RSAPrivateKey, _, modulus, exponent, _, _, _, _, _, _, _}),
    do: {:RSAPublicKey, modulus, exponent}

  describe "root threshold" do
    setup do
      other_root = generate_key()

      Hex.State.update!(:repos, fn repos ->
        update_in(repos["acme"], fn repo ->
          root_keys = repo.root_keys ++ [root_pem(other_root)]
          Map.merge(repo, %{root_keys: root_keys, root_threshold: 2})
        end)
      end)

      {:ok, other_root: other_root}
    end

    # Serves key lists that list both root keys and that `signers` signed
    defp put_key_lists_signed_by(context, signers) do
      put_key_lists(context, 1,
        root_keys: [key(context.keys.root), key(context.other_root)],
        root_signers: signers
      )
    end

    test "an intermediate key list signed by one of two required root keys is rejected",
         context do
      put_key_lists_signed_by(context, [context.keys.root])
      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert_raise Mix.Error,
                     ~r"Failed to update the registry key lists of repository acme: untrusted_key_list",
                     fn -> Registry.prefetch([{"acme", "foo"}]) end

        assert requests(context, "/packages/foo") == []
      end)
    end

    test "an intermediate key list signed by both required root keys verifies a package",
         context do
      put_key_lists_signed_by(context, [context.keys.root, context.other_root])
      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        refute_received {:mix_shell, :error, _}
      end)
    end

    test "a changed threshold drops the cached entries of the repository", context do
      put_key_lists_signed_by(context, [context.keys.root, context.other_root])
      put_package(context, "foo", ["1.0.0"])
      Hex.State.update!(:repos, &put_in(&1["acme"].root_threshold, 1))

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        Hex.State.update!(:repos, &put_in(&1["acme"].root_threshold, 2))
        Hex.State.put(:offline, true)
        reopen()

        assert_raise Mix.Error, ~r"package acme/foo is not cached locally", fn ->
          Registry.prefetch([{"acme", "foo"}])
        end

        refute {:versions, "acme", "foo"} in cached_keys()
      end)
    end

    test "an organization repository uses the threshold of its repository", context do
      put_key_lists_signed_by(context, [context.keys.root])

      put_package(
        context,
        "/repos/org/packages/baz",
        "org",
        "baz",
        ["3.0.0"],
        context.keys.signing
      )

      open(fn ->
        assert_raise Mix.Error, ~r"repository acme: untrusted_key_list", fn ->
          Registry.prefetch([{"acme:org", "baz"}])
        end

        put_key_lists_signed_by(context, [context.keys.root, context.other_root])
        reopen()
        assert :ok = Registry.prefetch([{"acme:org", "baz"}])
        assert versions("acme:org", "baz") == ["3.0.0"]
      end)
    end

    test "key lists stored for a lower threshold aren't used for a higher one", context do
      put_key_lists_signed_by(context, [context.keys.root])
      put_package(context, "foo", ["1.0.0"])
      acme = Hex.State.fetch!(:repos)["acme"]
      put_repo("lenient", %{acme | root_threshold: 1})

      open(fn ->
        put_package(context, "/packages/foo", "lenient", "foo", ["1.0.0"], context.keys.signing)
        assert :ok = Registry.prefetch([{"lenient", "foo"}])
        assert versions("lenient", "foo") == ["1.0.0"]

        assert_raise Mix.Error,
                     ~r"Failed to update the registry key lists of repository acme: untrusted_key_list",
                     fn -> Registry.prefetch([{"acme", "foo"}]) end

        assert [{_root_keys, 1}] = for({:key_lists, trust} <- cached_keys(), do: trust)
        assert length(requests(context, "/keys/intermediate")) == 2
      end)
    end
  end

  describe "P-384 root keys" do
    setup context do
      roots = [generate_key(:secp384r1), generate_key(:secp384r1)]

      Hex.State.update!(:repos, fn repos ->
        update_in(repos["acme"], fn repo ->
          Map.merge(repo, %{root_keys: Enum.map(roots, &root_pem/1), root_threshold: 2})
        end)
      end)

      assert [%{algorithm: :KEY_ALGORITHM_ECDSA_P384_SHA384}, _] = Enum.map(roots, &key/1)
      assert %{algorithm: :KEY_ALGORITHM_ECDSA_P256_SHA256} = key(context.keys.intermediate)
      {:ok, roots: roots}
    end

    test "key lists signed by both root keys update and verify a package", context do
      put_key_lists(context, 1,
        root_keys: Enum.map(context.roots, &key/1),
        root_signers: context.roots
      )

      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert [{[_, _], 2}] = for({:key_lists, trust} <- cached_keys(), do: trust)

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert length(requests(context, "/keys/intermediate")) == 1
        refute_received {:mix_shell, :error, _}
      end)
    end

    test "key lists signed by one of the two root keys are rejected", context do
      put_key_lists(context, 1,
        root_keys: Enum.map(context.roots, &key/1),
        root_signers: [hd(context.roots)]
      )

      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert_raise Mix.Error, ~r"repository acme: untrusted_key_list", fn ->
          Registry.prefetch([{"acme", "foo"}])
        end
      end)
    end
  end

  describe "freshness" do
    setup context do
      freshness_key = generate_key()
      put_key_lists(context, 1, freshness_keys: [key(freshness_key)])
      {:ok, freshness_key: freshness_key}
    end

    defp cached(key) do
      %{ets: tid} = :sys.get_state(Registry)
      Map.get(Map.new(:ets.tab2list(tid)), key)
    end

    test "a fresh 200 stores the payload hash and a fresh 304 keeps the entry", context do
      put_package(context, "foo", ["1.0.0"])
      put_freshness(context, "/packages/foo", context.freshness_key)
      hash = Base.encode16(payload_hash(context, "/packages/foo"), case: :lower)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert cached({:registry_hash, "acme", "foo"}) == hash

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert statuses(context, "/packages/foo") == [200, 304]
        assert cached({:registry_hash, "acme", "foo"}) == hash
        refute_received {:mix_shell, :error, _}
      end)
    end

    test "a fresh 200 stores the payload hash of a policy and a fresh 304 keeps it", context do
      put_policy(context, "strict", context.keys.signing)
      put_freshness(context, "/policies/strict", context.freshness_key)
      hash = Base.encode16(payload_hash(context, "/policies/strict"), case: :lower)

      open(fn ->
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")
        assert cached({:policy_hash, "acme", "strict"}) == hash

        reopen()
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")
        assert statuses(context, "/policies/strict") == [200, 304]
      end)
    end

    test "a rejected file of a mirrored repository names the mirror", context do
      url = "http://localhost:#{context.bypass.port}"
      put_repo("hexpm", %{Hex.Repo.get_repo("acme") | url: url})
      put_repo("hexpm:org", %{Hex.Repo.get_repo("acme") | url: url})
      Hex.State.put(:mirror_url, url)
      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert :ok = Registry.prefetch([{"hexpm", "foo"}, {"acme", "foo"}, {"hexpm:org", "foo"}])

        error =
          assert_raise Mix.Error, ~r"foo from registry: untrusted_freshness", fn ->
            Registry.versions("hexpm", "foo")
          end

        assert error.message =~ "Remove the mirror to fetch from the repository."
        refute error.message =~ "HEX_UNSAFE_REGISTRY"

        error =
          assert_raise Mix.Error, ~r"acme/foo from registry: untrusted_freshness", fn ->
            Registry.versions("acme", "foo")
          end

        refute error.message =~ "mirror"

        error =
          assert_raise Mix.Error, ~r"foo from registry: untrusted_freshness", fn ->
            Registry.versions("hexpm:org", "foo")
          end

        refute error.message =~ "mirror"
      end)
    end

    test "a 200 without the header is rejected", context do
      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])

        assert_raise Mix.Error,
                     ~r"Failed to fetch record for acme/foo from registry: untrusted_freshness",
                     fn -> Registry.versions("acme", "foo") end

        assert statuses(context, "/packages/foo") == [200]
        refute {:versions, "acme", "foo"} in cached_keys()
      end)
    end

    test "a 200 without the header passes when the list has no freshness keys", context do
      put_key_lists(context, 1)
      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert statuses(context, "/packages/foo") == [200, 304]
      end)
    end

    test "a 304 with a header for another payload fetches the file again in full", context do
      put_package(context, "foo", ["1.0.0"])
      put_freshness(context, "/packages/foo", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        other = :crypto.hash(:sha256, "other")
        put_freshness(context, "/packages/foo", context.freshness_key, [304], payload_hash: other)

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        # One key list update, then the fetch again, then the fetch without an ETag
        assert statuses(context, "/packages/foo") == [200, 304, 304, 200]
        assert length(requests(context, "/keys/signing")) == 2
        refute_received {:mix_shell, :error, _}
      end)
    end

    test "a 304 and a 200 with a header for another payload fail and keep the cached entry",
         context do
      put_package(context, "foo", ["1.0.0"])
      put_policy(context, "strict", context.keys.signing)
      put_freshness(context, "/packages/foo", context.freshness_key)
      put_freshness(context, "/policies/strict", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert {:ok, _policy} = Registry.policy("acme", "strict")
        hash = cached({:registry_hash, "acme", "foo"})
        policy_hash = cached({:policy_hash, "acme", "strict"})

        other = :crypto.hash(:sha256, "other")

        for path <- ["/packages/foo", "/policies/strict"] do
          put_freshness(context, path, context.freshness_key, [200, 304], payload_hash: other)
        end

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])

        assert_raise Mix.Error, ~r"acme/foo from registry: untrusted_freshness", fn ->
          Registry.versions("acme", "foo")
        end

        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])

        assert_raise Mix.Error, ~r"policy acme/strict from registry: untrusted_freshness", fn ->
          Registry.policy("acme", "strict")
        end

        # The key lists are updated once, after the first response for foo
        assert statuses(context, "/packages/foo") == [200, 304, 304, 200]
        assert statuses(context, "/policies/strict") == [200, 304, 200]

        # The entries are still cached for a later command
        Hex.State.put(:offline, true)
        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")
        assert cached({:registry_hash, "acme", "foo"}) == hash
        assert cached({:policy_hash, "acme", "strict"}) == policy_hash
      end)
    end

    test "a 304 checked with key lists that were replaced meanwhile is fetched again", context do
      put_package(context, "foo", ["1.0.0"])
      put_package(context, "bar", ["2.0.0"])
      put_freshness(context, "/packages/foo", context.freshness_key)
      put_freshness(context, "/packages/bar", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}, {"acme", "bar"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert versions("acme", "bar") == ["2.0.0"]

        # The repository replaces its freshness key. Both requests are sent
        # with the stored key lists. The response for foo has a header of the
        # new key and starts the key list update. The response for bar, a 304
        # with a header of the old key, arrives after it.
        new_key = generate_key()
        put_key_lists(context, 2, freshness_keys: [key(new_key)])
        put_package(context, "foo", ["1.0.0", "1.1.0"])
        put_freshness(context, "/packages/foo", new_key)

        reopen()
        fetch_one_at_a_time()
        assert :ok = Registry.prefetch([{"acme", "foo"}, {"acme", "bar"}])
        assert versions("acme", "foo") == ["1.0.0", "1.1.0"]

        assert_raise Mix.Error, ~r"acme/bar from registry: untrusted_freshness", fn ->
          Registry.versions("acme", "bar")
        end

        assert statuses(context, "/packages/bar") == [200, 304, 304, 200]
        assert length(requests(context, "/keys/signing")) == 2
      end)
    end

    test "a header signed by a new freshness key runs one key list update", context do
      put_package(context, "foo", ["1.0.0"])
      put_freshness(context, "/packages/foo", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        new_key = generate_key()
        put_key_lists(context, 2, freshness_keys: [key(context.freshness_key), key(new_key)])
        put_package(context, "foo", ["1.0.0", "1.1.0"])
        put_freshness(context, "/packages/foo", new_key)
        put_package(context, "bar", ["2.0.0"])
        put_freshness(context, "/packages/bar", new_key)

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}, {"acme", "bar"}])
        assert versions("acme", "foo") == ["1.0.0", "1.1.0"]
        assert versions("acme", "bar") == ["2.0.0"]

        assert statuses(context, "/packages/foo") == [200, 200, 200]
        assert length(requests(context, "/keys/signing")) == 2
        refute_received {:mix_shell, :error, _}
      end)
    end

    test "an expired header is rejected with the expiry time and the local time", context do
      put_package(context, "foo", ["1.0.0"])
      expires_at = System.system_time(:second) - 10

      put_freshness(context, "/packages/foo", context.freshness_key, [200],
        expires_at: expires_at
      )

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])

        assert_raise Mix.Error,
                     ~r"Failed to fetch record for acme/foo from registry: freshness_expired, the freshness header of the response expired at \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ and the local time is \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ",
                     fn -> Registry.versions("acme", "foo") end

        assert statuses(context, "/packages/foo") == [200]
        refute {:versions, "acme", "foo"} in cached_keys()
      end)
    end

    test "an expired header on a 304 is rejected and the cached entry isn't used", context do
      put_package(context, "foo", ["1.0.0"])
      put_freshness(context, "/packages/foo", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        expires_at = System.system_time(:second) - 10

        put_freshness(context, "/packages/foo", context.freshness_key, [304],
          expires_at: expires_at
        )

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])

        assert_raise Mix.Error, ~r"acme/foo from registry: freshness_expired", fn ->
          Registry.versions("acme", "foo")
        end

        assert statuses(context, "/packages/foo") == [200, 304]
      end)
    end

    test "an entry cached without a payload hash is fetched without an ETag", context do
      put_package(context, "foo", ["1.0.0"])
      put_policy(context, "strict", context.keys.signing)
      put_freshness(context, "/packages/foo", context.freshness_key)
      put_freshness(context, "/policies/strict", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert {:ok, _policy} = Registry.policy("acme", "strict")

        :sys.replace_state(Registry, fn %{ets: tid} = state ->
          :ets.delete(tid, {:registry_hash, "acme", "foo"})
          :ets.delete(tid, {:policy_hash, "acme", "strict"})
          %{state | dirty: true}
        end)

        reopen()
        assert cached({:registry_etag, "acme", "foo"})
        refute cached({:registry_hash, "acme", "foo"})

        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert {:ok, _policy} = Registry.policy("acme", "strict")

        assert statuses(context, "/packages/foo") == [200, 200]
        assert statuses(context, "/policies/strict") == [200, 200]
        assert cached({:registry_hash, "acme", "foo"})
        assert cached({:policy_hash, "acme", "strict"})
      end)
    end

    defp expire_cached(key) do
      :sys.replace_state(Registry, fn %{ets: tid} = state ->
        :ets.insert(tid, {key, System.system_time(:second) - 10})
        %{state | dirty: true}
      end)
    end

    defp unavailable(context, path),
      do: Agent.update(context.files, &Map.put(&1, path, {:unavailable_after, 0}))

    test "a 2xx response that isn't a 200 is a failed fetch", context do
      put_package(context, "foo", ["1.0.0"])
      put_freshness(context, "/packages/foo", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        expire_cached({:registry_fresh_until, "acme", "foo"})
        reopen()
        Agent.update(context.files, &Map.put(&1, "/packages/foo", {:status, 203}))
        assert :ok = Registry.prefetch([{"acme", "foo"}])

        assert_raise Mix.Error, ~r"cache_expired, the response has status 203", fn ->
          Registry.versions("acme", "foo")
        end
      end)
    end

    test "a failed fetch uses the cached entry until its freshness header expires", context do
      put_package(context, "foo", ["1.0.0"])
      expires_at = System.system_time(:second) + 3600

      put_freshness(context, "/packages/foo", context.freshness_key, [200],
        expires_at: expires_at
      )

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        assert cached({:registry_fresh_until, "acme", "foo"}) == expires_at

        # A 304 with a later header replaces the stored time
        put_freshness(context, "/packages/foo", context.freshness_key, [304],
          expires_at: expires_at + 60
        )

        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        reopen()
        assert cached({:registry_fresh_until, "acme", "foo"}) == expires_at + 60
        unavailable(context, "/packages/foo")
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]

        assert_received {:mix_shell, :error,
                         [
                           "Failed to fetch record for acme/foo from registry (using cache instead)"
                         ]}

        expire_cached({:registry_fresh_until, "acme", "foo"})
        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])

        assert_raise Mix.Error,
                     ~r"Failed to fetch record for acme/foo from registry: cache_expired, the response has status 503 and the cached entry isn't used in its place. The repository stated that the entry was current until \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ and the local time is \d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ. Set HEX_OFFLINE=1 to use the cache",
                     fn -> Registry.versions("acme", "foo") end

        # The entry stays in the cache for offline mode
        Hex.State.put(:offline, true)
        reopen()
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
      end)
    end

    test "a failed fetch of a policy isn't answered from an expired cached policy", context do
      put_policy(context, "strict", context.keys.signing)
      put_freshness(context, "/policies/strict", context.freshness_key)

      open(fn ->
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")
        assert cached({:policy_fresh_until, "acme", "strict"})

        reopen()
        unavailable(context, "/policies/strict")
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])
        assert {:ok, %{name: "strict"}} = Registry.policy("acme", "strict")

        expire_cached({:policy_fresh_until, "acme", "strict"})
        reopen()
        assert :ok = Registry.prefetch_policies([{"acme", "strict"}])

        assert_raise Mix.Error,
                     ~r"Failed to fetch policy acme/strict from registry: cache_expired, the response has status 503 and the cached entry isn't used in its place",
                     fn -> Registry.policy("acme", "strict") end
      end)
    end

    test "a failed fetch uses an entry of a repository without freshness keys", context do
      put_key_lists(context, 1)
      put_package(context, "foo", ["1.0.0"])

      open(fn ->
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
        refute cached({:registry_fresh_until, "acme", "foo"})

        reopen()
        unavailable(context, "/packages/foo")
        assert :ok = Registry.prefetch([{"acme", "foo"}])
        assert versions("acme", "foo") == ["1.0.0"]
      end)
    end
  end
end
