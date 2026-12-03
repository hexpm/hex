defmodule Mix.Tasks.Hex.Repo do
  use Mix.Task

  @shortdoc "Manages Hex repositories"

  @moduledoc """
  Manages the list of available Hex repositories.

  The repository is where packages and the registry of packages is stored.
  You can fetch packages from multiple different repositories and packages
  can depend on packages from other repositories. To use a package from another
  repository than the global default `hexpm` add `repo: "my_repo"` to the
  dependency declaration in `mix.exs`:

      {:plug, "~> 1.0", repo: "my_repo"}

  By default all dependencies of plug will also be fetched from `my_repo`
  unless plug has declared otherwise in its dependency definition.

  To use packages from `my_repo` you need to add it to your configuration
  first. You do that by calling `mix hex.repo add my_repo https://myrepo.example.com`.

  The default repo is called `hexpm` and points to https://repo.hex.pm. This
  can be overridden by using `mix hex.repo set ...`.

  A repository configured from an organization will have `hexpm:` prefixed to
  its name. To depend on packages from an organization add `repo: "hexpm:my_organization"`
  to the dependency declaration or simply `organization: "my_organization"`.

  To configure organizations, see the `hex.organization` task.

  ## Add a repo

      $ mix hex.repo add NAME URL

  ### Command line options

    * `--public-key PATH` - Path to public key used to verify the registry (optional).

    * `--root-key PATH` - Path to a root public key of the repository, an ECDSA P-256 or
      P-384 public key in the PEM format. The registry is then
      verified with the repository's key lists, which the root keys sign, instead of with
      a single public key. Can be given more than once. Can't be combined with `--public-key`
      or `--fetch-public-key`. An organization repository (`NAME:ORGANIZATION`) uses the root
      keys of the repository `NAME` (optional).

    * `--root-threshold N` - How many of the repository's root keys have to sign its
      intermediate key list, from 1 to the number of root keys. Defaults to 1 (optional).

    * `--auth-key KEY` - Key used to authenticate HTTP requests to repository (optional).
      Hex.pm organization repositories (`hexpm:ORGANIZATION`) don't use it, authenticate
      to them with `mix hex.organization auth ORGANIZATION --key KEY` instead. The `hexpm`
      repository at `https://repo.hex.pm` doesn't accept it while you are authenticated
      with `mix hex.user auth`.

    * `--fetch-public-key FINGERPRINT` - Download public key from the repository and verify against the fingerprint (optional).

    * `--oauth-exchange` - Enable OAuth token exchange for API keys. Exchange the API key for a short-lived OAuth token
      instead of using the API key directly. Defaults to enabled for hexpm, disabled for other repositories.
      In the future, this will default to enabled for all repositories (optional).

    * `--no-oauth-exchange` - Disable OAuth token exchange for API keys. Use the API key directly instead of exchanging
      it for a short-lived OAuth token. Currently a no-op, but will disable OAuth token exchange  in the future (optional).

    * `--oauth-exchange-url URL` - Custom URL for OAuth token exchange. By default, the API URL is used (optional).

  ## Set config for repo

      $ mix hex.repo set NAME --url URL
      $ mix hex.repo set NAME --public-key PATH
      $ mix hex.repo set NAME --root-key PATH
      $ mix hex.repo set NAME --root-threshold N
      $ mix hex.repo set NAME --auth-key KEY
      $ mix hex.repo set NAME --oauth-exchange
      $ mix hex.repo set NAME --no-oauth-exchange
      $ mix hex.repo set NAME --oauth-exchange-url URL

  ## Remove repo

      $ mix hex.repo remove NAME

  ## Show repo config

      $ mix hex.repo show NAME
      $ mix hex.repo show NAME --url

  ## List all repos

      $ mix hex.repo list
  """
  @behaviour Hex.Mix.TaskDescription

  @add_switches [
    public_key: :string,
    root_key: :keep,
    root_threshold: :string,
    auth_key: :string,
    fetch_public_key: :string,
    oauth_exchange: :boolean,
    oauth_exchange_url: :string
  ]
  @set_switches [
    url: :string,
    public_key: :string,
    root_key: :keep,
    root_threshold: :string,
    auth_key: :string,
    oauth_exchange: :boolean,
    oauth_exchange_url: :string
  ]
  @show_switches [
    url: :boolean,
    public_key: :boolean,
    root_key: :boolean,
    root_threshold: :boolean,
    auth_key: :boolean,
    oauth_exchange: :boolean,
    oauth_exchange_url: :boolean
  ]

  @impl true
  def run(all_args) do
    Hex.start()
    {_opts, args} = OptionParser.parse!(all_args, switches: [])

    case args do
      ["add", name, url] ->
        {opts, _args} = OptionParser.parse!(all_args, strict: @add_switches)
        add(name, url, opts)

      ["set", name] ->
        {opts, _args} = OptionParser.parse!(all_args, strict: @set_switches)
        set(name, opts)

      ["remove", name] ->
        remove(name)

      ["show", name] ->
        {opts, _args} = OptionParser.parse!(all_args, strict: @show_switches)
        show(name, opts)

      ["list"] ->
        list()

      _ ->
        invalid_args()
    end
  end

  defp invalid_args() do
    Mix.raise("""
    Invalid arguments, expected one of:

    mix hex.repo add NAME URL
    mix hex.repo set NAME
    mix hex.repo remove NAME
    mix hex.repo show NAME
    mix hex.repo list
    """)
  end

  @impl true
  def tasks() do
    [
      {"add NAME URL", "Add a repo"},
      {"set NAME", "Set config for repo"},
      {"remove NAME", "Remove repo"},
      {"show NAME", "Show repo config"},
      {"list", "List all repos"}
    ]
  end

  defp add(name, url, opts) do
    check_auth_key(name, url, opts)
    {root_keys, opts} = read_root_keys(name, opts, [:public_key, :fetch_public_key])

    {root_threshold, opts} =
      read_root_threshold(name, opts, root_keys, nil, [:public_key, :fetch_public_key])

    # Default oauth_exchange to true for hexpm/repo.hex.pm, false for others
    default_oauth_exchange = name == "hexpm"
    oauth_exchange = Keyword.get(opts, :oauth_exchange, default_oauth_exchange)

    public_key =
      read_public_key(opts[:public_key]) ||
        fetch_public_key(
          opts[:fetch_public_key],
          name,
          url,
          opts[:auth_key],
          oauth_exchange
        )

    repo =
      %{
        url: url,
        public_key: nil,
        root_keys: nil,
        fetch_public_key: nil,
        auth_key: nil,
        oauth_exchange: oauth_exchange,
        oauth_exchange_url: nil,
        trusted: true
      }
      |> Map.merge(Map.new(opts))
      |> Map.put(:public_key, public_key)
      |> Map.put(:root_keys, root_keys)
      |> Map.put(:root_threshold, root_threshold)

    Hex.State.fetch!(:repos)
    |> Map.put(name, repo)
    |> Hex.Config.update_repos()
  end

  defp set(name, opts) do
    check_auth_key(name, opts[:url] || get_in(Hex.State.fetch!(:repos), [name, :url]), opts)
    {root_keys, opts} = read_root_keys(name, opts, [:public_key])
    repo = Map.fetch!(Hex.State.fetch!(:repos), name)

    # Keys of its own replace the Hex.pm root keys and what comes with them
    repo =
      if root_keys || opts[:public_key], do: Hex.Repo.without_hexpm_keys(repo), else: repo

    # The root keys the repository has after the command
    new_root_keys =
      cond do
        root_keys -> root_keys
        opts[:public_key] -> nil
        true -> repo[:root_keys]
      end

    {root_threshold, opts} =
      read_root_threshold(name, opts, new_root_keys, repo[:root_threshold], [:public_key])

    opts =
      cond do
        root_keys ->
          Keyword.merge(opts, root_keys: root_keys, public_key: nil)

        public_key = opts[:public_key] ->
          Keyword.merge(opts, public_key: read_public_key(public_key), root_keys: nil)

        true ->
          opts
      end

    opts = Keyword.put(opts, :root_threshold, root_threshold)

    Hex.State.fetch!(:repos)
    |> Map.put(name, Map.merge(repo, Map.new(opts)))
    |> Hex.Config.update_repos()
  end

  defp check_auth_key("hexpm:" <> organization, _url, opts) do
    if opts[:auth_key] do
      Mix.raise(
        "Hex doesn't use keys for Hex.pm organization repositories. Authenticate " <>
          "with `mix hex.organization auth #{organization} --key KEY` instead"
      )
    end
  end

  defp check_auth_key("hexpm", url, opts) do
    if opts[:auth_key] && Hex.Repo.default_hexpm_url?(url) && Hex.OAuth.has_tokens?() do
      Mix.raise(
        "You are authenticated as a user, and your user session authenticates the " <>
          "hexpm repository. To use a key instead, run `mix hex.user deauth` first"
      )
    end
  end

  defp check_auth_key(_name, _url, _opts), do: :ok

  defp remove(name) do
    Hex.State.fetch!(:repos)
    |> Map.delete(name)
    |> Hex.Config.update_repos()
  end

  defp list() do
    header = ["Name", "URL", "Public key", "Root keys", "Auth key"]

    values =
      Enum.map(Hex.State.fetch!(:repos), fn {name, config} ->
        [
          name,
          config[:url],
          show_public_key(config[:public_key]),
          show_root_keys(config),
          config[:auth_key]
        ]
      end)

    Mix.Tasks.Hex.print_table(header, values)
  end

  defp read_public_key(nil) do
    nil
  end

  defp read_public_key(path) do
    key =
      path
      |> Path.expand()
      |> File.read!()

    decode_public_key(key)
    key
  end

  defp decode_public_key(key) do
    [pem_entry] = :public_key.pem_decode(key)
    :public_key.pem_entry_decode(pem_entry)
  rescue
    _ ->
      Mix.raise("""
      Could not decode public key. The public key contents are shown below.

      #{key}

      Public keys must be valid and be in the PEM format.
      """)
  end

  # A repository has either root keys or a single public key
  defp read_root_keys(name, opts, exclusive) do
    {paths, opts} = Keyword.pop_values(opts, :root_key)

    cond do
      paths == [] ->
        {nil, opts}

      match?([_repo, _organization], String.split(name, ":", parts: 2)) ->
        [repo, _organization] = String.split(name, ":", parts: 2)

        Mix.raise(
          "Hex verifies an organization repository with the root keys of its repository. " <>
            "Set them with `mix hex.repo set #{repo} --root-key PATH` instead"
        )

      option = Enum.find(exclusive, &opts[&1]) ->
        option = String.replace(Atom.to_string(option), "_", "-")
        Mix.raise("--root-key can't be combined with --#{option}")

      true ->
        {unique_root_keys(Enum.map(paths, &read_root_key/1)), opts}
    end
  end

  # Two PEM files can hold the same key and differ in whitespace
  defp unique_root_keys(root_keys), do: Enum.uniq_by(root_keys, &root_key_der/1)

  defp root_key_der(key) do
    case :public_key.pem_decode(key) do
      [{:SubjectPublicKeyInfo, der, :not_encrypted}] -> der
      _other -> key
    end
  end

  # Returns how many root keys have to sign: the given threshold, or the one
  # the repository has. It has to be from 1 to the number of root keys the
  # repository has after the command.
  defp read_root_threshold(name, opts, root_keys, current, exclusive) do
    {given, opts} = Keyword.pop(opts, :root_threshold)
    count = length(unique_root_keys(root_keys || []))
    exclusive = given && Enum.find(exclusive, &opts[&1])

    cond do
      given != nil and match?([_repo, _organization], String.split(name, ":", parts: 2)) ->
        [repo, _organization] = String.split(name, ":", parts: 2)

        Mix.raise(
          "Hex verifies an organization repository with the root keys of its repository. " <>
            "Set their threshold with `mix hex.repo set #{repo} --root-threshold N` instead"
        )

      exclusive != nil ->
        option = String.replace(Atom.to_string(exclusive), "_", "-")
        Mix.raise("--root-threshold can't be combined with --#{option}")

      given != nil and root_keys == nil ->
        Mix.raise(
          "--root-threshold needs a repository with root keys. Give them with --root-key PATH"
        )

      root_keys == nil ->
        {nil, opts}

      given != nil ->
        {parse_root_threshold(given, count), opts}

      current != nil and current > count ->
        Mix.raise(
          "The repository requires #{current} root keys to sign and would have " <>
            "#{count}. Give the new threshold with --root-threshold N"
        )

      true ->
        {current, opts}
    end
  end

  defp parse_root_threshold(given, max) do
    case Integer.parse(given) do
      {threshold, ""} when threshold >= 1 and threshold <= max ->
        threshold

      _other ->
        Mix.raise(
          "--root-threshold has to be an integer from 1 to #{max}, the number of root keys " <>
            "of the repository, got: #{given}"
        )
    end
  end

  defp read_root_key(path) do
    key =
      path
      |> Path.expand()
      |> File.read!()

    if root_key?(key) do
      key
    else
      decode_public_key(key)

      Mix.raise("Root key #{path} isn't an ECDSA P-256, ECDSA P-384 or ML-DSA-65 public key")
    end
  end

  # hex_core decides which keys can be root keys
  defp root_key?(key) do
    case :public_key.pem_decode(key) do
      [{:SubjectPublicKeyInfo, der, :not_encrypted}] ->
        :mix_hex_registry.public_key_algorithm(der) != :error

      _other ->
        false
    end
  end

  # "2 of 3" root keys have to sign, followed by their fingerprints
  defp show_root_keys(%{root_keys: [_ | _] = root_keys} = repo) do
    root_keys = unique_root_keys(root_keys)
    fingerprints = Enum.map_join(root_keys, ", ", &show_public_key/1)
    "#{Hex.Repo.root_threshold(repo)} of #{length(root_keys)}: #{fingerprints}"
  end

  defp show_root_keys(_repo), do: nil

  defp show_public_key(nil), do: nil

  defp show_public_key(public_key) do
    case ml_dsa_public_key(public_key) do
      nil ->
        Hex.Stdlib.ensure_application!(:ssh)

        public_key
        |> :mix_hex_repo.fingerprint()
        |> List.to_string()

      der ->
        "SHA256:" <> Base.encode64(:crypto.hash(:sha256, der), padding: false)
    end
  end

  # An ML-DSA key has no SSH encoding to take the fingerprint of, so its
  # fingerprint is the hash of its DER encoding
  defp ml_dsa_public_key(public_key) do
    with [{:SubjectPublicKeyInfo, der, :not_encrypted}] <- :public_key.pem_decode(public_key),
         {:ok, :KEY_ALGORITHM_ML_DSA_65} <- :mix_hex_registry.public_key_algorithm(der) do
      der
    else
      _other -> nil
    end
  end

  defp fetch_public_key(nil, _, _, _, _), do: nil

  defp fetch_public_key(fingerprint, name, repo_url, auth_key, oauth_exchange) do
    repo_config = %{
      url: repo_url,
      auth_key: auth_key,
      trusted: true,
      oauth_exchange: oauth_exchange
    }

    case Hex.Repo.get_public_key(name, repo_config) do
      {:ok, {200, _, key}} ->
        Hex.Stdlib.ensure_application!(:ssh)

        if :mix_hex_repo.fingerprint_equal(key, fingerprint) do
          key
        else
          Mix.raise("Public key fingerprint mismatch")
        end

      {:ok, {code, _, _}} ->
        Hex.Shell.error("Downloading public key failed with code \"#{inspect(code)}\"")
        Mix.Tasks.Hex.set_exit_code(1)

      other ->
        Hex.Shell.error("Downloading public key failed")
        Hex.Utils.print_error_result(other)
        Mix.Tasks.Hex.set_exit_code(1)
    end
  end

  defp show(name, [{:root_key, _} | _]) do
    case Map.fetch(Hex.State.fetch!(:repos), name) do
      {:ok, config} -> Hex.Shell.info(Enum.join(config[:root_keys] || [], "\n"))
      :error -> Mix.raise("Config does not contain repo #{name}")
    end
  end

  defp show(name, [{:root_threshold, _} | _]) do
    case Map.fetch(Hex.State.fetch!(:repos), name) do
      {:ok, %{root_keys: [_ | _]} = config} ->
        Hex.Shell.info(Integer.to_string(Hex.Repo.root_threshold(config)))

      {:ok, _config} ->
        Hex.Shell.info("")

      :error ->
        Mix.raise("Config does not contain repo #{name}")
    end
  end

  defp show(name, [{key, _} | _]) do
    case Map.fetch(Hex.State.fetch!(:repos), name) do
      {:ok, config} ->
        value = Map.get(config, key)
        value = if is_nil(value), do: "", else: value
        value = if is_boolean(value), do: to_string(value), else: value
        Hex.Shell.info(value)

      :error ->
        Mix.raise("Config does not contain repo #{name}")
    end
  end

  defp show(name, []) do
    case Map.fetch(Hex.State.fetch!(:repos), name) do
      {:ok, repo} ->
        header = ["URL", "Public key", "Root keys", "Auth key"]

        rows = [
          [
            repo.url,
            show_public_key(repo.public_key),
            show_root_keys(repo),
            repo.auth_key
          ]
        ]

        Mix.Tasks.Hex.print_table(header, rows)

      :error ->
        Mix.raise("Config does not contain repo #{name}")
    end
  end
end
