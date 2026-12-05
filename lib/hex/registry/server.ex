defmodule Hex.Registry.Server do
  @moduledoc false

  use GenServer

  @behaviour Hex.Solver.Registry
  @name __MODULE__
  @filename "cache.bin"
  @ets_filename "cache.ets"
  @timeout 60_000
  @ets_version 5
  @cache_header "HEX REGISTRY CACHE 1"
  @public_keys_html "https://hex.pm/docs/public_keys"

  def start_link(opts \\ []) do
    opts = Keyword.put_new(opts, :name, @name)
    GenServer.start_link(__MODULE__, [], opts)
  end

  def open(opts \\ []) do
    GenServer.call(@name, {:open, opts}, @timeout)
  end

  def close() do
    GenServer.call(@name, :close, @timeout)
  end

  def persist() do
    GenServer.call(@name, :persist, @timeout)
  end

  def prefetch(packages) do
    case GenServer.call(@name, {:prefetch, packages}, @timeout) do
      :ok -> :ok
      {:error, message} -> Mix.raise(Hex.Utils.escape_terminal(message))
    end
  end

  def prefetch_policies(refs) do
    case GenServer.call(@name, {:prefetch_policies, refs}, @timeout) do
      :ok -> :ok
      {:error, message} -> Mix.raise(Hex.Utils.escape_terminal(message))
    end
  end

  def policy(repo, name) do
    call({:policy, repo, name})
  end

  def versions(repo, package) do
    call({:versions, repo, package})
  end

  # The solver also reads the dependencies of releases it doesn't select, so a
  # dependency with an invalid application name becomes a required dependency
  # that no version satisfies. The solver can't select the release, and
  # resolution only fails when no other release fits
  def dependencies(repo, package, version) do
    case call({:dependencies, repo, package, version}) do
      {:ok, deps} -> {:ok, Enum.map(deps, &solver_dependency(package, version, &1))}
      :error -> :error
    end
  end

  # Raises on a dependency with an invalid application name, for callers that
  # use the application names as lock keys, atoms or directories
  def app_dependencies(repo, package, version) do
    case call({:dependencies, repo, package, version}) do
      {:ok, deps} -> {:ok, Enum.map(deps, &app_dependency(package, version, &1))}
      :error -> :error
    end
  end

  def dependency_constraint(package, version, name, requirement) do
    constraint(package, version, name, parse_requirement(requirement))
  end

  defp constraint(_package, _version, _name, {:ok, constraint}), do: constraint

  # Unsatisfiable requirements warn for each release that has them
  defp constraint(
         package,
         version,
         name,
         {:error, %Hex.Solver.UnsatisfiableRequirementError{} = error}
       ) do
    warn_unsatisfiable(package, version, name, error)
    %Hex.Solver.Constraints.Empty{}
  end

  defp constraint(_package, _version, _name, {:error, error}), do: raise(error)

  defp parse_requirement(requirement) do
    {:ok, Hex.Solver.parse_constraint!(requirement || ">= 0.0.0")}
  rescue
    error in [Hex.Solver.UnsatisfiableRequirementError, Version.InvalidRequirementError] ->
      {:error, error}
  end

  defp solver_dependency(package, version, {_repo, name, app, _parsed, _optional} = dep) do
    dependency = dependency(package, version, dep)

    if valid_app_name?(app) do
      dependency
    else
      warn_invalid_app_name(package, version, name, app)
      %{dependency | constraint: %Hex.Solver.Constraints.Empty{}, optional: false}
    end
  end

  defp app_dependency(package, version, {_repo, name, app, _parsed, _optional} = dep) do
    unless valid_app_name?(app) do
      Mix.raise(invalid_app_name_message(package, version, name, app))
    end

    dependency(package, version, dep)
  end

  defp dependency(package, version, {repo, name, app, parsed, optional}) do
    validate_name(package, version, "repository", repo, &valid_repo_name?/1)
    validate_name(package, version, "package", name, &valid_package_name?/1)

    %{
      repo: if(repo != "hexpm", do: repo),
      name: name,
      constraint: constraint(package, version, name, parsed),
      optional: optional,
      label: app
    }
  end

  # The application name becomes the dependency's directory under deps/, so
  # Hex only accepts a letter followed by letters, digits, "_" and "-"
  defp valid_app_name?(<<char, rest::binary>>) when char in ?a..?z or char in ?A..?Z,
    do: valid_app_name_rest?(rest)

  defp valid_app_name?(_app), do: false

  defp valid_app_name_rest?(<<char, rest::binary>>)
       when char in ?a..?z or char in ?A..?Z or char in ?0..?9 or char in [?_, ?-],
       do: valid_app_name_rest?(rest)

  defp valid_app_name_rest?(<<>>), do: true
  defp valid_app_name_rest?(_rest), do: false

  defp warn_invalid_app_name(package, version, name, app) do
    key = {package, to_string(version), name}
    warned = Hex.State.fetch!(:invalid_app_names)

    unless key in warned do
      Hex.State.put(:invalid_app_names, MapSet.put(warned, key))
      Hex.Shell.warn(invalid_app_name_message(package, version, name, app))
    end
  end

  defp invalid_app_name_message(package, version, name, app) do
    "Package #{package} #{version} can't be used because its dependency #{name} " <>
      "has the invalid application name #{inspect(app)}"
  end

  defp warn_unsatisfiable(package, version, name, error) do
    key = {package, to_string(version), name}
    warned = Hex.State.fetch!(:unsatisfiable_requirements)

    unless key in warned do
      Hex.State.put(:unsatisfiable_requirements, MapSet.put(warned, key))

      Hex.Shell.warn(
        "Package #{package} #{version} can't be used because its requirement " <>
          "#{inspect(error.requirement)} for #{name} can never be satisfied: " <>
          "#{inspect(error.left)} and #{inspect(error.right)} are disjoint"
      )
    end
  end

  defp validate_name(package, version, kind, name, valid?) do
    unless valid?.(name) do
      Mix.raise(
        "Package #{package} #{version} declares a dependency with an invalid " <>
          "#{kind} name #{inspect(name)}"
      )
    end
  end

  defp valid_package_name?(<<first, rest::binary>>) when first in ?a..?z do
    Enum.all?(:binary.bin_to_list(rest), &(&1 in ?a..?z or &1 in ?0..?9 or &1 == ?_))
  end

  defp valid_package_name?(_name), do: false

  defp valid_repo_name?(name) when is_binary(name) and name != "" do
    Enum.all?(:binary.bin_to_list(name), &repo_name_byte?/1)
  end

  defp valid_repo_name?(_name), do: false

  defp repo_name_byte?(byte) do
    byte in ?a..?z or byte in ?A..?Z or byte in ?0..?9 or byte in [?_, ?., ?:, ?-]
  end

  def inner_checksum(repo, package, version) do
    call({:inner_checksum, repo, package, version})
  end

  def outer_checksum(repo, package, version) do
    call({:outer_checksum, repo, package, version})
  end

  def retired(repo, package, version) do
    call({:retired, repo, package, version})
  end

  def advisories(repo, package, version) do
    call({:advisories, repo, package, version})
  end

  def published_at(repo, package, version) do
    call({:published_at, repo, package, version})
  end

  @doc """
  Returns whether fetching `package` from the registry failed since the
  registry was opened, so its lookups come from the cache, if any.
  """
  def fetch_failed?(repo, package) do
    call({:fetch_failed?, repo, package})
  end

  @doc """
  Returns whether fetching the policy `name` from the registry failed since
  the registry was opened, so `policy/2` returns the cached policy, if any.
  """
  def policy_fetch_failed?(repo, name) do
    call({:policy_fetch_failed?, repo, name})
  end

  # A lookup of a package or policy whose registry file was rejected fails the
  # command
  defp call(request) do
    case GenServer.call(@name, request, @timeout) do
      {:rejected, message} -> Mix.raise(Hex.Utils.escape_terminal(message))
      reply -> reply
    end
  end

  def last_update() do
    GenServer.call(@name, :last_update, @timeout)
  end

  def last_update(time) do
    GenServer.call(@name, {:last_update, time}, @timeout)
  end

  def init([]) do
    {:ok, state()}
  end

  defp state() do
    %{
      ets: nil,
      dirty: false,
      sorted_versions: nil,
      path: nil,
      pending: MapSet.new(),
      fetched: MapSet.new(),
      # failed and failed_policies are kept out of the ETS table, which is
      # persisted, so a failed fetch only counts for the run that saw it.
      failed: MapSet.new(),
      waiting: %{},
      pending_fun: nil,
      pending_policies: MapSet.new(),
      fetched_policies: MapSet.new(),
      failed_policies: MapSet.new(),
      waiting_policies: %{},
      # The ETag and key lists that each request in flight was sent with
      requests: %{},
      # The packages and policies whose registry file was rejected, with the
      # message that a lookup of them fails with
      rejected: %{},
      # The root keys and thresholds whose key lists were updated since the
      # registry was opened
      key_lists_updated: MapSet.new(),
      # The policies that were returned to a caller since the registry was
      # opened
      read_policies: MapSet.new(),
      # Set when a policy that a caller already read was dropped and its file
      # was then rejected. Every later call fails with this message.
      error: nil,
      constraints: %{}
    }
  end

  def handle_call({:open, opts}, _from, %{ets: nil} = state) do
    if Keyword.get(opts, :check_version, true) do
      Hex.UpdateChecker.start_check()
    end

    path = opts[:registry_path] || path()
    {ets, migrated?} = open_ets(path, !opts[:registry_path])
    # A new or migrated cache, or one from another cache version that's
    # replaced, needs to be written
    dirty = migrated? or :ets.lookup(ets, :version) != [{:version, @ets_version}]
    ets = ets |> check_version() |> set_version()
    sorted_versions = :ets.new(:hex_sorted_versions, [])
    state = %{state | ets: ets, dirty: dirty, sorted_versions: sorted_versions, path: path}

    {:reply, :ok, state}
  end

  def handle_call({:open, opts}, _from, state) do
    if Keyword.get(opts, :check_version, true) do
      Hex.UpdateChecker.start_check()
    end

    {:reply, :ok, state}
  end

  def handle_call(:close, from, state) do
    state =
      wait_pending(state, fn state ->
        if state.ets do
          if state.dirty, do: write_cache(state.ets, state.path)
          :ets.delete(state.ets)
          :ets.delete(state.sorted_versions)
        end

        GenServer.reply(from, :ok)
        state()
      end)

    {:noreply, state}
  end

  def handle_call(:persist, _from, state) do
    state =
      wait_pending(state, fn state ->
        if state.ets && state.dirty do
          write_cache(state.ets, state.path)
        end

        %{state | dirty: false}
      end)

    {:reply, :ok, state}
  end

  def handle_call({:prefetch, packages}, _from, state) do
    packages =
      packages
      |> Enum.map(fn {repo, package} -> {repo || "hexpm", package} end)
      |> Enum.uniq()
      |> Enum.reject(&(&1 in state.fetched))
      |> Enum.reject(&(&1 in state.pending))

    state = purge_repo_from_cache(packages, state)

    if Hex.State.fetch!(:offline) do
      prefetch_offline(packages, state)
    else
      case update_stale_key_lists(packages, state) do
        {:ok, %{error: nil} = state} -> prefetch_online(packages, state)
        {:ok, %{error: message} = state} -> {:reply, {:error, message}, state}
        {:error, message, state} -> {:reply, {:error, message}, state}
      end
    end
  end

  def handle_call({:prefetch_policies, refs}, _from, state) do
    refs =
      refs
      |> Enum.map(fn {repo, name} -> {repo || "hexpm", name} end)
      |> Enum.uniq()
      |> Enum.reject(&(&1 in state.fetched_policies))
      |> Enum.reject(&(&1 in state.pending_policies))

    state = purge_repo_from_cache(refs, state)

    if Hex.State.fetch!(:offline) do
      prefetch_policies_offline(refs, state)
    else
      case update_stale_key_lists(refs, state) do
        {:ok, %{error: nil} = state} -> prefetch_policies_online(refs, state)
        {:ok, %{error: message} = state} -> {:reply, {:error, message}, state}
        {:error, message, state} -> {:reply, {:error, message}, state}
      end
    end
  end

  def handle_call({:policy, repo, name}, from, state) do
    maybe_wait_policy({repo, name}, from, state, fn state ->
      case lookup(state.ets, {:policy, repo || "hexpm", name}) do
        nil ->
          {:error, state}

        decoded ->
          read = MapSet.put(state.read_policies, {repo || "hexpm", name})
          {{:ok, decoded}, %{state | read_policies: read}}
      end
    end)
  end

  def handle_call({:versions, repo, package}, from, state) do
    maybe_wait({repo, package}, from, state, fn ->
      repo = repo || "hexpm"

      case lookup(state.ets, {:versions, repo, package}) do
        nil -> :error
        versions -> {:ok, sorted_versions(state.sorted_versions, repo, package, versions)}
      end
    end)
  end

  def handle_call({:dependencies, repo, package, version}, from, state) do
    maybe_wait({repo, package}, from, state, fn state ->
      case lookup(state.ets, {:deps, repo || "hexpm", package, to_string(version)}) do
        nil ->
          {:error, state}

        deps ->
          {deps, constraints} = Enum.map_reduce(deps, state.constraints, &parse_dependency/2)
          {{:ok, deps}, %{state | constraints: constraints}}
      end
    end)
  end

  def handle_call({:inner_checksum, repo, package, version}, from, state) do
    maybe_wait({repo, package}, from, state, fn ->
      lookup(state.ets, {:inner_checksum, repo || "hexpm", package, version})
    end)
  end

  def handle_call({:outer_checksum, repo, package, version}, from, state) do
    maybe_wait({repo, package}, from, state, fn ->
      lookup(state.ets, {:outer_checksum, repo || "hexpm", package, version})
    end)
  end

  def handle_call({:retired, repo, package, version}, from, state) do
    maybe_wait({repo, package}, from, state, fn ->
      lookup(state.ets, {:retired, repo || "hexpm", package, version})
    end)
  end

  def handle_call({:advisories, repo, package, version}, from, state) do
    maybe_wait({repo, package}, from, state, fn ->
      lookup(state.ets, {:advisories, repo || "hexpm", package, version})
    end)
  end

  def handle_call({:published_at, repo, package, version}, from, state) do
    maybe_wait({repo, package}, from, state, fn ->
      lookup(state.ets, {:published_at, repo || "hexpm", package, version})
    end)
  end

  def handle_call({:fetch_failed?, repo, package}, from, state) do
    maybe_wait({repo, package}, from, state, fn state ->
      {{repo || "hexpm", package} in state.failed, state}
    end)
  end

  def handle_call({:policy_fetch_failed?, repo, name}, from, state) do
    maybe_wait_policy({repo, name}, from, state, fn state ->
      {{repo || "hexpm", name} in state.failed_policies, state}
    end)
  end

  def handle_call(:last_update, _from, state) do
    time = lookup(state.ets, :last_update)
    {:reply, time, state}
  end

  def handle_call({:last_update, _time}, _from, %{ets: nil} = state) do
    {:reply, :ok, state}
  end

  def handle_call({:last_update, time}, _from, state) do
    :ets.insert(state.ets, {:last_update, time})
    {:reply, :ok, %{state | dirty: true}}
  end

  def handle_info({:DOWN, _ref, :process, _pid, :normal}, state) do
    {:noreply, state}
  end

  def handle_info({:get_package, repo, package, result}, state) do
    repo = repo || "hexpm"

    case check_result({:package, repo, package}, result, state) do
      {:refetch, state} -> {:noreply, fetch_package(repo, package, state)}
      {:refetch_full, state} -> {:noreply, fetch_package(repo, package, state, false)}
      {:ok, state} -> package_fetched(repo, package, result, state)
    end
  end

  def handle_info({:get_policy, repo, name, result}, state) do
    repo = repo || "hexpm"

    case check_result({:policy, repo, name}, result, state) do
      {:refetch, state} -> {:noreply, fetch_policy(repo, name, state)}
      {:refetch_full, state} -> {:noreply, fetch_policy(repo, name, state, false)}
      {:ok, state} -> policy_fetched(repo, name, result, state)
    end
  end

  defp package_fetched(repo, package, result, state) do
    repo_package = {repo, package}
    pending = MapSet.delete(state.pending, repo_package)
    fetched = MapSet.put(state.fetched, repo_package)
    {replys, waiting} = Map.pop(state.waiting, repo_package, [])

    outcome =
      if rejected?({:package, repo, package}, state),
        do: :rejected,
        else: write_result(result, repo, package, state)

    state =
      if outcome == :failed,
        do: %{state | failed: MapSet.put(state.failed, repo_package)},
        else: state

    state =
      Enum.reduce(replys, state, fn {from, fun}, state ->
        {reply, state} = run_waiting({:package, repo, package}, fun, state)
        GenServer.reply(from, reply)
        state
      end)

    state = %{
      state
      | pending: pending,
        waiting: waiting,
        fetched: fetched,
        dirty: state.dirty or outcome == :written
    }

    state = maybe_run_pending(state)
    {:noreply, state}
  end

  defp policy_fetched(repo, name, result, state) do
    ref = {repo, name}
    pending = MapSet.delete(state.pending_policies, ref)
    fetched = MapSet.put(state.fetched_policies, ref)
    {replys, waiting} = Map.pop(state.waiting_policies, ref, [])

    outcome =
      if rejected?({:policy, repo, name}, state),
        do: :rejected,
        else: write_policy_result(result, repo, name, state)

    state =
      if outcome == :failed,
        do: %{state | failed_policies: MapSet.put(state.failed_policies, ref)},
        else: state

    state =
      Enum.reduce(replys, state, fn {from, fun}, state ->
        {reply, state} = run_waiting({:policy, repo, name}, fun, state)
        GenServer.reply(from, reply)
        state
      end)

    state = %{
      state
      | pending_policies: pending,
        waiting_policies: waiting,
        fetched_policies: fetched,
        dirty: state.dirty or outcome == :written
    }

    state = maybe_run_pending(state)
    {:noreply, state}
  end

  # Hex 2.5 and earlier kept the cache in an ETS file. Start from it when
  # there's no cache yet and leave it for those versions.
  defp open_ets(path, default_path?) do
    case read_cache(path) do
      {:ok, tid} ->
        {tid, false}

      {:error, :enoent} when default_path? ->
        case read_cache(ets_path()) do
          {:ok, tid} ->
            {tid, true}

          {:error, :enoent} ->
            {:ets.new(@name, []), false}

          {:error, reason} ->
            Hex.Shell.error("Error opening registry cache #{ets_path()}: #{inspect(reason)}")
            {:ets.new(@name, []), false}
        end

      {:error, :enoent} ->
        {:ets.new(@name, []), false}

      {:error, reason} ->
        Hex.Shell.error("Error opening registry cache #{path}: #{inspect(reason)}")
        File.rm(path)
        {:ets.new(@name, []), false}
    end
  end

  # The cache is a header, a CRC32 of the data and the data, the cache's
  # objects as one term. Reading and writing one term is several times
  # faster than an ETS file with one term and checksum per object.
  @doc false
  def read_cache(path) do
    case File.read(path) do
      {:ok, <<@cache_header, checksum::32, data::binary>>} ->
        if :erlang.crc32(data) == checksum do
          decode_cache(data)
        else
          {:error, :checksum_mismatch}
        end

      {:ok, _binary} ->
        read_ets_file(path)

      {:error, reason} ->
        {:error, reason}
    end
  end

  # A matching checksum doesn't guarantee that the data decodes to a list of
  # ETS objects
  defp decode_cache(data) do
    tid = :ets.new(@name, [])

    try do
      :ets.insert(tid, :erlang.binary_to_term(data))
      {:ok, tid}
    rescue
      ArgumentError ->
        :ets.delete(tid)
        {:error, :invalid_data}
    end
  end

  defp read_ets_file(path) do
    case :ets.file2tab(String.to_charlist(path), verify: true) do
      {:ok, tid} -> {:ok, tid}
      {:error, {:read_error, {:file_error, _path, :enoent}}} -> {:error, :enoent}
      {:error, reason} -> {:error, reason}
    end
  end

  # Written to a temporary file that replaces the cache, so other Mix
  # processes never read a partly written cache
  @doc false
  def write_cache(tid, path) do
    File.mkdir_p!(Path.dirname(path))
    data = :erlang.term_to_binary(:ets.tab2list(tid))
    tmp_path = "#{path}.#{:os.getpid()}.tmp"

    try do
      {:ok, file} = :file.open(tmp_path, [:write, :raw, :binary])

      try do
        :ok = :file.write(file, [@cache_header, <<:erlang.crc32(data)::32>>, data])
        :ok = :file.sync(file)
      after
        :file.close(file)
      end

      File.rename!(tmp_path, path)
    after
      File.rm(tmp_path)
    end
  end

  defp check_version(ets) do
    case :ets.lookup(ets, :version) do
      [{:version, @ets_version}] ->
        ets

      _ ->
        :ets.delete(ets)
        :ets.new(@name, [])
    end
  end

  defp set_version(ets) do
    :ets.insert(ets, {:version, @ets_version})
    ets
  end

  defp purge_repo_from_cache(packages, %{ets: ets} = state) do
    packages
    |> Enum.map(fn {repo, _package} -> repo || "hexpm" end)
    |> Enum.uniq()
    |> Enum.reduce(state, fn repo, state ->
      marker = repo_marker(repo)

      case :ets.lookup(ets, {:repo, repo}) do
        [{_key, ^marker}] ->
          state

        cached ->
          if cached != [], do: purge_repo(repo, ets)
          :ets.insert(ets, {{:repo, repo}, marker})
          %{state | dirty: true}
      end
    end)
  end

  # The cached entries of a repository are valid for its URL, for the root
  # keys its registry files were verified with, for the lowest key list
  # version it accepts and for the checks that were disabled when they were
  # fetched
  defp repo_marker(repo) do
    config = Hex.Repo.get_repo(repo)

    marker =
      case Hex.Repo.root_trust(repo) do
        nil -> config.url
        root_trust -> {config.url, root_trust, Map.get(config, :min_key_list_version) || 0}
      end

    case Enum.filter([:unsafe_registry, :no_verify_repo_origin], &Hex.State.fetch!/1) do
      [] -> marker
      disabled -> {marker, disabled}
    end
  end

  # :ets.fun2ms(fn
  #   {{:versions, ^repo, _package}, _} -> true
  #   {{:deps, ^repo, _package, _version}, _} -> true
  #   {{:inner_checksum, ^repo, _package, _version}, _} -> true
  #   {{:outer_checksum, ^repo, _package, _version}, _} -> true
  #   {{:retired, ^repo, _package, _version}, _} -> true
  #   {{:advisories, ^repo, _package, _version}, _} -> true
  #   {{:published_at, ^repo, _package, _version}, _} -> true
  #   {{:registry_etag, ^repo, _package}, _} -> true
  #   {{:registry_hash, ^repo, _package}, _} -> true
  #   {{:registry_fresh_until, ^repo, _package}, _} -> true
  #   {{:timestamp, ^repo, _package}, _} -> true
  #   {{:timestamp, ^repo, _package, _version}, _} -> true
  #   {{:policy, ^repo, _name}, _} -> true
  #   {{:policy_etag, ^repo, _name}, _} -> true
  #   {{:policy_hash, ^repo, _name}, _} -> true
  #   {{:policy_fresh_until, ^repo, _name}, _} -> true
  #   _ -> false
  # end)

  defp purge_repo_matchspec(repo) do
    [
      {{{:versions, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:deps, :"$1", :"$2", :"$3"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:inner_checksum, :"$1", :"$2", :"$3"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:outer_checksum, :"$1", :"$2", :"$3"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:retired, :"$1", :"$2", :"$3"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:advisories, :"$1", :"$2", :"$3"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:published_at, :"$1", :"$2", :"$3"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:registry_etag, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:registry_hash, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:registry_fresh_until, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:timestamp, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:timestamp, :"$1", :"$2", :"$3"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:policy, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:policy_etag, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:policy_hash, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {{{:policy_fresh_until, :"$1", :"$2"}, :_}, [{:"=:=", {:const, repo}, :"$1"}], [true]},
      {:_, [], [false]}
    ]
  end

  defp purge_repo(repo, ets) do
    :ets.select_delete(ets, purge_repo_matchspec(repo))
  end

  defp prefetch_online(packages, state) do
    state =
      Enum.reduce(packages, state, fn {repo, package}, state ->
        fetch_package(repo, package, state)
      end)

    pending = MapSet.union(MapSet.new(packages), state.pending)
    state = %{state | pending: pending}
    {:reply, :ok, state}
  end

  # A fetch that isn't conditional is sent without the ETag and the payload
  # hash of the cached entry
  defp fetch_package(repo, package, state, conditional? \\ true) do
    {etag, payload_hash} = cached_entry({:package, repo, package}, state, conditional?)
    key_lists = key_lists(repo, state)

    Hex.Parallel.run(:hex_registry_fetcher, {:registry, repo, package}, [await: false], fn ->
      result = fetch(fn -> Hex.Repo.get_package(repo, package, etag, key_lists, payload_hash) end)
      {:get_package, repo, package, result}
    end)

    put_request(state, {:package, repo, package}, etag, key_lists)
  end

  # A fetch that raised would end its task without a message to the registry,
  # which would wait for the file until the call of the command times out
  defp fetch(fun) do
    fun.()
  rescue
    exception -> {:error, Exception.message(exception)}
  catch
    kind, reason -> {:error, {kind, reason}}
  end

  defp fetch_policy(repo, name, state, conditional? \\ true) do
    {etag, payload_hash} = cached_entry({:policy, repo, name}, state, conditional?)
    key_lists = key_lists(repo, state)

    Hex.Parallel.run(:hex_registry_fetcher, {:policy, repo, name}, [await: false], fn ->
      result = fetch(fn -> Hex.Repo.get_policy(repo, name, etag, key_lists, payload_hash) end)
      {:get_policy, repo, name, result}
    end)

    put_request(state, {:policy, repo, name}, etag, key_lists)
  end

  # The ETag of a cached entry and the hash of its payload. The freshness
  # header of a 304 from a repository with root keys is checked against the
  # hash, so an entry of such a repository without a hash is fetched in full.
  defp cached_entry(_ref, _state, false), do: {nil, nil}

  defp cached_entry({kind, repo, name}, %{ets: tid}, true) do
    {etag_key, hash_key} =
      case kind do
        :package -> {{:registry_etag, repo, name}, {:registry_hash, repo, name}}
        :policy -> {{:policy_etag, repo, name}, {:policy_hash, repo, name}}
      end

    etag = lookup(tid, etag_key)
    payload_hash = lookup(tid, hash_key)

    if payload_hash == nil and Hex.Repo.root_trust(repo) != nil do
      {nil, nil}
    else
      {etag, payload_hash}
    end
  end

  defp put_request(state, ref, etag, key_lists) do
    %{state | requests: Map.put(state.requests, ref, %{etag: etag, key_lists: key_lists})}
  end

  # Decides what happens with the response for a registry file. A response
  # that depends on key lists or a cached entry that were replaced or dropped
  # while the request was in flight is fetched again. So is a response whose
  # signature or freshness header doesn't verify, after the one key list
  # update of the command. A response without a valid freshness header to a
  # request with the ETag of a cached entry is then fetched once more in full.
  # A response that still doesn't verify is rejected. The cached entry stays
  # in the cache and isn't used in its place. A fetch that fails is rejected
  # too when the freshness header that was last verified for the cached entry
  # has expired: a mirror that answers with errors would otherwise keep Hex on
  # the entry for longer than it can by serving an old response.
  defp check_result({_kind, repo, _name} = ref, result, state) do
    {request, requests} = Map.pop(state.requests, ref, %{etag: nil, key_lists: nil})
    state = %{state | requests: requests}
    root_trust = Hex.Repo.root_trust(repo)

    untrusted? =
      result in [{:error, :untrusted_signature}, {:error, :untrusted_freshness}]

    cond do
      match?({:ok, {304, _, _}}, result) and request.etag != nil and not cached?(ref, state) ->
        {:refetch, state}

      root_trust == nil ->
        {:ok, state}

      request.key_lists != key_lists(repo, state) and (untrusted? or verified?(result)) ->
        {:refetch, state}

      untrusted? and root_trust not in state.key_lists_updated ->
        case update_key_lists(repo, root_trust, state) do
          {:ok, state} -> {:refetch, state}
          {:error, message, state} -> {:ok, reject(ref, message, state)}
        end

      result == {:error, :untrusted_freshness} and request.etag != nil ->
        {:refetch_full, state}

      untrusted? ->
        {:error, reason} = result
        {:ok, reject(ref, rejected_message(ref, reason), state)}

      match?({:error, {:freshness_expired, _expires_at}}, result) ->
        {:error, reason} = result
        {:ok, reject(ref, rejected_message(ref, reason), state)}

      not verified?(result) and cached?(ref, state) ->
        fresh_until = lookup(state.ets, fresh_until_key(ref))

        if fresh_until != nil and fresh_until <= System.system_time(:second) do
          reason = {:cache_expired, fresh_until, result}
          {:ok, reject(ref, rejected_message(ref, reason), state)}
        else
          {:ok, state}
        end

      true ->
        {:ok, state}
    end
  end

  defp fresh_until_key({:package, repo, package}), do: {:registry_fresh_until, repo, package}
  defp fresh_until_key({:policy, repo, name}), do: {:policy_fresh_until, repo, name}

  # The time until which the repository stated that the entry is current, from
  # the freshness header of a verified response. A repository without
  # freshness keys gives none. Returns whether the stored time changed.
  defp put_fresh_until(ref, headers, tid) do
    key = fresh_until_key(ref)

    fresh_until =
      case headers["x-hex-freshness-expires"] do
        nil -> nil
        expires -> String.to_integer(expires)
      end

    cond do
      fresh_until == lookup(tid, key) -> false
      fresh_until == nil -> :ets.delete(tid, key)
      true -> :ets.insert(tid, {key, fresh_until})
    end
  end

  # A registry file or a 304 for the cached entry, which hex_core verified
  # with the key lists of the request
  defp verified?({:ok, {code, _headers, _body}}), do: code in [200, 304]
  defp verified?(_result), do: false

  defp cached?({:package, repo, package}, %{ets: tid}),
    do: :ets.member(tid, {:versions, repo, package})

  defp cached?({:policy, repo, name}, %{ets: tid}), do: :ets.member(tid, {:policy, repo, name})

  defp reject(ref, message, state) do
    %{state | rejected: Map.put(state.rejected, ref, message)}
  end

  defp rejected?(ref, state), do: Map.has_key?(state.rejected, ref)

  defp rejected_message({kind, repo, name}, reason) do
    file =
      case kind do
        :package -> "record for #{Hex.Utils.package_name(repo, name)}"
        :policy -> "policy #{repo}/#{name}"
      end

    "Failed to fetch #{file} from registry: " <> rejected_reason(reason) <> mirror_hint(repo)
  end

  defp rejected_reason(:untrusted_signature) do
    "untrusted_signature. The registry file isn't " <>
      "signed by a key from the key lists of the repository. This may happen because a " <>
      "proxy or some entity is interfering with the download."
  end

  defp rejected_reason(:untrusted_freshness) do
    "untrusted_freshness. The response has no freshness header that a freshness key of " <>
      "the repository signed for this registry file. This may happen because a proxy or " <>
      "some entity is interfering with the download or serves an old registry file."
  end

  defp rejected_reason({:cache_expired, fresh_until, result}) do
    "cache_expired, #{failure(result)} and the cached entry isn't used in its place. " <>
      "The repository stated that the entry was current until #{format_time(fresh_until)} " <>
      "and the local time is #{format_time(System.system_time(:second))}. " <>
      "Set HEX_OFFLINE=1 to use the cache"
  end

  defp rejected_reason({:freshness_expired, expires_at}) do
    "freshness_expired, the freshness header of the response expired at " <>
      "#{format_time(expires_at)} and the local time is " <>
      "#{format_time(System.system_time(:second))}. " <>
      "A wrong clock on this machine causes the same error"
  end

  # The key lists of a repository with root keys are updated at most once
  # while the registry is open: before a fetch when a list is missing, expired
  # or last updated more than 24 hours ago, or after a registry file that
  # doesn't verify
  @key_lists_max_age 24 * 60 * 60

  defp update_stale_key_lists(refs, state) do
    refs
    |> Enum.map(fn {repo, _name} -> repo end)
    |> Enum.uniq()
    |> Enum.reduce_while({:ok, state}, fn repo, {:ok, state} ->
      root_trust = Hex.Repo.root_trust(repo)

      if root_trust && root_trust not in state.key_lists_updated &&
           key_lists_need_update?(root_trust, state) do
        case update_key_lists(repo, root_trust, state) do
          {:ok, state} -> {:cont, {:ok, state}}
          {:error, message, state} -> {:halt, {:error, message, state}}
        end
      else
        {:cont, {:ok, state}}
      end
    end)
  end

  defp key_lists_need_update?(root_trust, %{ets: tid}) do
    now = System.system_time(:second)

    case lookup(tid, {:key_lists, root_trust}) do
      nil -> true
      stored -> now - stored.updated_at > @key_lists_max_age or stored.expires_at <= now
    end
  end

  # The key lists are stored per set of root keys and threshold, so a
  # repository and its organization repositories share them, and a repository
  # with a higher threshold never starts from lists that met a lower one
  defp key_lists(repo, %{ets: tid}) do
    with root_trust when root_trust != nil <- Hex.Repo.root_trust(repo),
         %{} = stored <- lookup(tid, {:key_lists, root_trust}) do
      Map.take(stored, [:intermediate, :signing])
    else
      _ -> nil
    end
  end

  defp update_key_lists(repo, root_trust, %{ets: tid} = state) do
    state = %{state | key_lists_updated: MapSet.put(state.key_lists_updated, root_trust)}
    stored = lookup(tid, {:key_lists, root_trust})
    updated_at = System.system_time(:second)
    # The key lists of an organization's repository are the ones of the
    # repository it belongs to
    [repo | _] = String.split(repo, ":", parts: 2)

    case Hex.Repo.update_key_lists(repo, stored && Map.take(stored, [:intermediate, :signing])) do
      {:ok, key_lists, info} ->
        expires_at = key_lists_expires_at(key_lists)
        entry = Map.merge(key_lists, %{updated_at: updated_at, expires_at: expires_at})
        :ets.insert(tid, {{:key_lists, root_trust}, entry})
        state = %{state | dirty: true}
        state = if info.revoked, do: revoke_cached_entries(root_trust, state), else: state
        if info.root_keys_retiring, do: warn_root_keys_retiring(repo, info.retires_at)
        {:ok, state}

      {:error, reason} ->
        now = System.system_time(:second)

        message =
          "Failed to update the registry key lists of repository #{repo}: " <>
            key_list_error_message(reason, now)

        if stored && stored.expires_at > now do
          Hex.Shell.warn(message <> ". Hex continues with the key lists it has stored")
          {:ok, state}
        else
          {:error, message <> key_list_mirror_hint(repo), state}
        end
    end
  end

  defp key_list_mirror_hint(repo) do
    case mirror_hint(repo) do
      "" -> ""
      hint -> "." <> hint
    end
  end

  # The lowest expiry time of the two lists, which hex_core verified
  defp key_lists_expires_at(%{intermediate: intermediate, signing: signing}) do
    min(
      key_list_expires_at(intermediate, :IntermediateKeys),
      key_list_expires_at(signing, :SigningKeys)
    )
  end

  defp key_list_expires_at(file, message) do
    {:ok, signed} = :mix_hex_registry.gunzip(file, :infinity)
    %{payload: payload} = :mix_hex_pb_signed.decode_msg(signed, :SignedKeys)
    %{expires_at: expires_at} = :mix_hex_pb_signed.decode_msg(payload, message)
    expires_at
  end

  # The key lists and the cache without the dropped entries are written at
  # once, so a command that fails later doesn't leave the entries and the
  # lists that trust them for the next one
  defp revoke_cached_entries(root_trust, state) do
    state = drop_cached_entries(root_trust, state)
    write_cache(state.ets, state.path)
    state
  end

  # A key that signed cached entries was revoked, so the entries of every
  # repository with these root keys and threshold are dropped. The ones that were fetched
  # since the registry was opened are fetched again.
  defp drop_cached_entries(root_trust, %{ets: tid} = state) do
    repos =
      for [repo] <- :ets.match(tid, {{:repo, :"$1"}, :_}),
          uses_root_trust?(repo, root_trust),
          do: repo

    Enum.each(repos, &purge_repo(&1, tid))

    packages = Enum.filter(state.fetched, &refetch?(&1, :package, repos, state))
    policies = Enum.filter(state.fetched_policies, &refetch?(&1, :policy, repos, state))
    {read_policies, policies} = Enum.split_with(policies, &(&1 in state.read_policies))
    state = Enum.reduce(read_policies, state, &refetch_read_policy/2)

    state =
      Enum.reduce(packages, state, fn {repo, name}, state -> fetch_package(repo, name, state) end)

    state =
      Enum.reduce(policies, state, fn {repo, name}, state -> fetch_policy(repo, name, state) end)

    %{
      state
      | fetched: MapSet.difference(state.fetched, MapSet.new(packages)),
        pending: MapSet.union(state.pending, MapSet.new(packages)),
        fetched_policies: MapSet.difference(state.fetched_policies, MapSet.new(policies)),
        pending_policies: MapSet.union(state.pending_policies, MapSet.new(policies))
    }
  end

  # A caller has the dropped policy, so its file is fetched again before any
  # other call is answered, and the calls fail when the file is rejected
  defp refetch_read_policy({repo, name}, state) do
    key_lists = key_lists(repo, state)
    result = Hex.Repo.get_policy(repo, name, nil, key_lists, nil)
    state = put_request(state, {:policy, repo, name}, nil, key_lists)
    {:noreply, state} = handle_info({:get_policy, repo, name, result}, state)

    case Map.fetch(state.rejected, {:policy, repo, name}) do
      {:ok, message} -> %{state | error: state.error || message}
      :error -> state
    end
  end

  defp refetch?({repo, name} = ref, kind, repos, state) do
    failed = if kind == :package, do: state.failed, else: state.failed_policies
    repo in repos and ref not in failed and not rejected?({kind, repo, name}, state)
  end

  # The cache can have entries of a repository that was removed from the config
  defp uses_root_trust?(repo, root_trust) do
    Hex.Repo.root_trust(repo) == root_trust
  rescue
    Mix.Error -> false
  end

  defp warn_root_keys_retiring(repo, retires_at) do
    retires = if retires_at, do: " and stop signing its key lists at #{format_time(retires_at)}"

    Hex.Shell.warn(
      "The root keys that Hex has for repository #{repo} are being retired#{retires}. " <>
        "Update Hex with `mix local.hex`. If the root keys were added with " <>
        "`mix hex.repo add --root-key`, set the new root keys of the repository with " <>
        "`mix hex.repo set #{repo} --root-key PATH`."
    )
  end

  # A mirror that doesn't serve the key lists and the freshness header of the
  # repository fails the checks of every registry file
  defp mirror_hint(repo) do
    trusted_mirror = Hex.State.fetch!(:trusted_mirror_url)

    # An organization's repository is fetched through the trusted mirror only
    mirror? =
      case repo do
        "hexpm" -> trusted_mirror || Hex.State.fetch!(:mirror_url)
        "hexpm:" <> _organization -> trusted_mirror
        _other -> nil
      end

    if mirror? do
      " The repository is fetched through the mirror that is configured for Hex, with " <>
        "HEX_MIRROR, HEX_TRUSTED_MIRROR or `mix hex.config`. A mirror has to serve the key " <>
        "lists and the freshness header of the repository. Remove the mirror to fetch from " <>
        "the repository."
    else
      ""
    end
  end

  defp key_list_error_message(:key_list_unavailable, _now),
    do: "key_list_unavailable, a key list couldn't be fetched"

  defp key_list_error_message(:untrusted_key_list, _now),
    do: "untrusted_key_list, a key list isn't signed by a key that the root keys trust"

  defp key_list_error_message(:key_list_rollback, _now),
    do:
      "key_list_rollback, a key list has a lower version than the stored one, than the " <>
        "lowest version set for the repository or than the intermediate key list accepts"

  defp key_list_error_message(:key_list_conflict, _now),
    do: "key_list_conflict, a key list has the version of the stored one and other contents"

  defp key_list_error_message({:key_list_expired, expires_at}, now) do
    "key_list_expired, a key list expired at #{format_time(expires_at)} and the local time " <>
      "is #{format_time(now)}. A wrong clock on this machine causes the same error"
  end

  defp key_list_error_message({:key_list_expiry_too_far, expires_at}, now) do
    "key_list_expiry_too_far, a key list expires at #{format_time(expires_at)}, more than " <>
      "60 days (the signing key list) or 400 days (the intermediate key list) after the " <>
      "local time, which is #{format_time(now)}. A wrong clock on this machine causes " <>
      "the same error"
  end

  defp key_list_error_message(reason, _now), do: inspect(reason)

  defp failure({:ok, {code, _headers, _body}}), do: "the response has status #{code}"
  defp failure({:error, reason}), do: "the request failed with #{inspect(reason)}"

  defp format_time(unix) do
    case DateTime.from_unix(unix) do
      {:ok, datetime} -> DateTime.to_iso8601(datetime)
      {:error, _reason} -> "Unix time #{unix}"
    end
  end

  defp prefetch_offline(packages, state) do
    missing =
      Enum.find(packages, fn {repo, package} ->
        unless lookup(state.ets, {:versions, repo, package}) do
          package
        end
      end)

    if missing do
      {repo, package} = missing

      message =
        "Hex is running in offline mode and the registry entry for " <>
          "package #{Hex.Utils.package_name(repo, package)} is not cached locally"

      {:reply, {:error, message}, state}
    else
      fetched = MapSet.union(MapSet.new(packages), state.fetched)
      {:reply, :ok, %{state | fetched: fetched}}
    end
  end

  defp prefetch_policies_online(refs, state) do
    state =
      Enum.reduce(refs, state, fn {repo, name}, state -> fetch_policy(repo, name, state) end)

    pending = MapSet.union(MapSet.new(refs), state.pending_policies)
    state = %{state | pending_policies: pending}
    {:reply, :ok, state}
  end

  defp prefetch_policies_offline(refs, state) do
    case Enum.find(refs, fn {repo, name} -> !lookup(state.ets, {:policy, repo, name}) end) do
      {repo, name} ->
        message =
          "Hex is running in offline mode and policy " <>
            "#{repo}/#{name} is not cached locally. " <> Hex.Policy.disable_hint()

        {:reply, {:error, message}, state}

      nil ->
        fetched = MapSet.union(MapSet.new(refs), state.fetched_policies)
        {:reply, :ok, %{state | fetched_policies: fetched}}
    end
  end

  defp write_result({:ok, {code, headers, %{releases: releases} = result}}, repo, package, %{
         ets: tid
       })
       when code in 200..299 do
    delete_package(repo, package, tid)
    now = :calendar.universal_time()
    pkg_advisories = result[:advisories] || []

    Enum.each(releases, fn %{version: version} = release ->
      :ets.insert(tid, {{:timestamp, repo, package, version}, now})
      :ets.insert(tid, {{:inner_checksum, repo, package, version}, release[:inner_checksum]})
      :ets.insert(tid, {{:outer_checksum, repo, package, version}, release[:outer_checksum]})
      :ets.insert(tid, {{:retired, repo, package, version}, release[:retired]})

      # The registry encodes published_at as a {seconds, nanos} Timestamp
      # map. Cooldown only needs second granularity, so store the integer
      # to keep the consumers simple.
      :ets.insert(
        tid,
        {{:published_at, repo, package, version}, timestamp_seconds(release[:published_at])}
      )

      release_advisories =
        (release[:advisory_indexes] || [])
        |> Enum.map(&Enum.at(pkg_advisories, &1))
        |> Enum.reject(&is_nil/1)

      :ets.insert(tid, {{:advisories, repo, package, version}, release_advisories})

      deps =
        Enum.map(release[:dependencies], fn dep ->
          {dep[:repository] || repo, dep[:package], dep[:app] || dep[:package], dep[:requirement],
           !!dep[:optional]}
        end)

      :ets.insert(tid, {{:deps, repo, package, version}, deps})
    end)

    :ets.insert(tid, {{:timestamp, repo, package}, now})

    versions = Enum.map(releases, & &1[:version])
    :ets.insert(tid, {{:versions, repo, package}, versions})

    if etag = headers["etag"] do
      :ets.insert(tid, {{:registry_etag, repo, package}, etag})
    end

    if payload_hash = headers["x-hex-payload-hash"] do
      :ets.insert(tid, {{:registry_hash, repo, package}, payload_hash})
    end

    put_fresh_until({:package, repo, package}, headers, tid)
    :written
  end

  defp write_result({:ok, {304, headers, _}}, repo, package, %{ets: tid}) do
    if put_fresh_until({:package, repo, package}, headers, tid),
      do: :written,
      else: :not_modified
  end

  defp write_result(other, repo, package, %{ets: tid}) do
    cached? = :ets.lookup(tid, {:versions, repo, package}) != []
    print_error(other, repo, package, cached?)
    :failed
  end

  defp write_policy_result({:ok, {code, headers, decoded}}, repo, name, %{ets: tid})
       when code in 200..299 and is_map(decoded) do
    :ets.insert(tid, {{:policy, repo, name}, decoded})
    :ets.delete(tid, {:policy_hash, repo, name})

    if etag = headers["etag"] do
      :ets.insert(tid, {{:policy_etag, repo, name}, etag})
    end

    if payload_hash = headers["x-hex-payload-hash"] do
      :ets.insert(tid, {{:policy_hash, repo, name}, payload_hash})
    end

    put_fresh_until({:policy, repo, name}, headers, tid)
    :written
  end

  defp write_policy_result({:ok, {304, headers, _}}, repo, name, %{ets: tid}) do
    if put_fresh_until({:policy, repo, name}, headers, tid),
      do: :written,
      else: :not_modified
  end

  defp write_policy_result(other, repo, name, %{ets: tid}) do
    cached? = :ets.lookup(tid, {:policy, repo, name}) != []
    print_policy_error(other, repo, name, cached?)
    :failed
  end

  defp print_policy_error(result, repo, name, cached?) do
    cached_message = if cached?, do: " (using cache instead)"

    Hex.Shell.error("Failed to fetch policy #{repo}/#{name} from registry#{cached_message}")

    missing? = missing_status?(result)
    unauthorized? = unauthorized_status?(result)

    if missing? or unauthorized? do
      Hex.Shell.error(
        "This could be because the policy does not exist, it was spelled " <>
          "incorrectly or you don't have permissions to it"
      )

      if unauthorized? and not Hex.OAuth.has_tokens?() do
        Hex.Shell.error("No authenticated user found. Run `mix hex.user auth` to authenticate")
      end
    end

    if not (missing? or unauthorized?) or Mix.debug?() do
      case result do
        {:error, {:auth_error, {:workload_identity_failed, reason}}} ->
          Hex.Shell.error(Hex.WorkloadIdentity.repository_error_message(repo, reason))

        _other ->
          Hex.Utils.print_error_result(result)
      end
    end
  end

  defp print_error(result, repo, package, cached?) do
    cached_message = if cached?, do: " (using cache instead)"

    Hex.Shell.error(
      "Failed to fetch record for #{Hex.Utils.escape_terminal(Hex.Utils.package_name(repo, package))} from registry#{cached_message}"
    )

    missing? = missing_status?(result)
    unauthorized? = unauthorized_status?(result)

    if missing? or unauthorized? do
      Hex.Shell.error(
        "This could be because the package does not exist, it was spelled " <>
          "incorrectly or you don't have permissions to it"
      )

      if unauthorized? and not Hex.OAuth.has_tokens?() do
        Hex.Shell.error("No authenticated user found. Run `mix hex.user auth` to authenticate")
      end
    end

    if not (missing? or unauthorized?) or Mix.debug?() do
      case result do
        {:error, :bad_signature} ->
          Hex.Shell.error(
            "Could not verify authenticity of fetched registry file because signature verification failed. " <>
              "This may happen because a proxy or some entity is " <>
              "interfering with the download or because you don't have a " <>
              "public key to verify the registry.\n\nYou may try again " <>
              "later or check if a new public key has been released #{public_key_message(repo)}. " <>
              "Set HEX_UNSAFE_REGISTRY=1 to disable this check and allow insecure package downloads."
          )

        {:error, {:auth_error, {:workload_identity_failed, reason}}} ->
          Hex.Shell.error(Hex.WorkloadIdentity.repository_error_message(repo, reason))

        {:error, :bad_repo_name} ->
          Hex.Shell.error(
            "The configured repository name for your dependency #{Hex.Utils.escape_terminal(Hex.Utils.package_name(repo, package))} does not " <>
              "match the repository name in the registry. This could be because the repository name is incorrect or " <>
              "because the registry has not been updated to the latest registry format. " <>
              "Set HEX_NO_VERIFY_REPO_ORIGIN=1 to disable this check and allow insecure package downloads."
          )

        _other ->
          Hex.Utils.print_error_result(result)
      end
    end
  end

  defp missing_status?({:ok, {status, _, _}}), do: status in [404]
  defp missing_status?(_), do: false

  defp unauthorized_status?({:ok, {status, _, _}}), do: status in [401, 403]

  defp unauthorized_status?({:error, {:auth_error, reason}}),
    do: reason in [:no_credentials, :auth_declined]

  defp unauthorized_status?(_), do: false

  defp public_key_message("hexpm:" <> _), do: "on our public keys page: #{@public_keys_html}"
  defp public_key_message("hexpm"), do: "on our public keys page: #{@public_keys_html}"
  defp public_key_message(repo), do: "for repo #{repo}"

  defp maybe_wait({repo, package}, from, state, fun) do
    repo = repo || "hexpm"

    cond do
      {repo, package} in state.fetched ->
        {reply, state} = run_waiting({:package, repo, package}, fun, state)
        {:reply, reply, state}

      {repo, package} in state.pending ->
        tuple = {from, fun}
        waiting = Map.update(state.waiting, {repo, package}, [tuple], &[tuple | &1])
        state = %{state | waiting: waiting}
        {:noreply, state}

      true ->
        Mix.raise("Package #{repo}/#{package} not prefetched, please report this issue")
    end
  end

  # A fun that needs the state, such as one parsing dependencies, takes it
  # and returns it with the reply
  defp run_waiting(_ref, _fun, %{error: message} = state) when message != nil,
    do: {{:rejected, message}, state}

  defp run_waiting(ref, fun, state) do
    case state.rejected do
      %{^ref => message} -> {{:rejected, message}, state}
      %{} -> run_waiting(fun, state)
    end
  end

  defp run_waiting(fun, state) when is_function(fun, 0), do: {fun.(), state}
  defp run_waiting(fun, state) when is_function(fun, 1), do: fun.(state)

  # Registries repeat the same few hundred requirements across thousands of
  # releases, so keep them parsed while the registry is open
  defp parse_dependency({repo, name, app, requirement, optional}, constraints) do
    case constraints do
      %{^requirement => parsed} ->
        {{repo, name, app, parsed, optional}, constraints}

      %{} ->
        parsed = parse_requirement(requirement)
        {{repo, name, app, parsed, optional}, Map.put(constraints, requirement, parsed)}
    end
  end

  defp maybe_wait_policy({repo, name}, from, state, fun) do
    repo = repo || "hexpm"

    cond do
      {repo, name} in state.fetched_policies ->
        {reply, state} = run_waiting({:policy, repo, name}, fun, state)
        {:reply, reply, state}

      {repo, name} in state.pending_policies ->
        tuple = {from, fun}
        waiting = Map.update(state.waiting_policies, {repo, name}, [tuple], &[tuple | &1])
        state = %{state | waiting_policies: waiting}
        {:noreply, state}

      true ->
        Mix.raise("Policy #{repo}/#{name} not prefetched, please report this issue")
    end
  end

  defp wait_pending(state, fun) do
    if MapSet.size(state.pending) == 0 and MapSet.size(state.pending_policies) == 0 do
      state = fun.(state)
      %{state | pending_fun: nil}
    else
      %{state | pending_fun: fun}
    end
  end

  defp maybe_run_pending(%{pending_fun: nil} = state) do
    state
  end

  defp maybe_run_pending(%{pending_fun: fun} = state) do
    wait_pending(state, fun)
  end

  defp path do
    Path.join(Hex.State.fetch!(:cache_home), @filename)
  end

  defp ets_path do
    Path.join(Hex.State.fetch!(:cache_home), @ets_filename)
  end

  defp delete_package(repo, package, tid) do
    :ets.delete(tid, {:registry_etag, repo, package})
    :ets.delete(tid, {:registry_hash, repo, package})
    :ets.delete(tid, {:registry_fresh_until, repo, package})
    :ets.delete(tid, {:timestamp, repo, package})
    versions = lookup(tid, {:versions, repo, package}) || []
    :ets.delete(tid, {:versions, repo, package})

    Enum.each(versions, fn version ->
      :ets.delete(tid, {:timestamp, repo, package, version})
      :ets.delete(tid, {:inner_checksum, repo, package, version})
      :ets.delete(tid, {:outer_checksum, repo, package, version})
      :ets.delete(tid, {:retired, repo, package, version})
      :ets.delete(tid, {:advisories, repo, package, version})
      :ets.delete(tid, {:published_at, repo, package, version})
      :ets.delete(tid, {:deps, repo, package, version})
    end)
  end

  # The dependency resolver asks for the versions of the same packages
  # thousands of times, so the parsed and sorted versions are kept for as long
  # as the registry is open. They are keyed on the versions from the registry
  # so they are sorted again after the package is fetched again.
  defp sorted_versions(tid, repo, package, versions) do
    case :ets.lookup(tid, {repo, package}) do
      [{_key, ^versions, sorted}] ->
        sorted

      _ ->
        sorted =
          versions
          |> Enum.map(&Hex.Solver.parse_constraint!/1)
          |> Enum.sort(&(Version.compare(&1, &2) in [:lt, :eq]))

        :ets.insert(tid, {{repo, package}, versions, sorted})
        sorted
    end
  end

  defp lookup(tid, key) do
    case :ets.lookup(tid, key) do
      [{^key, element}] -> element
      [] -> nil
    end
  end

  defp timestamp_seconds(nil), do: nil
  defp timestamp_seconds(%{seconds: seconds}), do: seconds
end
