defmodule Hex.Package.Git do
  @moduledoc false

  # Compare the selected files with the commit itself. The index can contain
  # staged changes, and git status omits ignored files included by :files.
  def checkout(repo, ref, files) do
    with git when is_binary(git) <- System.find_executable("git"),
         origin when is_binary(origin) <-
           run(git, ["config", "--local", "--get", "remote.origin.url"]),
         true <- same_repo?(repo, origin),
         rev when is_binary(rev) <- run(git, ["rev-parse", "--show-prefix", "--verify", "HEAD"]),
         [prefix, sha] <- String.split(rev, "\n"),
         true <- sha?(sha),
         data when is_binary(data) <- run(git, ["ls-tree", "-rtz", "--full-tree", sha]) do
      tree = tree(data)
      bases = document_bases(files, tree, prefix)

      cond do
        current_ref?(git, ref, sha) and
            Enum.all?(files, &matches?(&1, tree, Map.get(bases, &1, prefix))) ->
          %{prefix: prefix, sha: sha, tree: tree, bases: bases}

        match?({"040000", _}, tree[String.trim_trailing(prefix, "/")]) ->
          %{prefix: prefix, sha: nil}

        true ->
          nil
      end
    else
      _ -> nil
    end
  end

  defp sha?(ref) do
    byte_size(ref) == 40 and match?({:ok, _}, Base.decode16(ref, case: :lower))
  end

  defp run(git, args) do
    # Reading a partial clone must never cause a fetch.
    env = [{"GIT_NO_LAZY_FETCH", "1"}, {"GIT_ALLOW_PROTOCOL", ""}]

    case System.cmd(git, args, stderr_to_stdout: true, env: env) do
      {output, 0} -> String.trim_trailing(output, "\n")
      _ -> nil
    end
  rescue
    ErlangError -> nil
  end

  defp same_repo?({host, project}, origin) do
    origin = String.replace_prefix(origin, "git@#{host}:", "ssh://git@#{host}/")

    case URI.parse(origin) do
      %URI{scheme: scheme, host: ^host, path: "/" <> path, port: port}
      when {scheme, port} in [{"https", 443}, {"ssh", nil}, {"ssh", 22}] ->
        path = path |> String.trim_trailing("/") |> String.replace_suffix(".git", "")

        path == project or
          (host == "github.com" and String.downcase(path) == String.downcase(project))

      _ ->
        false
    end
  end

  defp current_ref?(_, ref, sha) when ref in [nil, "HEAD", sha], do: true
  defp current_ref?(_, "-" <> _, _), do: false

  defp current_ref?(git, ref, sha) do
    not String.contains?(ref, <<0>>) and
      run(git, ["rev-parse", "--verify", ref <> "^{commit}"]) == sha
  end

  defp tree(data) do
    for entry <- :binary.split(data, <<0>>, [:global, :trim]),
        [info, path] <- [:binary.split(entry, "\t")],
        [mode, _, hash] <- [:binary.split(info, " ", [:global])],
        into: %{} do
      {path, {mode, hash}}
    end
  end

  # A package can copy a repository-level README into its build directory.
  # Accept that base only if the project doesn't have its own tracked copy.
  defp document_bases(files, tree, prefix) do
    for file <- files,
        prefix != "",
        not String.contains?(file, "/"),
        not Map.has_key?(tree, prefix <> file),
        Map.has_key?(tree, file),
        String.downcase(Path.extname(file)) in [".md", ".markdown"],
        into: %{},
        do: {file, ""}
  end

  defp matches?(file, tree, base) do
    case {File.lstat(file), tree[base <> file]} do
      {{:ok, %{type: :directory}}, _} ->
        true

      {{:ok, %{type: :regular, size: size}}, {mode, hash}} when mode in ["100644", "100755"] ->
        case File.read(file) do
          {:ok, bytes} ->
            digest = :crypto.hash(:sha, ["blob ", Integer.to_string(size), 0, bytes])
            Base.encode16(digest, case: :lower) == hash

          _ ->
            false
        end

      _ ->
        false
    end
  end
end
