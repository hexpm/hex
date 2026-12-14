defmodule Hex.Package.Source do
  @moduledoc false

  alias Hex.Package.{Git, SourcePaths}

  @routes %{"github.com" => "blob", "gitlab.com" => "-/blob", "bitbucket.org" => "src"}
  @labels ["github", "gitlab", "bitbucket", "repository", "source", "source code"]

  @keys [:source_url, :source_ref, :source_directory, :source_url_pattern]

  def add(meta, config) do
    root = config |> Keyword.take(@keys) |> Enum.reject(&(&1 == {:source_url, nil}))
    options = Keyword.merge(docs_options(config[:docs]), root)

    case Keyword.fetch(options, :source_url_pattern) do
      :error ->
        url = options[:source_url] || from_links(meta[:links])
        add_repository(meta, url, options[:source_ref], options[:source_directory])

      {:ok, nil} ->
        meta

      {:ok, pattern} ->
        explicit(configured_source(meta, options), pattern, options)
    end
  end

  defp configured_source(meta, options) do
    url = options[:source_url]
    ref = options[:source_ref]
    directory = options[:source_directory]

    if is_binary(url) and valid_path?(ref) and valid_path?(directory) do
      root =
        case repository(url) do
          {host, project} -> "https://#{host}/#{project}"
          nil -> String.trim_trailing(url, "/")
        end

      if valid_url?(root), do: fields(meta, root, ref, directory), else: meta
    else
      meta
    end
  end

  defp explicit(meta, pattern, options) when is_binary(pattern) do
    pattern =
      pattern
      |> String.replace_suffix("#L%{line}", "")
      |> String.replace_suffix("#cl-%{line}", "")

    if valid_pattern?(pattern), do: add_pattern(meta, pattern, options), else: meta
  end

  defp explicit(meta, _, _), do: meta

  defp docs_options(options) when is_list(options), do: options

  defp docs_options(fun) when is_function(fun, 0) do
    options = fun.()
    if is_list(options), do: options, else: []
  rescue
    _ ->
      Hex.Shell.warn("Couldn't evaluate :docs, using project source options")
      []
  end

  defp docs_options(_), do: []

  defp from_links(links) do
    roots =
      for {label, url} when is_binary(label) <- links || %{},
          String.downcase(String.trim(label)) in @labels,
          {_, project} = repo <- [repository(url)],
          length(String.split(project, "/")) == 2,
          uniq: true,
          do: repo

    case roots do
      [{host, project}] -> "https://#{host}/#{project}"
      _ -> nil
    end
  end

  defp repository("https://" <> url) do
    case String.split(String.trim_trailing(url, "/"), "/") do
      [host, owner, name | rest] when is_map_key(@routes, host) ->
        parts = [owner, name | rest]

        if (rest == [] or host == "gitlab.com") and Enum.all?(parts, &component?/1) do
          {host, parts |> Enum.join("/") |> String.replace_suffix(".git", "")}
        end

      _ ->
        nil
    end
  end

  defp repository(_), do: nil

  defp component?(part) do
    part not in ["", ".", ".."] and
      Enum.all?(String.to_charlist(part), fn c ->
        c in ?a..?z or c in ?A..?Z or c in ?0..?9 or c in [?_, ?., ?-]
      end)
  end

  defp add_repository(meta, url, ref, directory) when is_binary(url) do
    # A GitHub tree URL can include slashes in both its branch and its path.
    # Only use it when the checkout independently establishes the directory.
    {root, tree} =
      case String.split(url, "/", parts: 7) do
        ["https:", "", "github.com", owner, name, "tree", tree] ->
          {"https://github.com/#{owner}/#{name}", tree}

        _ ->
          {String.trim_trailing(url, "/"), nil}
      end

    with true <- valid_url?(root) and valid_path?(ref) and valid_path?(directory),
         {host, project} = repo <- repository(root),
         checkout = Git.checkout(repo, ref, meta.files),
         true <- is_nil(tree) or matches_tree?(tree, checkout) do
      prefix =
        if checkout && checkout.prefix != "", do: String.trim_trailing(checkout.prefix, "/")

      directory = directory || prefix
      ref = ref || (checkout && checkout.sha)
      url = "https://#{host}/#{project}"

      if valid_path?(directory) and valid_url?(url) do
        meta = fields(meta, url, ref, directory)

        if checkout && checkout.sha && directory == prefix,
          do: add_paths(meta, checkout),
          else: meta
      else
        meta
      end
    else
      nil -> fields(meta, root, ref, directory)
      false -> meta
    end
  end

  defp add_repository(meta, _, _, _), do: meta

  defp fields(meta, url, ref, directory) do
    meta = Map.put(meta, :source_url, url)
    meta = if ref, do: Map.put(meta, :source_ref, ref), else: meta
    if directory, do: Map.put(meta, :source_directory, directory), else: meta
  end

  defp add_paths(meta, checkout) do
    case SourcePaths.entries(meta.files, checkout) do
      [] -> meta
      paths -> Map.put(meta, :source_paths, paths)
    end
  end

  defp matches_tree?(tree, %{prefix: prefix}) when prefix != "" do
    String.ends_with?(String.trim_trailing(tree, "/") <> "/", "/" <> encode(prefix))
  end

  defp matches_tree?(_, _), do: false

  defp encode(path), do: URI.encode(path, &(&1 == ?/ or URI.char_unreserved?(&1)))

  defp add_pattern(meta, pattern, options) do
    source = Map.put(meta, :source_url_pattern, pattern)

    with host when is_map_key(@routes, host) <- URI.parse(pattern).host,
         [root, tail] <- String.split(pattern, "/#{@routes[host]}/", parts: 2),
         {^host, _} = repo <- repository(root),
         [first, template] <- String.split(tail, "/", parts: 2) do
      if String.contains?(template, "%{path}") do
        revision = options[:source_ref] || URI.decode(first)
        verify_pattern(source, repo, root, revision, tail, options)
      else
        meta
      end
    else
      _ -> source
    end
  end

  # A pattern already contains the full path. Only attach repository-relative
  # mappings if the checkout confirms the exact ref and directory it names.
  defp verify_pattern(meta, repo, root, ref, tail, options) do
    with true <- is_nil(options[:source_url]) or meta[:source_url] == root,
         true <- valid_path?(ref) and String.starts_with?(tail, encode(ref) <> "/"),
         %{sha: sha, prefix: prefix} = checkout when is_binary(sha) <-
           Git.checkout(repo, ref, meta.files),
         true <- tail == encode(ref) <> "/" <> encode(prefix) <> "%{path}",
         directory = if(prefix != "", do: String.trim_trailing(prefix, "/")),
         true <- is_nil(options[:source_directory]) or options[:source_directory] == directory do
      meta |> fields(root, ref, directory) |> add_paths(checkout)
    else
      _ -> meta
    end
  end

  defp valid_pattern?(pattern) when byte_size(pattern) <= 2048 do
    with [left, right] <- String.split(pattern, "%{path}"),
         true <- String.contains?(URI.parse(pattern).path || "", "%{path}") do
      valid_url?(left <> "file" <> right)
    else
      _ -> false
    end
  end

  defp valid_pattern?(_), do: false

  defp valid_url?(url) when is_binary(url) and byte_size(url) <= 2048 do
    with %{scheme: "https", host: host, path: "/" <> path} = uri when host != "" <-
           :uri_string.parse(url),
         false <-
           Map.has_key?(uri, :userinfo) or Map.has_key?(uri, :query) or
             Map.has_key?(uri, :fragment),
         decoded when is_binary(decoded) <- SourcePaths.decode(path) do
      valid_path?(decoded)
    else
      _ -> false
    end
  end

  defp valid_url?(_), do: false

  defp valid_path?(nil), do: true

  defp valid_path?(path) when is_binary(path) and byte_size(path) <= 4096 do
    String.valid?(path) and
      not Enum.any?(String.to_charlist(path), &(&1 < 32 or &1 in [127, ?\\])) and
      Enum.all?(String.split(path, "/"), &(&1 not in ["", ".", ".."]))
  end

  defp valid_path?(_), do: false
end
