defmodule Hex.Package.Source do
  @moduledoc false

  alias Hex.Package.{Git, SourcePaths}

  @routes %{"github.com" => "blob", "gitlab.com" => "-/blob", "bitbucket.org" => "src"}
  @labels ["github", "gitlab", "bitbucket", "repository", "source", "source code"]

  def add(meta, config) do
    with docs when is_list(docs) <- docs_options(config[:docs]),
         {pattern, checkout} <- source(config, docs, meta) do
      meta = Map.put(meta, :source_url_pattern, pattern)

      case checkout && SourcePaths.entries(meta.files, checkout) do
        [_ | _] = paths -> Map.put(meta, :source_paths, paths)
        _ -> meta
      end
    else
      _ -> meta
    end
  end

  defp docs_options(nil), do: []
  defp docs_options(options) when is_list(options), do: options

  defp docs_options(fun) when is_function(fun, 0) do
    fun.()
  rescue
    _ ->
      Hex.Shell.warn("Couldn't evaluate :docs, skipping package source links")
      nil
  end

  defp docs_options(_), do: nil

  defp source(config, docs, meta) do
    case Keyword.fetch(docs, :source_url_pattern) do
      {:ok, pattern} when is_binary(pattern) ->
        pattern =
          pattern
          |> String.replace_suffix("#L%{line}", "")
          |> String.replace_suffix("#cl-%{line}", "")

        if valid_pattern?(pattern), do: explicit(pattern, meta.files)

      {:ok, _} ->
        nil

      :error ->
        url = config[:source_url] || docs[:source_url] || from_links(meta[:links])
        if is_binary(url), do: infer(url, docs[:source_ref], meta.files)
    end
  end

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

  defp infer(url, ref, files) when is_nil(ref) or is_binary(ref) do
    # A GitHub tree URL can include slashes in both its branch and its path.
    # Only use it when the checkout independently establishes the directory.
    {root, tree} =
      case String.split(url, "/", parts: 7) do
        ["https:", "", "github.com", owner, name, "tree", tree] ->
          {"https://github.com/#{owner}/#{name}", tree}

        _ ->
          {url, nil}
      end

    with {host, project} = repo <- repository(root),
         checkout = Git.checkout(repo, ref, files),
         true <- is_nil(tree) or matches_tree?(tree, checkout),
         ref when is_binary(ref) <-
           ref || (checkout && checkout.sha) || if(host != "bitbucket.org", do: "HEAD") do
      base = if checkout, do: encode(checkout.prefix), else: ""
      pattern("https://#{host}/#{project}/#{@routes[host]}/", ref, base, checkout)
    else
      _ -> nil
    end
  end

  defp infer(_, _, _), do: nil

  defp matches_tree?(tree, %{prefix: prefix}) when prefix != "" do
    String.ends_with?(String.trim_trailing(tree, "/") <> "/", "/" <> encode(prefix))
  end

  defp matches_tree?(_, _), do: false

  defp encode(path), do: URI.encode(path, &(&1 == ?/ or URI.char_unreserved?(&1)))

  defp explicit(pattern, files) do
    with host when is_map_key(@routes, host) <- URI.parse(pattern).host,
         route = "/#{@routes[host]}/",
         [root, tail] <- String.split(pattern, route, parts: 2),
         {^host, _} = repo <- repository(root),
         [ref, template] <- String.split(tail, "/", parts: 2) do
      if String.contains?(template, "%{path}") do
        case Git.checkout(repo, ref, files) do
          %{prefix: prefix} = checkout ->
            base = encode(prefix)

            if template == base <> "%{path}",
              do: pattern(root <> route, ref, base, checkout),
              else: {pattern, nil}

          nil ->
            {pattern, nil}
        end
      end
    else
      _ -> {pattern, nil}
    end
  end

  # Hex.pm needs an unambiguous end to the ref before it can apply
  # repository-relative paths. Only substitute a commit verified against
  # the configured ref and the files being packaged.
  defp pattern(root, ref, base, checkout) do
    verified = if checkout && checkout.sha, do: checkout
    ref = if verified && (base != "" or String.contains?(ref, "/")), do: verified.sha, else: ref
    pattern = root <> ref <> "/" <> base <> "%{path}"
    if valid_pattern?(pattern), do: {pattern, verified}
  end

  defp valid_pattern?(pattern) when byte_size(pattern) <= 2048 do
    with [left, right] <- String.split(pattern, "%{path}"),
         %{scheme: "https", host: host, path: "/" <> path} = uri when host != "" <-
           :uri_string.parse(left <> "file" <> right),
         false <-
           Map.has_key?(uri, :userinfo) or Map.has_key?(uri, :query) or
             Map.has_key?(uri, :fragment),
         true <- String.contains?(URI.parse(pattern).path || "", "%{path}") do
      decoded = SourcePaths.decode(path)
      is_binary(decoded) and not Enum.any?(String.split(decoded, "/"), &(&1 in ["", ".", ".."]))
    else
      _ -> false
    end
  end

  defp valid_pattern?(_), do: false
end
