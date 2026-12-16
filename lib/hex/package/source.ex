defmodule Hex.Package.Source do
  @moduledoc false

  @routes %{"github.com" => "blob", "gitlab.com" => "-/blob", "bitbucket.org" => "src"}
  @labels ["github", "gitlab", "bitbucket", "repository", "source", "source code"]

  def add(meta, config) do
    docs = docs_options(config[:docs])
    options = if url = config[:source_url], do: Keyword.put(docs, :source_url, url), else: docs

    case Keyword.fetch(options, :source_url_pattern) do
      :error ->
        url = options[:source_url] || from_links(meta[:links])
        configured_source(meta, url, options)

      {:ok, nil} ->
        meta

      {:ok, pattern} ->
        explicit(configured_source(meta, options[:source_url], options), pattern)
    end
  end

  defp configured_source(meta, url, options) do
    ref = options[:source_ref]
    directory = options[:source_directory]

    if is_binary(url) and valid_path?(ref) and valid_path?(directory) do
      root =
        case repository(url) do
          {host, project} ->
            "https://#{host}/#{project}"

          nil ->
            unless is_map_key(@routes, URI.parse(url).host), do: String.trim_trailing(url, "/")
        end

      if valid_url?(root), do: fields(meta, root, ref, directory), else: meta
    else
      meta
    end
  end

  defp explicit(meta, pattern) when is_binary(pattern) do
    pattern =
      pattern
      |> String.replace_suffix("#L%{line}", "")
      |> String.replace_suffix("#cl-%{line}", "")

    if valid_pattern?(pattern), do: Map.put(meta, :source_url_pattern, pattern), else: meta
  end

  defp explicit(meta, _), do: meta

  defp docs_options(options) when is_list(options), do: options

  defp docs_options(fun) when is_function(fun, 0) do
    options = fun.()
    if is_list(options), do: options, else: []
  rescue
    _ ->
      Hex.Shell.warn("Couldn't evaluate :docs, ignoring its source options")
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

  defp fields(meta, url, ref, directory) do
    meta = Map.put(meta, :source_url, url)
    meta = if ref, do: Map.put(meta, :source_ref, ref), else: meta
    if directory, do: Map.put(meta, :source_directory, directory), else: meta
  end

  defp valid_pattern?(pattern) when byte_size(pattern) <= 2048 do
    with [left, right] <- String.split(pattern, "%{path}"),
         %URI{host: host, path: path} when is_binary(path) <- URI.parse(pattern),
         true <- String.contains?(path, "%{path}"),
         true <- valid_placeholder?(host, left) do
      valid_url?(left <> "file" <> right)
    else
      _ -> false
    end
  end

  defp valid_pattern?(_), do: false

  defp valid_placeholder?(host, left) when is_map_key(@routes, host) do
    case String.split(left, "/#{@routes[host]}/", parts: 2) do
      [root, tail] -> is_nil(repository(root)) or String.contains?(tail, "/")
      _ -> true
    end
  end

  defp valid_placeholder?(_, _), do: true

  defp valid_url?(url) when is_binary(url) and byte_size(url) <= 2048 do
    with %{scheme: "https", host: host, path: "/" <> path} = uri when host != "" <-
           :uri_string.parse(url),
         false <-
           Map.has_key?(uri, :userinfo) or Map.has_key?(uri, :query) or
             Map.has_key?(uri, :fragment),
         [_ | escapes] <- String.split(path, "%"),
         true <- Enum.all?(escapes, &valid_escape?/1) do
      valid_path?(URI.decode(path))
    else
      _ -> false
    end
  end

  defp valid_url?(_), do: false

  defp valid_escape?(<<hex::binary-size(2), _::binary>>) do
    case Base.decode16(hex, case: :mixed) do
      {:ok, byte} -> byte != "/"
      :error -> false
    end
  end

  defp valid_escape?(_), do: false

  defp valid_path?(nil), do: true

  defp valid_path?(path) when is_binary(path) and byte_size(path) <= 4096 do
    String.valid?(path) and
      not Enum.any?(String.to_charlist(path), &(&1 < 32 or &1 in [127, ?\\])) and
      Enum.all?(String.split(path, "/"), &(&1 not in ["", ".", ".."]))
  end

  defp valid_path?(_), do: false
end
