defmodule Hex.Package.SourcePaths do
  @moduledoc false

  @documents ~w(readme changelog license security threatmodel support acknowledgments)
  @extensions [".md", ".markdown"]

  def entries(files, checkout) do
    paths =
      for doc <- documents(files),
          {:ok, text} <- [File.read(doc)],
          base = Map.get(checkout.bases, doc, checkout.prefix),
          target <- targets(text),
          path = destination(base, target, checkout.tree),
          type = type(checkout.tree[path]),
          type == "directory" or path != normalize(checkout.prefix <> target),
          uniq: true do
        [doc, target, path, type]
      end

    # JSON array delimiters, string quotes and commas, plus escaped quotes.
    size =
      1 + 14 * length(paths) +
        Enum.sum(
          for row <- paths,
              value <- row,
              do: byte_size(value) + length(:binary.matches(value, <<34>>))
        )

    if length(paths) <= 256 and size <= 16_384, do: Enum.sort(paths), else: []
  end

  # Some project READMEs include their own directory in a repository-relative
  # link. Prefer the normal relative path whenever it exists.
  defp destination(base, target, tree) do
    path = normalize(base <> target)
    if String.starts_with?(target, base) and not Map.has_key?(tree, path), do: target, else: path
  end

  defp type({"040000", _}), do: "directory"
  defp type({mode, _}) when mode in ["100644", "100755"], do: "file"
  defp type(_), do: nil

  defp documents(files) do
    for file <- files,
        not String.contains?(file, "/"),
        ext = String.downcase(Path.extname(file)),
        ext in @extensions,
        name = document_name(Path.rootname(file)),
        name in @documents do
      {name, ext != ".md", file}
    end
    |> Enum.sort()
    |> Enum.uniq_by(&elem(&1, 0))
    |> Enum.map(&elem(&1, 2))
  end

  defp document_name(name) do
    case String.downcase(name) do
      "acknowledgements" -> "acknowledgments"
      name when name in ["threat-model", "threat_model"] -> "threatmodel"
      name -> name
    end
  end

  # These are candidates, not a Markdown renderer. Only publish destinations
  # present in the selected tree, and only use them for matching rendered URLs.
  @markers ["](", "]:", "href=\"", "src=\"", "href='", "src='"]
  @delimiters [" ", "\t", "\r", "\n", ">", ")", "\"", "'"]

  defp targets(text) do
    [_ | candidates] = :binary.split(text, @markers, [:global])

    for candidate <- candidates,
        [url | _] =
          :binary.split(
            candidate |> String.trim_leading() |> String.trim_leading("<"),
            @delimiters
          ),
        not String.starts_with?(url, "//"),
        %URI{scheme: nil, path: path} <- [URI.parse(url)],
        decoded = decode(path),
        target = normalize(decoded),
        target != "",
        uniq: true,
        do: target
  end

  def decode(path) when is_binary(path) and byte_size(path) <= 2048 do
    [_ | escapes] = String.split(path, "%")

    if Enum.all?(escapes, &valid_escape?/1) do
      decoded = URI.decode(path)

      if String.valid?(decoded) and
           not Enum.any?(String.to_charlist(decoded), &(&1 < 32 or &1 in [127, ?\\])),
         do: decoded
    end
  end

  def decode(_), do: nil

  defp valid_escape?(<<hex::binary-size(2), _::binary>>) do
    case Base.decode16(hex, case: :mixed) do
      {:ok, byte} -> byte != "/"
      :error -> false
    end
  end

  defp valid_escape?(_), do: false

  defp normalize(path) do
    path
    |> String.split("/", trim: true)
    |> Enum.reduce([], fn
      ".", acc -> acc
      "..", [segment | rest] when segment != ".." -> rest
      segment, acc -> [segment | acc]
    end)
    |> Enum.reverse()
    |> Enum.join("/")
  end
end
