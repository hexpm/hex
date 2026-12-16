defmodule Hex.Package.SourceTest do
  use HexTest.Case
  alias Hex.Package.Source

  @repo "https://github.com/acme/demo"
  @meta %{files: ["README.md"], links: %{"GitHub" => @repo}}

  test "explicit patterns take precedence and keep the configured subdirectory" do
    pattern = "https://github.com/rusterlium/rustler/blob/rustler-0.38.0/rustler_mix/%{path}"
    docs = fn -> [source_url_pattern: pattern <> "#L%{line}"] end
    meta = Source.add(@meta, source_url: @repo, docs: docs)
    assert meta.source_url_pattern == pattern
    refute Map.has_key?(meta, :source_paths)

    custom = "https://code.example.org/view/%{path}"
    assert Source.add(@meta, docs: [source_url_pattern: custom]).source_url_pattern == custom
  end

  test "unusable patterns don't break package builds or fall through to a different source" do
    for pattern <- [
          nil,
          fn _, _ -> "dynamic" end,
          "http://example.org/%{path}",
          "https://user:password@example.org/%{path}",
          "https://example.org/%{path}/%{line}",
          "https://example.org/%{path}/%{path}",
          "https://example.org/../%{path}",
          "https://example.org/%{path}?token=abc",
          @repo <> "/blob/%{path}",
          @repo <> "/blob/%{path}/file",
          @repo <> "/blob/main/" <> String.duplicate("a", 2048) <> "/%{path}"
        ] do
      assert Source.add(@meta, docs: [source_url_pattern: pattern]) == @meta
    end
  end

  test "keeps the configured repository when an ExDoc pattern cannot be serialized" do
    for pattern <- [fn _, _ -> "dynamic" end, "https://example.org/%{path}?plain=1"] do
      source =
        Source.add(@meta,
          source_url: @repo,
          docs: [source_ref: "v1", source_url_pattern: pattern]
        )

      assert source.source_url == @repo
      assert source.source_ref == "v1"
      refute Map.has_key?(source, :source_url_pattern)
    end

    assert Source.add(@meta, source_url: @repo, docs: [source_url_pattern: nil]) == @meta

    assert Source.add(@meta, source_url: nil, docs: [source_url: "https://example.org/demo"]).source_url ==
             "https://example.org/demo"
  end

  test "an unavailable docs dependency warns without leaking exception details" do
    assert Source.add(@meta, source_url: @repo, docs: fn -> raise "private details" end).source_url ==
             @repo

    output = shell_output()
    assert output =~ "Couldn't evaluate :docs, ignoring its source options"
    refute output =~ "private details"
  end

  test "the project URL takes precedence and preserves explicit refs" do
    docs = [source_url: "https://bitbucket.org/acme/lib", source_ref: "release/1"]

    assert %{source_url: "https://bitbucket.org/acme/lib", source_ref: "release/1"} =
             Source.add(@meta, docs: docs)

    root = Source.add(@meta, source_url: "https://gitlab.com/group/sub/lib.git/", docs: docs)
    assert root.source_url == "https://gitlab.com/group/sub/lib"
    assert root.source_ref == "release/1"
    refute Map.has_key?(root, :source_url_pattern)
    assert Source.add(@meta, []) == Map.put(@meta, :source_url, @repo)
    assert Source.add(@meta, source_url: docs[:source_url]).source_url == docs[:source_url]
  end

  test "only the project source URL overrides docs options" do
    docs = fn ->
      [
        source_url: "https://github.com/acme/other",
        source_ref: "release/1#tag",
        source_directory: "apps/demo"
      ]
    end

    meta =
      Source.add(@meta,
        source_url: @repo,
        source_ref: "ignored",
        source_directory: "other",
        source_url_pattern: "https://other.example/%{path}",
        docs: docs
      )

    assert meta.source_url == @repo
    assert meta.source_ref == "release/1#tag"
    assert meta.source_directory == "apps/demo"
    refute Map.has_key?(meta, :source_url_pattern)
    custom = "https://example.org/view/%{path}"

    meta =
      Source.add(@meta,
        source_url: "https://example.org/lib",
        docs: [source_url_pattern: custom, source_directory: "my lib", source_ref: "v2"]
      )

    assert meta.source_url == "https://example.org/lib"
    assert meta.source_ref == "v2"
    assert meta.source_directory == "my lib"
    assert meta.source_url_pattern == custom
  end

  test "skips invalid repository settings" do
    for url <- [
          @repo <> "/tree/master/grpc",
          "https://user:pass@github.com/acme/demo",
          "https://example.org/repo?secret",
          "https://example.org/../repo",
          "https://example.org/%2e%2e/repo",
          "https://example.org/a%2Fb",
          "https://example.org/a%5Cb",
          "https://example.org/repo%"
        ] do
      assert Source.add(@meta, source_url: url) == @meta
      assert Source.add(@meta, docs: [source_url: url]) == @meta
    end

    for {field, value} <- [
          source_ref: "../main",
          source_directory: "/absolute",
          source_directory: "a\\b"
        ] do
      assert Source.add(@meta, docs: [{field, value}]) == @meta
    end
  end

  test "explicit patterns preserve the configured branch and directory" do
    pattern = @repo <> "/blob/release/1/apps/demo/%{path}"
    docs = [source_ref: "release/1", source_directory: "apps/demo", source_url_pattern: pattern]

    for suffix <- ["", "/", ".git"] do
      meta = Source.add(@meta, source_url: @repo <> suffix, docs: docs)
      assert meta.source_url == @repo
      assert meta.source_ref == "release/1"
      assert meta.source_directory == "apps/demo"
      assert meta.source_url_pattern == pattern
    end
  end

  test "only an unambiguous repository link supplies the project root" do
    links = %{"Sponsor" => "https://github.com/sponsors/person", "Issues" => @repo <> "/issues"}
    meta = %{@meta | links: links}
    assert Source.add(meta, []) == meta
    meta = %{@meta | links: Map.merge(links, %{"Source" => @repo, "GitHub" => @repo <> ".git"})}
    assert Source.add(meta, []).source_url == @repo
    meta = %{@meta | links: Map.put(meta.links, "Repository", "https://github.com/acme/other")}
    assert Source.add(meta, []) == meta
  end
end
