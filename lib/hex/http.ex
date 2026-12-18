defmodule Hex.HTTP do
  @moduledoc false

  @behaviour :mix_hex_http

  @request_timeout 15_000
  @request_redirects 3
  @request_retries 2
  @chunk_size 10_000

  # Limits the decompressed body of gzip-encoded responses to requests without
  # :max_body_size, such as API requests, whose bodies aren't limited otherwise.
  # A page of 100 search results is about 18 MB under hex.pm's metadata limits.
  @max_decompressed_size 64 * 1024 * 1024

  @request_opts [sync: false, stream: {:self, :once}, body_format: :binary]

  @spec config() :: :mix_hex_core.config()
  def config do
    %{
      :mix_hex_core.default_config()
      | http_adapter: {__MODULE__, %{}}
    }
  end

  # Keep old signatures for backward compatibility
  def request(method, url, headers, body) do
    request(method, url, headers, body, %{})
  end

  def request(method, url, headers, body, opts) when is_list(opts) do
    adapter_config = Keyword.get(opts, :adapter_config, %{})
    request(method, url, headers, body, adapter_config)
  end

  # The :max_body_size adapter config limits the body of 200 responses, the
  # body of other responses when httpc supports it, and the decompressed body
  # of gzip-encoded responses. Without it the body isn't limited, and the
  # decompressed body is limited to @max_decompressed_size.
  @impl :mix_hex_http
  def request(method, url, headers, body, adapter_config) when is_map(adapter_config) do
    {method, url, request, http_opts, timeout, profile} =
      prepare_request(method, url, headers, body, adapter_config)

    max_body_size = adapter_config[:max_body_size]
    request_opts = request_opts(max_body_size)

    Hex.Shell.debug("Hex.HTTP.request(#{inspect(method)}, #{inspect(url)})")

    result =
      retry(method, request, http_opts, @request_retries, profile, fn request, http_opts ->
        redirect(method, request, http_opts, @request_redirects, fn method, request, http_opts ->
          timeout(request, http_opts, timeout, fn request, http_opts ->
            :httpc.request(method, request, http_opts, request_opts, profile)
            |> receive_response(profile, :memory, max_body_size)
            |> handle_response(method, url, max_body_size)
          end)
        end)
      end)

    # Convert to hex_core expected format
    case result do
      {:ok, status, headers, body} ->
        # Convert headers to map with binary keys/values for hex_core
        headers = Map.new(headers, fn {k, v} -> {to_string(k), to_string(v)} end)
        {:ok, {status, headers, body}}

      {:error, reason} ->
        {:error, reason}
    end
  end

  @impl :mix_hex_http
  def request_to_file(method, url, headers, body, filename, adapter_config)
      when is_map(adapter_config) do
    {method, url, request, http_opts, timeout, profile} =
      prepare_request(method, url, headers, body, adapter_config)

    max_body_size = adapter_config[:max_body_size]
    request_opts = request_opts(max_body_size)

    Hex.Shell.debug("Hex.HTTP.request_to_file(#{inspect(method)}, #{inspect(url)})")

    result =
      retry(method, request, http_opts, @request_retries, profile, fn request, http_opts ->
        redirect(method, request, http_opts, @request_redirects, fn method, request, http_opts ->
          timeout(request, http_opts, timeout, fn request, http_opts ->
            :httpc.request(method, request, http_opts, request_opts, profile)
            |> receive_response(profile, {:file, filename}, max_body_size)
            |> handle_response_to_file(method, url)
          end)
        end)
      end)

    # Convert to hex_core expected format
    case result do
      {:ok, status, headers} ->
        # Convert headers to map with binary keys/values for hex_core
        headers = Map.new(headers, fn {k, v} -> {to_string(k), to_string(v)} end)
        {:ok, {status, headers}}

      {:error, reason} ->
        # The request task removes a partial file itself, unless the timeout
        # killed it first
        File.rm(filename)
        {:error, reason}
    end
  end

  defp prepare_request(method, url, headers, body, adapter_config) do
    # Convert method to atom if it's not already
    method = if is_binary(method), do: String.to_atom(method), else: method
    # Convert URL to string if it's binary
    url = if is_binary(url), do: url, else: to_string(url)

    # Convert headers from map to our format
    headers = if is_map(headers), do: headers, else: Map.new(headers)

    headers = add_basic_auth_via_netrc(headers, url)

    timeout =
      adapter_config[:timeout] ||
        Hex.State.fetch!(:http_timeout, fn val -> if is_integer(val), do: val * 1000 end) ||
        @request_timeout

    # Handle progress callback for uploads
    progress_callback = Map.get(adapter_config, :progress_callback)
    {body, extra_headers} = wrap_body_with_progress(body, progress_callback)
    headers = Map.merge(headers, extra_headers)

    # Work around httpc bug: disable connection reuse when using Expect: 100-continue
    # httpc doesn't properly handle connection state when receiving final status (401)
    # instead of 100 Continue response
    headers =
      if headers["expect"] == "100-continue" do
        Map.put(headers, "connection", "close")
      else
        headers
      end

    http_opts = build_http_opts(url, timeout)
    request = build_request(url, headers, body)
    profile = Hex.State.fetch!(:httpc_profile)

    {method, url, request, http_opts, timeout, profile}
  end

  # httpc reads the body of the responses it doesn't stream whole. Its
  # max_body_size request option limits them, but only when they have a
  # Content-Length or are chunked. The option was added in inets 9.3.2.7,
  # 9.6.2.3, 9.7.2 and 9.8, and earlier versions log options they don't know
  defp request_opts(max_body_size) do
    if max_body_size && httpc_max_body_size?() do
      [{:max_body_size, max_body_size} | @request_opts]
    else
      @request_opts
    end
  end

  def httpc_max_body_size?(vsn \\ Application.spec(:inets, :vsn)) do
    version = vsn |> List.to_string() |> String.split(".") |> Enum.map(&String.to_integer/1)

    case version do
      [major | _] when major > 9 -> true
      [9, minor | _] when minor >= 8 -> true
      [9, 7 | _] -> version >= [9, 7, 2]
      [9, 6 | _] -> version >= [9, 6, 2, 3]
      [9, 3 | _] -> version >= [9, 3, 2, 7]
      _ -> false
    end
  end

  defp handle_response_to_file({:ok, {{_version, code, _reason}, headers, _body}}, method, url) do
    Hex.Shell.debug("Hex.HTTP.request_to_file(#{inspect(method)}, #{inspect(url)}) => #{code}")
    headers = Map.new(headers, &decode_header/1)
    handle_hex_message(headers["x-hex-message"])
    {:ok, code, headers}
  end

  defp handle_response_to_file({:error, term}, method, url) do
    Hex.Shell.debug(
      "Hex.HTTP.request_to_file(#{inspect(method)}, #{inspect(url)}) => #{inspect(term, limit: :infinity, pretty: true)}"
    )

    {:error, term}
  end

  # httpc streams the body of 200 and 206 responses to the caller and sends
  # other responses whole. Hex doesn't send range requests, so a streamed
  # response is a 200. httpc sends the next chunk only when asked with
  # :httpc.stream_next/1, so at most one chunk is waiting at a time, and the
  # request is cancelled once the body exceeds max_body_size.
  defp receive_response({:ok, request_id}, profile, sink, max_body_size) do
    receive do
      {:http, {^request_id, :stream_start, _headers, pid}} ->
        case open_sink(sink) do
          {:ok, sink} ->
            :ok = :httpc.stream_next(pid)
            receive_stream(request_id, pid, profile, sink, 0, max_body_size)

          {:error, reason} ->
            :httpc.cancel_request(request_id, profile)
            {:error, reason}
        end

      {:http, {^request_id, {:error, reason}}} ->
        {:error, request_error(reason)}

      {:http, {^request_id, {status_line, headers, body}}} ->
        {:ok, {status_line, headers, body}}
    end
  end

  defp receive_response({:error, reason}, _profile, _sink, _max_body_size) do
    {:error, reason}
  end

  defp receive_stream(request_id, pid, profile, sink, size, max_body_size) do
    receive do
      {:http, {^request_id, :stream, chunk}} ->
        size = size + byte_size(chunk)

        with :ok <- check_body_size(size, max_body_size),
             {:ok, sink} <- write_sink(sink, chunk) do
          :ok = :httpc.stream_next(pid)
          receive_stream(request_id, pid, profile, sink, size, max_body_size)
        else
          {:error, reason} ->
            :httpc.cancel_request(request_id, profile)
            discard_sink(sink)
            {:error, reason}
        end

      {:http, {^request_id, :stream_end, headers}} ->
        case close_sink(sink) do
          {:ok, body} ->
            {:ok, {{~c"HTTP/1.1", 200, ~c"OK"}, headers, body}}

          {:error, reason} ->
            discard_sink(sink)
            {:error, reason}
        end

      {:http, {^request_id, {:error, reason}}} ->
        discard_sink(sink)
        {:error, request_error(reason)}
    end
  end

  # Errors for responses that exceed httpc's max_body_size or max_header_size
  defp request_error({:body_too_long, _max}), do: :body_too_big
  defp request_error({:header_too_long, _max}), do: :header_too_big
  defp request_error(reason), do: reason

  defp check_body_size(size, max_body_size)
       when is_integer(max_body_size) and size > max_body_size,
       do: {:error, :body_too_big}

  defp check_body_size(_size, _max_body_size), do: :ok

  defp open_sink(:memory), do: {:ok, {:memory, []}}

  defp open_sink({:file, filename}) do
    case File.open(filename, [:write, :raw, :binary]) do
      {:ok, device} -> {:ok, {:file, filename, device}}
      {:error, reason} -> {:error, reason}
    end
  end

  defp write_sink({:memory, body}, chunk), do: {:ok, {:memory, [body | chunk]}}

  defp write_sink({:file, _filename, device} = sink, chunk) do
    case :file.write(device, chunk) do
      :ok -> {:ok, sink}
      {:error, reason} -> {:error, reason}
    end
  end

  defp close_sink({:memory, body}), do: {:ok, IO.iodata_to_binary(body)}

  defp close_sink({:file, _filename, device}) do
    case File.close(device) do
      :ok -> {:ok, nil}
      {:error, reason} -> {:error, reason}
    end
  end

  defp discard_sink({:memory, _body}), do: :ok

  defp discard_sink({:file, filename, device}) do
    File.close(device)
    File.rm(filename)
  end

  defp fallback(:inet), do: :inet6
  defp fallback(:inet6), do: :inet

  defp build_http_opts(url, timeout) do
    [
      relaxed: true,
      timeout: timeout,
      ssl: Hex.HTTP.SSL.ssl_opts(url),
      autoredirect: false
    ] ++ proxy_config(url)
  end

  defp build_request(url, headers, body) do
    url = String.to_charlist(url)
    headers = Enum.map(headers, &encode_header/1)

    case body do
      {content_type, body} ->
        # content_type might already be a charlist from hex_core
        content_type =
          if is_binary(content_type) do
            String.to_charlist(content_type)
          else
            content_type
          end

        {url, headers, content_type, body}

      nil ->
        {url, headers}

      :undefined ->
        {url, headers}
    end
  end

  defp encode_header({name, value}) do
    {String.to_charlist(name), String.to_charlist(value)}
  end

  defp retry(:get, request, http_opts, times, profile, fun) do
    result =
      case fun.(request, http_opts) do
        {:http_error, _, _} = error ->
          {:retry, error}

        {:error, :socket_closed_remotely} = error ->
          {:retry, error}

        {:error, :timeout} = error ->
          {:retry, error}

        {:error, {:failed_connect, [{:to_address, to_addr}, {inet, inet_l, reason}]}}
        when inet in [:inet, :inet6] and
               reason in [:ehostunreach, :enetunreach, :eprotonosupport, :nxdomain] ->
          :httpc.set_options([ipfamily: fallback(inet)], profile)
          {:retry, {:error, {:failed_connect, [{:to_address, to_addr}, {inet, inet_l, reason}]}}}

        other ->
          {:noretry, other}
      end

    case result do
      {:retry, _} when times > 0 ->
        retry(:get, request, http_opts, times - 1, profile, fun)

      {_other, result} ->
        result
    end
  end

  defp retry(_method, request, http_opts, _times, _profile, fun), do: fun.(request, http_opts)

  defp redirect(method, request, http_opts, times, fun) do
    case fun.(method, request, http_opts) do
      {:ok, code, headers, body} ->
        case handle_redirect(code, headers) do
          {:ok, location} when times > 0 ->
            do_redirect(method, code, request, http_opts, location, times, fun)

          {:ok, _location} ->
            Mix.raise("Too many redirects")

          :error ->
            {:ok, code, headers, body}
        end

      {:ok, code, headers} ->
        case handle_redirect(code, headers) do
          {:ok, location} when times > 0 ->
            do_redirect(method, code, request, http_opts, location, times, fun)

          {:ok, _location} ->
            Mix.raise("Too many redirects")

          :error ->
            {:ok, code, headers}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp do_redirect(method, code, request, http_opts, location, times, fun) do
    ssl_opts = Hex.HTTP.SSL.ssl_opts(to_string(location))
    http_opts = Keyword.put(http_opts, :ssl, ssl_opts)
    {method, request} = redirect_method(method, code, request)

    redirect(method, update_request(request, location), http_opts, times - 1, fun)
  end

  # A POST is redirected as a GET without content on 301 and 302, and so is
  # any method other than GET and HEAD on 303
  defp redirect_method(:post, code, request) when code in [301, 302] do
    {:get, drop_content(request)}
  end

  defp redirect_method(method, 303, request) when method not in [:get, :head] do
    {:get, drop_content(request)}
  end

  defp redirect_method(method, _code, request) do
    {method, request}
  end

  defp drop_content({url, headers, _content_type, _body}) do
    drop_content({url, headers})
  end

  defp drop_content({url, headers}) do
    headers =
      Enum.reject(headers, fn {name, _value} ->
        String.downcase(to_string(name)) in ["content-length", "expect"]
      end)

    {url, headers}
  end

  defp handle_redirect(code, headers)
       when code in [301, 302, 303, 307, 308] do
    if location = headers["location"] do
      {:ok, location}
    else
      :error
    end
  end

  defp handle_redirect(_, _) do
    :error
  end

  defp update_request({url, headers, content_type, body}, new_url) do
    {new_url, redirect_headers(headers, url, new_url), content_type, body}
  end

  defp update_request({url, headers}, new_url) do
    {new_url, redirect_headers(headers, url, new_url)}
  end

  # Credentials are only sent to the scheme, host and port they were given for
  defp redirect_headers(headers, url, new_url) do
    if origin(url) == origin(new_url) do
      headers
    else
      Enum.reject(headers, fn {name, _value} ->
        String.downcase(to_string(name)) in ["authorization", "x-hex-otp"]
      end)
    end
  end

  defp origin(url) do
    uri = URI.parse(to_string(url))
    {uri.scheme, uri.host && String.downcase(uri.host), uri.port}
  end

  defp timeout(request, http_opts, timeout, fun) do
    Task.async(fn -> fun.(request, http_opts) end)
    |> task_await(:timeout, timeout)
  end

  defp task_await(%Task{ref: ref, pid: pid} = task, reason, timeout) do
    receive do
      {^ref, result} ->
        Process.demonitor(ref, [:flush])
        result

      {:DOWN, ^ref, _, _, _reason} ->
        {:error, :timeout}
    after
      timeout ->
        Process.unlink(pid)
        Process.exit(pid, reason)
        task_await(task, :kill, timeout)
    end
  end

  defp handle_response(
         {:ok, {{_version, code, _reason}, headers, body}},
         method,
         url,
         max_body_size
       ) do
    Hex.Shell.debug("Hex.HTTP.request(#{inspect(method)}, #{inspect(url)}) => #{code}")

    headers = Map.new(headers, &decode_header/1)
    handle_hex_message(headers["x-hex-message"])

    case unzip(body, headers, max_body_size) do
      {:ok, body} -> {:ok, code, headers, body}
      {:error, reason} -> {:error, reason}
    end
  end

  defp handle_response({:error, term}, method, url, _max_body_size) do
    Hex.Shell.debug(
      "Hex.HTTP.request(#{inspect(method)}, #{inspect(url)}) => #{inspect(term, limit: :infinity, pretty: true)}"
    )

    {:error, term}
  end

  defp decode_header({name, value}) do
    {List.to_string(name), List.to_string(value)}
  end

  defp unzip(body, headers, max_body_size) do
    content_encoding = headers["content-encoding"] || ""

    if String.contains?(content_encoding, "gzip") do
      gunzip(body, max_body_size || @max_decompressed_size)
    else
      {:ok, body}
    end
  end

  # Decompresses incrementally and stops once the output exceeds max_body_size.
  # :zlib.safeInflate/2 returns at the end of every gzip member, so the output
  # is appended to a binary instead of kept in a list with an element per call
  defp gunzip(body, max_body_size) do
    z = :zlib.open()

    try do
      :ok = :zlib.inflateInit(z, 31, :reset)
      inflate(z, :zlib.safeInflate(z, body), max_body_size, <<>>)
    after
      :zlib.close(z)
    end
  end

  defp inflate(z, {status, output}, max_body_size, acc) do
    acc = <<acc::binary, IO.iodata_to_binary(output)::binary>>

    case check_body_size(byte_size(acc), max_body_size) do
      :ok when status == :continue ->
        inflate(z, :zlib.safeInflate(z, []), max_body_size, acc)

      :ok when status == :finished ->
        # Raises data_error when the body ends before the gzip stream does
        :zlib.inflateEnd(z)
        {:ok, acc}

      {:error, reason} ->
        {:error, reason}
    end
  end

  def proxy_config(url) do
    {http_proxy, https_proxy} = proxy_setup()
    proxy_auth(URI.parse(url), http_proxy, https_proxy)
  end

  defp proxy_setup do
    no_proxy = no_proxy()
    http_proxy = (proxy = Hex.State.fetch!(:http_proxy)) && proxy(:http, proxy, no_proxy)
    https_proxy = (proxy = Hex.State.fetch!(:https_proxy)) && proxy(:https, proxy, no_proxy)
    {http_proxy, https_proxy}
  end

  defp proxy(scheme, proxy, no_proxy) do
    uri = URI.parse(proxy)

    if uri.host && uri.port do
      host = String.to_charlist(uri.host)
      :httpc.set_options([{proxy_scheme(scheme), {{host, uri.port}, no_proxy}}], :hex)
    end

    uri
  end

  defp proxy_scheme(scheme) do
    case scheme do
      :http -> :proxy
      :https -> :https_proxy
    end
  end

  defp proxy_auth(%URI{scheme: "http"}, http_proxy, _https_proxy) do
    proxy_auth(http_proxy)
  end

  defp proxy_auth(%URI{scheme: "https"}, _http_proxy, https_proxy) do
    proxy_auth(https_proxy)
  end

  defp proxy_auth(nil) do
    []
  end

  defp proxy_auth(%URI{userinfo: nil}) do
    []
  end

  defp proxy_auth(%URI{userinfo: auth}) do
    destructure [user, pass], String.split(auth, ":", parts: 2)

    user = String.to_charlist(user)
    pass = String.to_charlist(pass || "")
    [proxy_auth: {user, pass}]
  end

  defp no_proxy() do
    (Hex.State.fetch!(:no_proxy) || "")
    |> String.split(",", trim: true)
    |> Enum.map(&String.trim/1)
    |> Enum.map(&normalize_no_proxy_domain_desc/1)
    |> Enum.map(&String.to_charlist/1)
  end

  defp normalize_no_proxy_domain_desc(<<".", rest::binary>>) do
    "*." <> rest
  end

  defp normalize_no_proxy_domain_desc(host) do
    host
  end

  def handle_hex_message(nil) do
    :ok
  end

  def handle_hex_message(header) do
    {message, level} = IO.iodata_to_binary(header) |> parse_hex_message
    message = Hex.Utils.escape_terminal(message)

    case level do
      "warn" -> Hex.Shell.info("API warning: " <> message)
      "fatal" -> Hex.Shell.error("API error: " <> message)
      _ -> :ok
    end
  end

  @space [?\s, ?\t]

  defp parse_hex_message(message) do
    {message, rest} = skip_ws(message) |> quoted
    level = skip_ws(rest) |> opt_level
    {message, level}
  end

  defp skip_ws(<<char, rest::binary>>) when char in @space, do: skip_ws(rest)
  defp skip_ws(rest), do: rest

  defp skip_trail_ws(<<char, rest::binary>>, str, ws) when char in @space do
    skip_trail_ws(rest, str, <<ws::binary, char>>)
  end

  defp skip_trail_ws(<<char, rest::binary>>, str, ws) do
    skip_trail_ws(rest, <<str::binary, ws::binary, char>>, "")
  end

  defp skip_trail_ws("", str, _ws) do
    str
  end

  defp quoted("\"" <> rest), do: do_quoted(rest, "")

  defp do_quoted("\"" <> rest, acc), do: {acc, rest}
  defp do_quoted(<<char, rest::binary>>, acc), do: do_quoted(rest, <<acc::binary, char>>)

  defp opt_level(";" <> rest), do: do_level(rest)
  defp opt_level(_), do: nil

  defp do_level(rest) do
    "level" <> rest = skip_ws(rest)
    "=" <> rest = skip_ws(rest)

    rest
    |> skip_ws()
    |> skip_trail_ws("", "")
  end

  defp add_basic_auth_via_netrc(%{"authorization" => _} = headers, _url), do: headers

  defp add_basic_auth_via_netrc(%{} = headers, url) do
    url = URI.parse(url)

    case Hex.Netrc.lookup(url.host) do
      {:ok, %{username: username, password: password}} ->
        base64 = :base64.encode_to_string("#{username}:#{password}")
        Map.put(headers, "authorization", "Basic #{base64}")

      _ ->
        headers
    end
  end

  defp wrap_body_with_progress(body, progress_callback) do
    case body do
      {content_type, binary_body}
      when is_binary(binary_body) and is_function(progress_callback, 1) ->
        total_size = byte_size(binary_body)

        body_fn = fn
          size when size < total_size ->
            new_size = min(size + @chunk_size, total_size)
            chunk = new_size - size
            progress_callback.(new_size)
            {:ok, :binary.part(binary_body, size, chunk), new_size}

          _size ->
            :eof
        end

        body_result = {content_type, {body_fn, 0}}
        headers = %{"content-length" => Integer.to_string(total_size)}
        {body_result, headers}

      _other ->
        {body, %{}}
    end
  end
end
