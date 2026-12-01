defmodule AdventOfCode2026.Application do
  # See https://elixir.hexdocs.pm/Application.html
  # for more information on OTP Applications
  @moduledoc false

  use Application

  @impl true
  def start(_type, _args) do
    children = [
      AdventOfCode2026Web.Telemetry,
      {DNSCluster, query: Application.get_env(:advent_of_code_2026, :dns_cluster_query) || :ignore},
      {Phoenix.PubSub, name: AdventOfCode2026.PubSub},
      # Start a worker by calling: AdventOfCode2026.Worker.start_link(arg)
      # {AdventOfCode2026.Worker, arg},
      # Start to serve requests, typically the last entry
      AdventOfCode2026Web.Endpoint
    ]

    # See https://elixir.hexdocs.pm/Supervisor.html
    # for other strategies and supported options
    opts = [strategy: :one_for_one, name: AdventOfCode2026.Supervisor]
    Supervisor.start_link(children, opts)
  end

  # Tell Phoenix to update the endpoint configuration
  # whenever the application is updated.
  @impl true
  def config_change(changed, _new, removed) do
    AdventOfCode2026Web.Endpoint.config_change(changed, removed)
    :ok
  end
end
