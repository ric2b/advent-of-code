defmodule AdventOfCode2026Web.IndexLive do
  use AdventOfCode2026Web, :live_view

  alias AdventOfCode2026.Day

  @impl true
  def mount(_params, _session, socket) do
    {:ok, assign(socket, :days, Day.all())}
  end

  @impl true
  def render(assigns) do
    ~H"""
    <Layouts.app flash={@flash}>
      <h1 class="text-2xl font-bold">Advent of Code 2026</h1>

      <ul class="grid grid-cols-3 gap-4 sm:grid-cols-4">
        <li :for={{day, status} <- @days}>
          <span :if={status == :locked} class="btn btn-disabled w-full">Day {day}</span>
          <.link :if={status != :locked} navigate={~p"/day/#{day}"} class="btn w-full">
            Day {day} <span class="text-warning">{stars(status)}</span>
          </.link>
        </li>
      </ul>
    </Layouts.app>
    """
  end

  defp stars(:one_star), do: "★"
  defp stars(:two_stars), do: "★★"
end
