defmodule AdventOfCode2026Web.DayLive do
  use AdventOfCode2026Web, :live_view

  alias AdventOfCode2026.Day

  @impl true
  def mount(%{"day" => day_param}, _session, socket) do
    with {:ok, day} <- Day.parse_day(day_param),
         status when status != :locked <- Day.status(day) do
      input =
        case Day.file_input(day) do
          {:ok, input} -> input
          {:error, _reason} -> ""
        end

      {:ok,
       socket
       |> assign(day: day, module: Day.module(day), status: status)
       |> solve(input)}
    else
      _ ->
        {:ok,
         socket
         |> put_flash(:error, "Day #{day_param} is not available")
         |> push_navigate(to: ~p"/")}
    end
  end

  @impl true
  def handle_event("solve", %{"input" => input}, socket) do
    {:noreply, solve(socket, input)}
  end

  defp solve(socket, input) do
    socket = assign(socket, :form, to_form(%{"input" => input}))

    Enum.reduce(parts(socket.assigns.status), socket, fn part, socket ->
      socket = cancel_async(socket, part)

      if String.trim(input) == "" do
        assign(socket, part, nil)
      else
        module = socket.assigns.module

        assign_async(
          socket,
          part,
          fn -> {:ok, %{part => apply(module, part, [input])}} end,
          reset: true
        )
      end
    end)
  end

  defp parts(:two_stars), do: [:part1, :part2]
  defp parts(:one_star), do: [:part1]

  @impl true
  def render(assigns) do
    ~H"""
    <Layouts.app flash={@flash}>
      <.link navigate={~p"/"} class="link">&larr; All days</.link>
      <h1 class="text-2xl font-bold">Day {@day}</h1>

      <.form for={@form} id="input-form" phx-change="solve">
        <.input
          field={@form[:input]}
          type="textarea"
          label="Puzzle input"
          rows="10"
          phx-debounce="500"
        />
      </.form>

      <.answer label="Part 1" result={@part1} />
      <.answer :if={@status == :two_stars} label="Part 2" result={@part2} />
    </Layouts.app>
    """
  end

  attr :label, :string, required: true
  attr :result, Phoenix.LiveView.AsyncResult, default: nil

  defp answer(assigns) do
    ~H"""
    <div :if={@result}>
      <h2 class="font-semibold">{@label}</h2>
      <.async_result :let={answer} assign={@result}>
        <:loading>Solving...</:loading>
        <%!-- <:failed :let={reason}>Failed: {inspect(reason)}</:failed> --%>
        <%!-- <:failed>Solution crashed for given input</:failed> --%>
        <:failed :let={reason}>Solution crashed: {crash_message(reason)}</:failed>
        <code>{inspect(answer)}</code>
      </.async_result>
    </div>
    """
  end

  defp crash_message({:exit, {error, stacktrace}}) do
    :error |> Exception.normalize(error, stacktrace) |> Exception.message()
  end

  defp crash_message(_reason), do: "unknown error"
end
