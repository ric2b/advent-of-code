defmodule AdventOfCode2026Web.DayLiveTest do
  use AdventOfCode2026Web.ConnCase, async: true

  import Phoenix.LiveViewTest

  alias AdventOfCode2026.Day

  @example """
  57
  57
  55
  57
  76
  78
  57
  45
  43
  78
  43
  76
  43
  78
  57
  45
  57
  76
  43
  43
  76
  """

  test "solves both parts for the input file on load", %{conn: conn} do
    {:ok, view, _html} = live(conn, ~p"/day/1")

    html = render_async(view)
    assert html =~ "134626765"
    assert html =~ "220355787"
  end

  test "recalculates when the input changes", %{conn: conn} do
    {:ok, view, _html} = live(conn, ~p"/day/1")
    render_async(view)

    view
    |> form("#input-form", %{"input" => @example})
    |> render_change()

    html = render_async(view)
    assert html =~ "186276"
    assert html =~ "193050"
    refute html =~ "134626765"
  end

  test "redirects to the index for days that don't exist", %{conn: conn} do
    assert {:error, {:live_redirect, %{to: "/"}}} = live(conn, ~p"/day/13")
    assert {:error, {:live_redirect, %{to: "/"}}} = live(conn, ~p"/day/abc")
  end

  test "redirects to the index for locked days", %{conn: conn} do
    case Enum.find(Day.all(), fn {_day, status} -> status == :locked end) do
      nil -> :ok
      {day, _} -> assert {:error, {:live_redirect, %{to: "/"}}} = live(conn, ~p"/day/#{day}")
    end
  end
end
