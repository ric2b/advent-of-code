defmodule AdventOfCode2026Web.ErrorHTMLTest do
  use AdventOfCode2026Web.ConnCase, async: true

  # Bring render_to_string/4 for testing custom views
  import Phoenix.Template, only: [render_to_string: 4]

  test "renders 404.html" do
    assert render_to_string(AdventOfCode2026Web.ErrorHTML, "404", "html", []) == "Not Found"
  end

  test "renders 500.html" do
    assert render_to_string(AdventOfCode2026Web.ErrorHTML, "500", "html", []) ==
             "Internal Server Error"
  end
end
