# a data frame is a table, and text as print() writes it

    Code
      cat(bundle$data[["text/html"]])
    Output
      <table class="dataframe">
      <caption>A data frame: 2 × 2</caption>
      <thead>
      <tr><th></th><th scope="col">x</th><th scope="col">y</th></tr>
      <tr><th></th><th scope="col">&lt;dbl&gt;</th><th scope="col">&lt;chr&gt;</th></tr>
      </thead>
      <tbody>
      <tr><th scope="row">1</th><td>1.5</td><td>a</td></tr>
      <tr><th scope="row">2</th><td>22.0</td><td>NA</td></tr>
      </tbody>
      </table>

# large data frames show their first and last rows and columns

    Code
      cat(html)
    Output
      <table class="dataframe">
      <caption>A data frame: 10 × 10</caption>
      <thead>
      <tr><th></th><th scope="col">V1</th><th scope="col">V2</th><th scope="col">⋯</th><th scope="col">V10</th></tr>
      <tr><th></th><th scope="col">&lt;int&gt;</th><th scope="col">&lt;int&gt;</th><th scope="col"></th><th scope="col">&lt;int&gt;</th></tr>
      </thead>
      <tbody>
      <tr><th scope="row">1</th><td>1</td><td>11</td><td>⋯</td><td>91</td></tr>
      <tr><th scope="row">2</th><td>2</td><td>12</td><td>⋯</td><td>92</td></tr>
      <tr><th scope="row">⋮</th><td>⋮</td><td>⋮</td><td>⋮</td><td>⋮</td></tr>
      <tr><th scope="row">9</th><td>9</td><td>19</td><td>⋯</td><td>99</td></tr>
      <tr><th scope="row">10</th><td>10</td><td>20</td><td>⋯</td><td>100</td></tr>
      </tbody>
      </table>

# a matrix is a table, with its type in the caption

    Code
      cat(bundle$data[["text/html"]])
    Output
      <table class="dataframe">
      <caption>A matrix: 2 × 2 of type dbl</caption>
      <thead>
      <tr><th></th><th scope="col">u</th><th scope="col">v</th></tr>
      </thead>
      <tbody>
      <tr><th scope="row">a</th><td>1.5</td><td>3.0</td></tr>
      <tr><th scope="row">b</th><td>2.0</td><td>4.0</td></tr>
      </tbody>
      </table>

# tibbles are formatted with pillar, as they print

    Code
      cat(html)
    Output
      <table class="dataframe">
      <caption>A tibble: 3 × 3</caption>
      <thead>
      <tr><th scope="col">a</th><th scope="col">b</th><th scope="col">l</th></tr>
      <tr><th scope="col">&lt;dbl&gt;</th><th scope="col">&lt;chr&gt;</th><th scope="col">&lt;list&gt;</th></tr>
      </thead>
      <tbody>
      <tr><td>1.23</td><td>x</td><td>&lt;int [3]&gt;</td></tr>
      <tr><td>-22.5</td><td>&lt;NA&gt;</td><td>&lt;chr [1]&gt;</td></tr>
      <tr><td>NA</td><td>zz</td><td>&lt;NULL&gt;</td></tr>
      </tbody>
      </table>

