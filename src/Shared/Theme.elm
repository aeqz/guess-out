module Shared.Theme exposing
    ( Theme, list
    , invert
    , view
    )

{-|

@docs Theme, default, list

@docs invert

@docs view

-}

import Html as H exposing (Html)


type alias Theme =
    { color1 : String
    , color2 : String
    }


list : List Theme
list =
    [ { color1 = "#0f766e"
      , color2 = "#ccfbf1"
      }
    , { color1 = "#1e293b"
      , color2 = "#f1f5f9"
      }
    , { color1 = "#0e214c"
      , color2 = "#f6f64e"
      }
    , { color1 = "#6e1714"
      , color2 = "#e7f9e1"
      }
    , { color1 = "#7a11b1"
      , color2 = "hsl(220 50% 100%)"
      }
    ]



-- UPDATE


invert : Theme -> Theme
invert { color1, color2 } =
    { color1 = color2
    , color2 = color1
    }



-- VIEW


view : Theme -> Html msg
view { color1, color2 } =
    let
        css : String
        css =
            """
            :root {
                --color-1: {0};
                --color-2: {1};
            }
            """
                |> String.replace "{0}" color1
                |> String.replace "{1}" color2
    in
    H.node "style" [] [ H.text css ]
