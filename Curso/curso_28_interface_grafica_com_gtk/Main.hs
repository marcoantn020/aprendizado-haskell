import Graphics.UI.Gtk

main :: IO ()
main = do
        initGui
        windown <- windowNew
        widgetShowAll window
        mainGui