namespace GWallet.Frontend.Maui

open Microsoft.Maui.Controls
open Microsoft.Maui.Controls.Xaml

type App() as this =
    inherit Application()

    do this.LoadFromXaml typeof<App> |> ignore<App>
#if GTK4
    // Set style here instead of Styles.xml because OnPlatform property doesn't recognize "Gtk" value
    do
        // Set padding for buttons to be consistent with other platforms as they have padding around buttons by default.
        let style = Style(typeof<Button>)
        style.Setters.Add(Button.PaddingProperty, 4.0)
        this.Resources.Add(style)

    override _.CreateWindow(_) =
        let width, height = FrontendHelpers.DefaultDesktopWindowSize
        Window(
            Initialization.LandingPage(),
            Title = GWallet.Backend.Config.AppName,
            Width = float width,
            Height = float height
        )
#else
    do this.MainPage <- Initialization.LandingPage()
#endif
