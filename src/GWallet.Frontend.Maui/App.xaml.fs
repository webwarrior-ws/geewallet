namespace GWallet.Frontend.Maui

open Microsoft.Maui
open Microsoft.Maui.Controls
open Microsoft.Maui.Controls.Xaml
#if GTK4
open Microsoft.Maui.Platforms.Linux.Gtk4.Platform
open Microsoft.Maui.Hosting
#endif

type App() as this =
    inherit Application()

    do this.LoadFromXaml typeof<App> |> ignore<App>
#if GTK
    // Set style here instead of Styles.xml because OnPlatform property doesn't recognize "Gtk" value
    do
        // Set padding for buttons to be consistent with other platforms as they have padding around buttons by default.
        let style = Style(typeof<Button>)
        style.Setters.Add(Button.PaddingProperty, 4.0)
        this.Resources.Add(style)
#endif
#if !GTK4
    do this.MainPage <- Initialization.LandingPage()
#endif

#if GTK
    override _.CreateWindow(activationState) = 
#if !GTK4
        let window = base.CreateWindow(activationState)
        window.Created.Add(fun _ -> 
            let gtkWindow = GtkMauiApplication.Current.MainWindow
            gtkWindow.Resize FrontendHelpers.DefaultDesktopWindowSize
        )
        window.Title <- GWallet.Backend.Config.AppName
        window
#else
        ignore activationState
        Window(
            Initialization.LandingPage(),
            Title = GWallet.Backend.Config.AppName
        )
#endif
#endif
