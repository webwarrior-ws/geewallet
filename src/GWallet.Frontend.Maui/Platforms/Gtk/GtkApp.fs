namespace GWallet.Frontend.Maui

open Microsoft.Maui.Platforms.Linux.Gtk4.Platform

type GtkApp() =
    inherit GtkMauiApplication()

    override _.CreateMauiApp() = MauiProgram.CreateMauiApp()
