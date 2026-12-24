namespace GWallet.Frontend.Maui

open Microsoft.Maui.Controls.Hosting
open Microsoft.Maui.Hosting
#if GTK4
open Microsoft.Maui.Platforms.Linux.Gtk4.Hosting
open Microsoft.Maui.Platforms.Linux.Gtk4.Essentials.Hosting
#endif
open ZXing.Net.Maui.Controls

type MauiProgram =
    static member CreateMauiApp() =
        MauiApp
            .CreateBuilder()
#if GTK4
            .UseMauiAppLinuxGtk4<App>()
            .AddLinuxGtk4Essentials()
#else
            .UseMauiApp<App>()
#endif
            .UseBarcodeReader()
            .ConfigureFonts(fun fonts ->
                fonts
                    .AddFont("OpenSans-Regular.ttf", "OpenSansRegular")
                    .AddFont("OpenSans-Semibold.ttf", "OpenSansSemibold")
                |> ignore
            )
            .Build()
