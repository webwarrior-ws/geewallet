namespace GWallet.Frontend.Maui

open System 
open Gtk 
open Microsoft.Maui 
open Microsoft.Maui.Graphics 
open Microsoft.Maui.Hosting
open Microsoft.Maui.Platforms.Linux.Gtk4.Platform

type GtkApp() = 
    inherit GtkMauiApplication()

    override _.CreateMauiApp() = MauiProgram.CreateMauiApp()
