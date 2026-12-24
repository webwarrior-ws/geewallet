namespace GWallet.Frontend.Maui

module Program =
    [<EntryPoint>]
    let main args =
        match args with
        | [||] ->
            let app = new GtkApp()
            app.Run args
            System.Environment.ExitCode
        | [| "--version" |] ->
            printfn
                "%s v%s"
                GWallet.Backend.Config.AppName
                GWallet.Backend.VersionHelper.CURRENT_VERSION
            0
        | _ ->
            failwith "Arguments not recognized"
