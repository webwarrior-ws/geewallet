namespace GWallet.Backend

open System
open System.IO

type WatchWalletInfo =
    {
        UtxoCoinPublicKey: string
        EtherPublicAddress: string
    }

type FileRepresentation =
    {
        Name: string;
        Content: unit->string;
    }
    static member FromFile (file: FileInfo) =
        {
            Name = Path.GetFileName file.FullName
            Content = (fun _ -> File.ReadAllText file.FullName)
        }

type ConceptAccount =
    {
        Currency: Currency;
        FileRepresentation: FileRepresentation;
        ExtractPublicAddressFromConfigFileFunc: FileRepresentation->string;
    }

type AccountKind =
    | Normal
    | ReadOnly
    | Archived
    static member All() =
        seq {
            yield Normal
            yield ReadOnly
            yield Archived
        }

type IAccount =
    abstract member Currency: Currency with get
    abstract member PublicAddress: string with get

    // BIP352 silent payment address of this account, for receiving funds (only
    // supported for Bitcoin accounts, see GWallet.Backend.UtxoCoin.SilentPayments).
    // None means that silent payments are not supported for account or currency.
    abstract member SilentPaymentAddress: Option<string> with get

[<AbstractClass>]
type BaseAccount(currency: Currency, accountFile: FileRepresentation,
                 fromAccountFileToPublicAddress: FileRepresentation -> string) =
    member val AccountFile = accountFile with get

    abstract member Kind: AccountKind

    abstract member GetSilentPaymentAddress: unit -> Option<string>
    default __.GetSilentPaymentAddress(): Option<string> = None

    interface IAccount with
        member val Currency = currency with get
        member val PublicAddress =
            fromAccountFileToPublicAddress accountFile with get
        member self.SilentPaymentAddress = self.GetSilentPaymentAddress()


type NormalAccount(currency: Currency, accountFile: FileRepresentation,
                   fromAccountFileToPublicAddress: FileRepresentation -> string) =
    inherit BaseAccount(currency, accountFile, fromAccountFileToPublicAddress)

    member internal __.GetEncryptedPrivateKey() =
        accountFile.Content()

    override __.Kind = AccountKind.Normal

type ReadOnlyAccount(currency: Currency, accountFile: FileRepresentation,
                     fromAccountFileToPublicAddress: FileRepresentation -> string) =
    inherit BaseAccount(currency, accountFile, fromAccountFileToPublicAddress)

    override __.Kind = AccountKind.ReadOnly

type ArchivedAccount(currency: Currency, accountFile: FileRepresentation,
                     fromAccountFileToPublicAddress: FileRepresentation -> string) =
    inherit BaseAccount(currency, accountFile, fromAccountFileToPublicAddress)

    member internal __.GetUnencryptedPrivateKey() =
        accountFile.Content()

    override __.Kind = AccountKind.Archived
