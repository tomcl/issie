module Notifications

//===============//
// Notifications //
//===============//

open Fulma
open Fulma.Extensions.Wikiki


open Fable.React

open DiagramStyle
open ModelType
open Sheet.SheetInterface

open Optics.Optic
open Optics.Operators

let setSimulationNotificationF n model = model |> set (notifications_ >-> fromSimulation_) (Some n)
let closeSimulationNotificationF n model = model |> set (notifications_ >-> fromSimulation_) None
let setFilesNotificationF n model = model |> set (notifications_ >-> fromFiles_) (Some n)
let closeFilesNotificationF n model = model |> set (notifications_ >-> fromFiles_) None
let setMemoryEditorNotificationF n model = model |> set (notifications_ >-> fromMemoryEditor_) (Some n)
let closeMemoryEditorNotificationF n model = model |> set (notifications_ >-> fromMemoryEditor_) None
let setPropertiesNotificationF n model = model |> set (notifications_ >-> fromProperties_) (Some n)
let closePropertiesNotificationF n model = model |> set (notifications_ >-> fromProperties_) None


/// A strip saying the simulator could not do what was asked, and why, for the top of a panel.
///
/// **Drawn where the student is already looking.** A simulator that could not start used to show
/// as an empty step panel or "0 waveforms selected", with the reason in a log - so this goes in
/// the panel the user is reading, not in a notification that can be dismissed or never noticed.
/// Not dismissable for the same reason: it is derived from the model on every render, and goes
/// when the state it describes does.
let simulatorProblemBanner (text: string) =
    div
        [ Fable.React.Props.Style
              [ Fable.React.Props.CSSProp.Background "#fde2e1"
                Fable.React.Props.CSSProp.Border "1px solid #e06666"
                Fable.React.Props.CSSProp.BorderRadius "4px"
                Fable.React.Props.CSSProp.Color "#7f1d1d"
                Fable.React.Props.CSSProp.Padding "6px 10px"
                Fable.React.Props.CSSProp.Margin "8px 0"
                Fable.React.Props.CSSProp.FontSize "13px"
                Fable.React.Props.CSSProp.UserSelect Fable.React.Props.UserSelectOptions.Text ] ]
        [ str text ]

/// A quiet line saying the simulator is working on something - the counterpart to the banner
/// above, for a wait that is not a problem and must not look like one.
let simulatorWaitingLine (text: string) =
    div
        [ Fable.React.Props.Style
              [ Fable.React.Props.CSSProp.Color "#7a7a7a"
                Fable.React.Props.CSSProp.FontSize "13px"
                Fable.React.Props.CSSProp.Margin "8px 0" ] ]
        [ str text ]

/// The simulator's state as one line for the top of a panel: why it failed, or that it is still
/// working, or nothing.
let simulatorStatusLine (failure: string option) (waiting: string option) =
    match failure, waiting with
    | Some reason, _ -> simulatorProblemBanner reason
    | None, Some text -> simulatorWaitingLine text
    | None, None -> div [] []

let errorNotification text closeMsg =
    fun dispatch ->
        let close = (fun _ -> dispatch closeMsg)
        Notification.notification [
            Notification.Color IsDanger
            Notification.Props [ notificationStyle ]
        ] [
            Delete.delete [ Delete.OnClick close ] []
            str text
        ]
let successNotification text closeMsg =
    fun dispatch ->
        let close = (fun _ -> dispatch closeMsg)
        Notification.notification [
            Notification.Color  Color.IsSuccess
            Notification.Props [ notificationStyle ]
        ] [
            Delete.delete [ Delete.OnClick close ] []
            str text
        ]

let errorPropsNotification text = errorNotification text ClosePropertiesNotification
let errorFilesNotification text  = errorNotification text CloseFilesNotification
let successSimulationNotification text = successNotification text CloseSimulationNotification
let successPropertiesNotification text = successNotification text ClosePropertiesNotification

let warningNotification text closeMsg =
    fun dispatch ->
        let close = (fun _ -> dispatch closeMsg)
        Notification.notification [
            Notification.Color IsWarning
            Notification.Props [ notificationStyle ]
        ] [
            Delete.delete [ Delete.OnClick close ] []
            str text
        ]

let warningPropsNotification text = warningNotification text ClosePropertiesNotification
let warningSimNotification text = warningNotification text CloseSimulationNotification

let displayAlertOnError (dispatch: Msg -> Unit) res =
    match res with
    | Error e -> 
        dispatch <| SetFilesNotification (errorFilesNotification e)
    | _ -> ()

let displayAlertOnErrorF res (model: Model) =
    match res with
    | Error e -> 
        setFilesNotificationF (errorFilesNotification e) model
    | _ -> model

let viewNotifications model dispatch =
    let sheetNotifications =
        match model.Sheet.GetNotifications with
        | Some msg -> Some <| errorNotification msg CloseDiagramNotification
        | None -> None
            
    [ //model.Notifications.FromDiagram
      sheetNotifications
      model.Notifications.FromSimulation
      model.Notifications.FromFiles
      model.Notifications.FromMemoryEditor
      model.Notifications.FromProperties ]
    |> List.tryPick id
    |> function
    | Some notification -> notification dispatch
    | None -> div [] []

