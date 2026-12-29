module Views.Game.ChoosingAnswers

open Shared
open Hubs
open Sutil
open Sutil.CoreElements

let fullAnswer (cardToFill: CardToFill) (selectedCards: AnswerCard option array) =
    cardToFill.Parts
    |> Array.fold
        (fun (answerIdx, html) part ->
            match part with
            | Some text ->
                answerIdx, Html.text text::html

            | None ->
                let newElement =
                    selectedCards
                    |> Array.tryItem answerIdx
                    |> Option.bind id
                    |> function
                        | Some card -> Html.u card.Text
                        | None -> Html.text "_____"

                answerIdx+1, newElement::html
        )
        (0, [])
    |> snd
    |> List.rev
    |> Html.p


let questionMasterView plateau (room: Room) =
    fragment [
        Html.h1 "You are the question master!"

        // Display the card to fill
        Html.divc "card-to-fill" [
            plateau.CardToFill.Parts
            |> Array.map (function
                | Some t -> text t
                | None -> text "_____"
            )
            |> Html.p
        ]

        // Display the player states
        room.Players.Value
        |> Map.toSeq
        |> Seq.map (fun (player, name) ->
            if player = plateau.QuestionMaster then Html.none else

            Html.div [
                Attr.className "playerReadyCard"
                Html.div [
                    Attr.className "playerCard"
                    text name
                ]
                if plateau.Answers |> Map.containsKey player then
                    text "Chose"
                else
                    text "Not ready"
            ]
        )
        |> Html.main
        |> List.singleton
        |> Html.section
    ]

let notQuestionMasterView playerId plateau (gameServer: GameServer) =
    let holeCount = plateau.CardToFill.HoleCount
    let answered = Store.make false

    // Card selection management
    let selectedCards = Store.make (Array.create holeCount None)
    let mutable i = 0
    let selectCard card _ =
        if Store.get answered then () else
        let idx =
            selectedCards.Value
            |> Array.tryFindIndex Option.isNone
            |> Option.defaultWith (fun () ->
                let idx = i
                i <- (i+1) % holeCount
                idx
            )

        selectedCards.Value[idx] <- Some card

        Store.modify Array.copy selectedCards // Copy array otherwise it does not update

    // Validate answer
    let validateAnswer _ =
        let rec getAnswer i acc =
            match Array.tryItem i selectedCards.Value with
            | None -> acc |> List.rev |> List.toArray |> Some
            | Some None -> None
            | Some (Some answer) -> getAnswer (i+1) (answer::acc)

        match getAnswer 0 [] with
        | None -> Store.set answered false // Not all holes have been filled
        | Some answers ->
            gameServer.SelectAnswer answers
            |> Promise.map (Store.set answered)
            |> Promise.start

    let validateAnswerVisible =
        (selectedCards, answered)
        ||> Store.map2 (fun selectedCards answered ->
            not answered
            &&
            selectedCards // All holes filled
            |> Array.contains None
            |> not
        )

    fragment [
        disposeOnUnmount [ selectedCards; answered ]
        Html.h1 "Fill the blanks!"

        Bind.el (selectedCards, fullAnswer plateau.CardToFill)
        |> List.singleton
        |> Html.divc "card-to-fill"

        Html.div [
            Attr.className "handContainer"
            Html.div [
                Attr.className "hand"
                yield! (plateau.Cards[playerId]
                |> List.map (fun card ->
                    Html.button [
                        Attr.className "card"
                        text card.Text
                        onClick (selectCard card) [ PreventDefault ]
                    ]
                    |> Html.listItem))
            ]
        ]
        Html.section [
            Html.div [
                Html.hr []
                Html.button [
                    text "Validate answer"
                    onClick validateAnswer []
                ]
            ]
            |> Bind.visibility validateAnswerVisible
        ]
    ]

let view
    playerId
    (plateau: Plateau)
    (room: Room)
    (gameServer: GameServer)
    =
    if playerId = plateau.QuestionMaster then
        questionMasterView plateau room
    else
        notQuestionMasterView playerId plateau gameServer
