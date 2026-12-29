module Views.Game.ChoosingAnswers

open Shared
open Hubs
open Sutil
open Sutil.CoreElements

let htmlFullAnswer selectedSlot (cardToFill: CardToFill) (selectedCards: AnswerCard option array) =
    let selectSlot idx _ =
        idx |> Store.set selectedSlot

    cardToFill.Parts
    |> Array.fold (fun (answerIdx, html) part ->
        match part with
        | Some text -> answerIdx, Html.text text :: html
        | None ->
            let currentCard =
                selectedCards
                |> Array.tryItem answerIdx
                |> Option.bind id

            let buttonText =
                match currentCard with
                | None -> "_____"
                | Some card -> card.Text

            answerIdx + 1,
            Bind.el(selectedSlot, fun selected ->
                Html.button [
                    Attr.className (
                        if selected = answerIdx then
                            "answerButtonSelected"
                        else
                            "answerButton"
                    )
                    text buttonText
                    onClick (selectSlot answerIdx) [ PreventDefault ]
                ]
            ) :: html
    ) (0, [])
    |> snd
    |> List.rev
    |> Html.divc "answer"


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
    let selectedSlot = Store.make 0

    let selectCard card _ =
        if Store.get answered then () else
        if holeCount <= 0 then () else

        let idx = selectedSlot.Value

        selectedCards |> Store.modify (fun cards ->
            let updated = Array.copy cards // Copy array otherwise it does not update
            updated[idx] <- Some card
            updated
        )

        // Searches next available slot
        let nextEmpty =
            selectedCards.Value
            |> Array.tryFindIndex Option.isNone
            |> Option.defaultValue ((idx + 1) % holeCount)

        nextEmpty |> Store.set selectedSlot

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
        disposeOnUnmount [ selectedCards; selectedSlot; answered ]
        Html.h1 "Fill the blanks!"

        Bind.el (selectedCards, htmlFullAnswer selectedSlot plateau.CardToFill)

        Html.div [
            Attr.className "handContainer"
            Html.div [
                Attr.className "hand"
                yield! plateau.Cards[playerId] |> List.map (fun card ->
                    Html.button [
                        Attr.className "card"
                        text card.Text
                        onClick (selectCard card) []
                    ]
                )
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
