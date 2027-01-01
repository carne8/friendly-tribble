namespace Server.Hubs

open System
open System.Collections.Generic
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.SignalR
open Shared
open FsToolkit.ErrorHandling
open Thoth.Json.System.Text.Json

module private Message =
    let encode = Message.encoder >> Encode.toString 4

module private Room =
    let encode = Room.encoder >> Encode.toString 4

    let removePlayer playerId room =
        let editPlateau plateau =
            { plateau with
                Points = plateau.Points |> Map.remove playerId
                Answers = plateau.Answers |> Map.remove playerId
                Cards = plateau.Cards |> Map.remove playerId }

        room.Players <- room.Players |> Map.remove playerId
        room.State <-
            match room.State with
            | RoomState.BeforeGame -> RoomState.BeforeGame
            | RoomState.ChoosingAnswers plateau ->
                let newPlateau = editPlateau plateau
                let newPlateau =
                    if plateau.QuestionMaster = playerId then // The question master quits. We just replace they.
                        let newMaster = room.Players.Keys |> Seq.randomChoice

                        { newPlateau with
                            QuestionMaster = newMaster
                            Answers = newPlateau.Answers |> Map.remove newMaster }
                    else
                        newPlateau

                if newPlateau.Answers.Count = room.Players.Count - 1 then
                    newPlateau |> RoomState.ReadingAnswers
                else
                    newPlateau |> RoomState.ChoosingAnswers

            | RoomState.ReadingAnswers plateau ->
                let newMaster =
                    if plateau.QuestionMaster = playerId then // Question master quits. We just replace they.
                        room.Players.Keys |> Seq.randomChoice
                    else
                        plateau.QuestionMaster

                { editPlateau plateau with
                    QuestionMaster = newMaster }
                |> RoomState.ReadingAnswers

            | RoomState.Ranking plateau ->
                let newMaster =
                    if plateau.QuestionMaster = playerId then // Question master quits. We just replace they.
                        room.Players.Keys |> Seq.randomChoice
                    else
                        plateau.QuestionMaster

                { editPlateau plateau with
                    QuestionMaster = newMaster }
                |> RoomState.Ranking

            | RoomState.FinalRanking _ -> room.State // Keep unchanged as it is the end of the game

module Code =
    let private characters = "ABCDEFGHIJKLMNOPQRSTUVWXYZ".ToCharArray()
    let create () = String.Join("", Random().GetItems(characters, 4))

type RoomStore = Dictionary<string, Room>
type PlayerStore =
    { ConnectionId: Dictionary<string, string>
      PlayerId: Dictionary<string, string> }

    static member create () =
        { ConnectionId = Dictionary()
          PlayerId = Dictionary() }

    member this.AddPlayer(connectionId, playerId) =
        if this.PlayerId.ContainsKey connectionId ||
           this.ConnectionId.ContainsKey playerId then
            false
        else
            this.PlayerId.Add(connectionId, playerId)
            this.ConnectionId.Add(playerId, connectionId)
            true

    member this.RemoveUser(connectionId) =
        match this.PlayerId.TryGetValue connectionId with
        | false, _ -> ()
        | true, playerId ->
            this.PlayerId.Remove connectionId |> ignore
            this.ConnectionId.Remove playerId |> ignore

type GameHub(roomStore: RoomStore, playerStore: PlayerStore) =
    inherit Hub()

    static let lockObject = Lock()
    static let lock f =
        lockObject.Enter()
        try
            f ()
        finally
            lockObject.Exit()

    member private this.SendMessage playerId message =
        playerId
        |> playerStore.ConnectionId.TryGetValue
        |> ValueOption.ofPair
        |> ValueOption.map (fun connId ->
            this.Clients
                .Client(connId)
                .SendAsync("ReceiveMessage", Message.encode message)
            |> ignore
        )
        |> ValueOption.defaultWith (fun () -> printfn "Failed to find player %A" playerId)

    member private this.NotifyRoom roomId (message: Message) =
        roomStore[roomId].Players
        |> Map.iter (fun playerId _ -> this.SendMessage playerId message)

    override this.OnDisconnectedAsync _ = lock (fun () ->
        playerStore.RemoveUser(this.Context.ConnectionId)
        Task.CompletedTask
    )

    member this.Register(playerId: string) = lock (fun () ->
        playerStore.AddPlayer(
            this.Context.ConnectionId,
            playerId
        )
    )

    member this.CreateRoom(name: string) = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]
        let code = Code.create ()
        let room =
            { Code = code
              Manager = playerId
              Players = Map.empty |> Map.add playerId name
              State = RoomState.BeforeGame }

        roomStore.Add(code, room)
        code
    )

    member this.JoinRoom(code: string, name: string) : string option = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        roomStore.TryGetValue code
        |> Option.ofPair
        |> Option.filter _.State.IsBeforeGame
        |> Option.teeSome (fun room ->
            // Add player to the room
            room.Players <- room.Players |> Map.add playerId name

            // Notify room
            room.Players
            |> Message.RoomPlayersChanged
            |> this.NotifyRoom room.Code
        )
        |> Option.map Room.encode
    )

    member this.RejoinRoom() : string option = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        roomStore.Values
        |> Seq.tryFind (_.Players >> Map.containsKey playerId)
        |> Option.map Room.encode
    )

    member this.QuitRoom() = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        roomStore.Values
        |> Seq.tryFind (_.Players >> Map.containsKey playerId)
        |> Option.iter (fun room ->
            if room.Players.Count = 1 then // If last player quits, remove the room
                roomStore.Remove room.Code |> ignore
            else

            room |> Room.removePlayer playerId

            room.Players
            |> Message.RoomPlayersChanged
            |> this.NotifyRoom room.Code

            room.State
            |> Message.RoomStateChanged
            |> this.NotifyRoom room.Code

            Message.Quit |> this.SendMessage playerId
        )
    )

    member this.KickPlayer(playerToKick: string) = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        roomStore.Values
        |> Seq.tryFind (_.Players >> Map.containsKey playerId)
        |> Option.iter (fun room ->
            let allowed =
                room.Manager = playerId
                ||
                match room.State with
                | RoomState.BeforeGame -> false
                | RoomState.ChoosingAnswers plateau
                | RoomState.ReadingAnswers plateau
                | RoomState.Ranking plateau
                | RoomState.FinalRanking plateau -> plateau.QuestionMaster = playerId

            if not allowed then () else
            room |> Room.removePlayer playerToKick

            room.Players
            |> Message.RoomPlayersChanged
            |> this.NotifyRoom room.Code

            room.State
            |> Message.RoomStateChanged
            |> this.NotifyRoom room.Code

            Message.Quit |> this.SendMessage playerToKick
        )
    )

    member this.StartGame() = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        roomStore.Values |> Seq.exists (fun room ->
            if room.Manager <> playerId then false else
            if not room.State.IsBeforeGame then false else

            let answerCards =
                Cards.answerCards
                |> Seq.randomShuffle
                |> Stack

            let cardsToFill =
                Cards.cardsToFill
                |> Seq.randomShuffle
                |> Stack

            let pickCards count =
                let rec aux c acc =
                    if c <= 0 then
                        acc
                    else
                        match answerCards.TryPop() with
                        | false, _ -> acc
                        | true, newCard -> aux (c-1) (newCard::acc)

                aux count []

            let plateau =
                { Points = room.Players |> Map.map (fun _ _ -> 0)
                  CardToFill = cardsToFill.Pop()
                  Answers = Map.empty
                  Cards = room.Players |> Map.map (fun _ _ -> pickCards 11)
                  QuestionMaster = playerId
                  AnswerCardsStack = answerCards
                  CardsToFillStack = cardsToFill }

            room.State <- RoomState.ChoosingAnswers plateau
            room.State
            |> Message.RoomStateChanged
            |> this.NotifyRoom room.Code
            true
        )
    )

    member this.SelectAnswer(cards: AnswerCard array) = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        option {
            let! room =
                roomStore.Values
                |> Seq.tryFind (_.Players >> Map.containsKey playerId)

            let! plateau =
                match room.State with
                | RoomState.ChoosingAnswers plateau -> Some plateau
                | _ -> None

            // Ensure the answer contains enough cards
            if cards.Length <> plateau.CardToFill.HoleCount then
                do! None

            let newPlateau = // Allow the user to change answer
                { plateau with
                    Answers = plateau.Answers |> Map.add playerId cards }

            if Map.count newPlateau.Answers = room.Players.Count - 1 then // If everyone answered
                room.State <- RoomState.ReadingAnswers newPlateau
                room.State
                |> Message.RoomStateChanged
                |> this.NotifyRoom room.Code
            else
                room.State <- RoomState.ChoosingAnswers newPlateau
                room.State
                |> Message.RoomStateChanged
                |> this.SendMessage plateau.QuestionMaster
        }
        |> Option.isSome
    )

    member this.ElectBestAnswer(answerPlayerId: string) = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        option {
            let! room =
                roomStore.Values
                |> Seq.tryFind (_.Players >> Map.containsKey playerId)

            let! plateau =
                match room.State with
                | RoomState.ReadingAnswers plateau -> Some plateau
                | _ -> None

            // Ensure player is the question master
            if plateau.QuestionMaster <> playerId then do! None

            let newPoints =
                plateau.Points |> Map.change answerPlayerId (function
                    | None -> None
                    | Some p -> Some (p+1)
                )

            let cardsToDistribute =
                plateau.Answers
                |> Map.toSeq
                |> Seq.sumBy (fun (_, cards) -> cards.Length)

            // Not enough cards to renew every hand
            if plateau.AnswerCardsStack.Count < cardsToDistribute then
                room.State <-
                    { plateau with Points = newPoints }
                    |> RoomState.FinalRanking
            else
                let newCards =
                    plateau.Cards |> Map.map (fun player cards ->
                        let playedCards =
                            plateau.Answers
                            |> Map.tryFind player
                            |> Option.defaultValue Array.empty

                        let newCards = []
                            //[ for _ = 1 to playedCards.Length do
                            //    match plateau.AnswerCardsStack.TryPop() with
                            //    | false, _ -> ()
                            //    | true, card ->
                            //        card ]

                        cards
                        |> List.filter (fun card -> // Remove used cards
                            playedCards
                            |> Array.contains card
                            |> not
                        )
                        |> List.append newCards
                    )

                match plateau.CardsToFillStack.TryPop() with
                | false, _ ->
                    room.State <-
                        { plateau with Points = newPoints }
                        |> RoomState.FinalRanking
                | true, cardToFill ->
                    let newPlateau =
                        { plateau with
                            QuestionMaster = answerPlayerId
                            CardToFill = cardToFill
                            Answers = Map.empty
                            Points = newPoints
                            Cards = newCards }

                    room.State <- RoomState.Ranking newPlateau

            room.State
            |> Message.RoomStateChanged
            |> this.NotifyRoom room.Code
        }
    )

    member this.RankingEnd() = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]
        option {
            let! room =
                roomStore.Values
                |> Seq.tryFind (_.Players >> Map.containsKey playerId)

            let! plateau =
                match room.State with
                | RoomState.Ranking plateau -> Some plateau
                | _ -> None

            if playerId <> plateau.QuestionMaster then do! None

            room.State <- RoomState.ChoosingAnswers plateau
            room.State
            |> Message.RoomStateChanged
            |> this.NotifyRoom room.Code
        }
        |> ignore
    )

    member this.EnforceRoundEnd() = lock (fun () ->
        let playerId = playerStore.PlayerId[this.Context.ConnectionId]

        option {
            let! room =
                roomStore.Values
                |> Seq.tryFind (_.Players >> Map.containsKey playerId)

            let! plateau =
                match room.State with
                | RoomState.ChoosingAnswers plateau -> Some plateau
                | _ -> None

            if playerId <> plateau.QuestionMaster then do! None

            room.State <- RoomState.ReadingAnswers plateau
            room.State
            |> Message.RoomStateChanged
            |> this.NotifyRoom room.Code
        }
        |> ignore
    )
