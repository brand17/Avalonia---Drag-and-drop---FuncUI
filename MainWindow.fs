module DragDropExample.MainWindow

open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Media
open Avalonia
open Avalonia.FuncUI.Hosts
open Avalonia.Layout

type DragState =
    | NotDragging
    | Dragging of startPoint: Point * offset: Point

type Model =
    { IsDragging: bool
      DragState: DragState
      DragVisualPosition: Point option
      DropAreaHovered: bool
      ItemCounter: int
      DroppedItems: string list
      StatusText: string }

type Msg =
    | StartDrag of position: Point
    | UpdateDrag of position: Point
    | EndDrag
    | DragEnter
    | DragLeave
    | DropItem
    | ClearDragVisual

let init =
    { IsDragging = false
      DragState = NotDragging
      DragVisualPosition = None
      DropAreaHovered = false
      ItemCounter = 0
      DroppedItems = []
      StatusText = "Drag the blue box to the gray area!" }

let update (msg: Msg) (model: Model) =
    match msg with
    | StartDrag position ->
        { model with
            IsDragging = true
            DragState = Dragging(position, position)
            StatusText = "Dragging..." }
    | UpdateDrag position ->
        match model.DragState with
        | Dragging(startPoint, _) ->
            { model with
                DragState = Dragging(startPoint, position)
                DragVisualPosition = Some position }
        | _ -> model
    | EndDrag ->
        { model with
            IsDragging = false
            DragState = NotDragging
            DragVisualPosition = None
            StatusText = "Drag the blue box to the gray area!" }
    | DragEnter ->
        { model with
            DropAreaHovered = true
            StatusText = "Release to drop the item!" }
    | DragLeave ->
        { model with
            DropAreaHovered = false
            StatusText = "Drop the item here!" }
    | DropItem ->
        let newCounter = model.ItemCounter + 1
        let newItem = $"Item {newCounter}"

        { model with
            ItemCounter = newCounter
            DroppedItems = newItem :: model.DroppedItems
            DropAreaHovered = false
            StatusText = $"Dropped {newItem}!"
            IsDragging = false
            DragVisualPosition = None
            DragState = NotDragging }
    | ClearDragVisual ->
        { model with
            DragVisualPosition = None
            IsDragging = false
            DragState = NotDragging }

// UI Components
let dropArea (model: Model) (dispatch: Msg -> unit) =
    let backgroundColor =
        if model.DropAreaHovered then
            Brushes.LightGreen
        else
            Brushes.LightGray

    Border.create
        [ Border.background backgroundColor
          Border.borderBrush Brushes.DarkGray
          Border.borderThickness 2.0
          Border.cornerRadius 8.0
          Border.horizontalAlignment HorizontalAlignment.Center
          Border.verticalAlignment VerticalAlignment.Center
          Border.width 300.0
          Border.height 200.0
          Border.child (
              if model.DroppedItems.IsEmpty then
                  TextBlock.create
                      [ TextBlock.text "Drop items here!"
                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.fontSize 16.0 ]
                  :> Avalonia.FuncUI.Types.IView
              else
                  StackPanel.create
                      [ StackPanel.orientation Orientation.Vertical
                        StackPanel.horizontalAlignment HorizontalAlignment.Center
                        StackPanel.verticalAlignment VerticalAlignment.Center
                        StackPanel.spacing 5.0
                        StackPanel.children
                            [ for item in model.DroppedItems do
                                  Border.create
                                      [ Border.background Brushes.SteelBlue
                                        Border.borderBrush Brushes.DarkBlue
                                        Border.borderThickness 1.0
                                        Border.cornerRadius 4.0
                                        Border.width 80.0
                                        Border.height 40.0
                                        Border.margin (Thickness 5.0)
                                        Border.child (
                                            TextBlock.create
                                                [ TextBlock.text item
                                                  TextBlock.foreground Brushes.White
                                                  TextBlock.horizontalAlignment HorizontalAlignment.Center
                                                  TextBlock.verticalAlignment VerticalAlignment.Center
                                                  TextBlock.fontSize 10.0 ]
                                        ) ] ] ]
          )
          DragDrop.allowDrop true
          DragDrop.onDragEnter (fun _ -> dispatch DragEnter)
          DragDrop.onDragLeave (fun _ -> dispatch DragLeave)
          DragDrop.onDrop (fun _ -> dispatch DropItem) ]

let draggableItem (dispatch: Msg -> unit) =
    Border.create
        [ Border.background Brushes.SteelBlue
          Border.borderBrush Brushes.DarkBlue
          Border.borderThickness 1.0
          Border.cornerRadius 4.0
          Border.width 100.0
          Border.height 60.0
          Border.horizontalAlignment HorizontalAlignment.Left
          Border.margin (Thickness 20.0)
          //   Border.cursor (new Input.Cursor(StandardCursorType.SizeAll))
          Border.child (
              TextBlock.create
                  [ TextBlock.text "Drag me!"
                    TextBlock.foreground Brushes.White
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.fontSize 12.0 ]
          )
          Border.onPointerPressed (fun args ->
              let position = args.GetPosition(null)
              let data = DataObject()
              data.Set("CustomDraggedItem", "DraggableBorderItem")

              DragDrop.DoDragDrop(args, data, DragDropEffects.Move) |> ignore

              dispatch (StartDrag position)
              args.Handled <- true)
          Border.onPointerMoved (fun args ->
              let position = args.GetPosition(null)
              dispatch (UpdateDrag position)
              args.Handled <- true)
          Border.onPointerReleased (fun args ->
              dispatch EndDrag
              args.Handled <- true) ]

let statusText (model: Model) =
    TextBlock.create
        [ TextBlock.margin (Thickness 10.0)
          TextBlock.fontSize 14.0
          TextBlock.text model.StatusText ]

let dragVisual (model: Model) =
    match model.DragVisualPosition with
    | Some position when model.IsDragging ->
        Border.create
            [ Border.background Brushes.SteelBlue
              Border.borderBrush Brushes.DarkBlue
              Border.borderThickness 1.0
              Border.cornerRadius 4.0
              Border.width 100.0
              Border.height 60.0
              Border.opacity 0.85
              Border.isHitTestVisible false
              Border.child (
                  TextBlock.create
                      [ TextBlock.text "Drag me!"
                        TextBlock.foreground Brushes.White
                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.fontSize 12.0 ]
              )
              Canvas.left position.X
              Canvas.top position.Y ]
        :> Avalonia.FuncUI.Types.IView
    | _ ->
        // Empty view when not dragging
        StackPanel.create [] :> IView

let view (model: Model) (dispatch: Msg -> unit) =
    Grid.create
        [ Grid.rowDefinitions "Auto, *"
          Grid.children
              [
                // Top panel with draggable item
                StackPanel.create
                    [ StackPanel.orientation Orientation.Horizontal
                      StackPanel.margin (Thickness 10.0)
                      StackPanel.row 0
                      StackPanel.children [ draggableItem dispatch ] ]

                // Bottom panel with drop area and status text
                StackPanel.create
                    [ StackPanel.horizontalAlignment HorizontalAlignment.Center
                      StackPanel.verticalAlignment VerticalAlignment.Center
                      StackPanel.spacing 20.0
                      StackPanel.row 1
                      StackPanel.children [ dropArea model dispatch; statusText model ] ]

                // Drag overlay layer
                Canvas.create
                    [ Canvas.rowSpan 2
                      Canvas.isHitTestVisible false
                      Canvas.children [ dragVisual model ] ] ] ]

// Main window setup
type MainWindow() as this =
    inherit HostWindow()

    do
        base.Title <- "F# Avalonia Element Drag & Drop"
        base.Width <- 600.0
        base.Height <- 500.0

        base.Content <-
            Component(fun ctx ->
                let state = ctx.useState init
                let dispatch msg = state.Set(update msg state.Current)

                this.PointerMoved.Add(fun (e: PointerEventArgs) ->
                    let position = e.GetPosition(null)
                    dispatch (UpdateDrag position)
                    e.Handled <- true)

                DragDrop.SetAllowDrop(this, true)

                this.AddHandler(
                    DragDrop.DropEvent,
                    fun sender e ->
                        dispatch EndDrag
                        e.Handled <- true
                )

                view state.Current dispatch)
