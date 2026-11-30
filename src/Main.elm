module Main exposing (main, unwords)

import Browser
import Browser.Dom as Dom
import Dict exposing (Dict)
import Html exposing (Html, a, button, div, footer, h1, input, label, li, node, p, section, text, ul)
import Html.Attributes exposing (checked, class, for, href, id, placeholder, rel, style, target, type_, value)
import Html.Attributes.Aria exposing (ariaLabel)
import Html.Events exposing (keyCode, on, onBlur, onCheck, onClick, onDoubleClick, onInput)
import Html.Events.Extra exposing (onEnter)
import Json.Decode as Decode
import Process
import Task as ElmTask
import Time


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( init, Cmd.none )
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }



--------------
--- MODELS ---
--------------


init : Model
init =
    let
        initialTasks =
            Dict.fromList
                [ ( "1794737613522", { id = "1794737613522", text = "Redesign Website", completed = False, editing = False } )
                , ( "1794737200701", { id = "1794737200701", text = "Do some nerdy stuff", completed = True, editing = False } )
                , ( "1794737890123", { id = "1794737890123", text = "Buy milk and coffee beans", completed = False, editing = False } )
                , ( "1794738123456", { id = "1794738123456", text = "Write unit tests for Elm architecture", completed = False, editing = False } )
                , ( "1794739567890", { id = "1794739567890", text = "Review pull requests", completed = True, editing = False } )
                ]
    in
    { todoText = ""
    , tasks = initialTasks
    , visibility = AllTasks
    }


type alias Model =
    { todoText : String
    , tasks : Dict TaskId Task
    , visibility : TaskVisibility
    }


type alias Task =
    { id : String
    , text : String
    , completed : Bool
    , editing : Bool
    }


type alias TaskId =
    String


type TaskVisibility
    = AllTasks
    | ActiveTasks
    | CompletedTasks


type Msg
    = TodoTextInputChanged String
    | TaskCreateRequested
    | TaskCreated Task
    | TimeReceivedForNewTask Time.Posix
    | TaskStatusToggled TaskId Bool
    | TaskTextClicked TaskId
    | TaskDelayedToggle TaskId
    | TaskEditing TaskId
    | TaskEdited TaskId String
    | TaskEditCancelled TaskId
    | TaskRemoved TaskId
    | AllTasksDisplayed
    | ActiveTasksDisplayed
    | CompletedTasksDisplayed
    | CompletedTasksRemoved
    | NoOp



-------------
--- VIEWS ---
-------------


view : Model -> Html Msg
view model =
    let
        displayedTasks =
            filterTasks model.visibility (Dict.values model.tasks)
    in
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "align-items" "center"
        , style "justify-content" "center"
        ]
        [ h1
            [ style "font-size" "80px"
            , style "font-weight" "200"
            , style "color" "#B83F45"
            , style "text-transform" "lowercase"
            ]
            [ text "Todos" ]
        , section
            [ style "min-width" "375px"
            , style "display" "flex"
            , style "flex-direction" "column"
            , style "align-items" "center"
            , style "gap" "8px"
            ]
            [ node "style" [] [ text ".todo-text--input::placeholder { font-style: italic }" ]
            , input
                [ id "todo-text"
                , class "todo-text--input"
                , placeholder "What need to be done?"
                , ariaLabel "Todo Text"
                , style "width" "100%"
                , style "height" "65px"
                , style "font-size" "1.5rem"
                , onInput TodoTextInputChanged
                , onEnter TaskCreateRequested
                , value model.todoText
                ]
                []
            , ul [ style "list-style" "none", style "padding" "0", style "display" "flex", style "flex-direction" "column", style "gap" "4px", style "width" "100%" ]
                (List.map toRenderedTaskItemWithCheckbox displayedTasks)
            , div
                [ class "todo-list--footer"
                , style "width" "100%"
                , style "display" "flex"
                , style "justify-content" "space-between"
                , style "align-items" "center"
                ]
                [ p [ style "margin" "0" ] [ text (Dict.values model.tasks |> activeTasks |> itemsLeftMessage) ]
                , div [ class "button-group", style "display" "flex", style "align-items" "center" ]
                    [ button [ onClick AllTasksDisplayed ] [ text "All" ]
                    , button [ onClick ActiveTasksDisplayed ] [ text "Active" ]
                    , button [ onClick CompletedTasksDisplayed ] [ text "Completed" ]
                    ]
                , button
                    [ onClick CompletedTasksRemoved, hideWhenAllTasksActiveFor model.tasks ]
                    [ text "Clear completed" ]
                ]
            ]
        , footer [ style "color" "#4d4d4d", style "text-align" "center",  style "margin" "65px auto 0", style "font-size" "0.75rem" ]
            [ p []
                [ text "Double-click to edit a todo" ]
            , p []
                [ text "Created by ", a [ href "https://github.com/fResult", target "_blank", rel "noopener noreferer", style "color" "inherit" ] [ text "fResult" ] ]
            , p []
                [ text "Part of ", a [ href "https://todomvc.com", target "_blank", rel "noopener noreferer", style "color" "inherit" ] [ text "TodoMVC" ] ]
            ]
        ]


hideWhenAllTasksActiveFor : Dict TaskId Task -> Html.Attribute Msg
hideWhenAllTasksActiveFor tasks =
    style "visibility"
        (if allTasksActive tasks then
            "hidden"

         else
            "visible"
        )


toRenderedTaskItemWithCheckbox : Task -> Html Msg
toRenderedTaskItemWithCheckbox task =
    li [ class "todo-item", style "width" "100%" ]
        [ if task.editing then
            toRenderedTaskEditInput task

          else
            toRenderedTaskView task
        ]


toRenderedTaskView : Task -> Html Msg
toRenderedTaskView task =
    div
        [ class "todo-item__container"
        , style "display" "flex"
        , style "align-items" "center"
        , style "gap" "1rem"
        , style "height" "60px"
        ]
        [ div
            [ class "todo-item__toggling-wrapper"
            , style "padding" "8px 12px"
            , style "display" "flex"
            , style "align-items" "center"
            , style "flex" "1"
            , style "height" "100%"
            , style "box-sizing" "border-box"
            , style "font-size" "1.5rem"
            , style "gap" "1rem"
            ]
            [ label
                [ for task.id
                , ariaLabel task.text
                , style "display" "flex"
                , style "align-items" "center"
                , style "cursor" "pointer"
                ]
                [ input
                    [ id task.id
                    , class "todo-item__checkbox"
                    , style "width" "30px"
                    , style "height" "30px"
                    , style "cursor" "pointer"
                    , style "margin" "0"
                    , type_ "checkbox"
                    , checked task.completed
                    , onCheck (TaskStatusToggled task.id)
                    ]
                    []
                ]
            , p
                [ id (taskTextIdFor task.id)
                , class "todo-item__text"
                , style "display" "flex"
                , style "align-items" "center"
                , style "margin" "0"
                , style "flex" "1"
                , style "height" "100%"
                , style "cursor" "pointer"
                , style "user-select" "none"
                , lineThroughWhenCompletedFor task
                , subtleTextColoredWhenCompletedFor task
                , onClick (TaskTextClicked task.id)
                , onDoubleClick (TaskEditing task.id)
                ]
                [ text task.text ]
            ]
        , button
            [ class "todo-item__remove-btn"
            , style "padding" "4px"
            , style "width" "2rem"
            , ariaLabel "Remove Task"
            , onClick (TaskRemoved task.id)
            ]
            [ text "🗑️" ]
        ]


toRenderedTaskEditInput : Task -> Html Msg
toRenderedTaskEditInput task =
    div
        [ class "todo-item__container"
        , style "display" "flex"
        , style "align-items" "center"
        , style "height" "60px"
        ]
        [ label
            [ for (editInputIdFor task.id)
            , ariaLabel ("Edit " ++ task.text)
            , style "width" "100%"
            , style "height" "100%"
            ]
            [ input
                [ id (editInputIdFor task.id)
                , class "todo-item__edit-input"
                , ariaLabel "Edit Task"
                , type_ "text"
                , value task.text
                , style "width" "100%"
                , style "height" "100%"
                , style "font-size" "1.5rem"
                , style "padding" "8px 12px"
                , style "box-sizing" "border-box"
                , onInput (TaskEdited task.id)
                , onEnter (TaskEditCancelled task.id)
                , onEscape (TaskEditCancelled task.id)
                , onBlur (TaskEditCancelled task.id)
                ]
                []
            ]
        ]


lineThroughWhenCompletedFor : Task -> Html.Attribute Msg
lineThroughWhenCompletedFor task =
    style "text-decoration"
        (if task.completed then
            "line-through"

         else
            "none"
        )


subtleTextColoredWhenCompletedFor : Task -> Html.Attribute Msg
subtleTextColoredWhenCompletedFor task =
    style "color"
        (if task.completed then
            "#949494"

         else
            "#484848"
        )



--------------
--- UPDATE ---
--------------


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        TaskStatusToggled targetId isChecked ->
            ( { model | tasks = toggleTaskStatusFor targetId isChecked model.tasks }, Cmd.none )

        TaskTextClicked targetId ->
            ( model, scheduleToggleFor targetId )

        TaskDelayedToggle targetId ->
            ( { model | tasks = toggleTaskWhenNotEditingFor targetId model.tasks }, Cmd.none )

        TodoTextInputChanged newText ->
            ( { model | todoText = newText }, Cmd.none )

        TaskCreateRequested ->
            if hasText model.todoText then
                ( model, Time.now |> ElmTask.perform TimeReceivedForNewTask )

            else
                ( model, Cmd.none )

        TimeReceivedForNewTask currentTime ->
            update (TaskCreated (prepareTask model.todoText currentTime)) model

        TaskCreated task ->
            ( { model | tasks = addTask task model.tasks, todoText = "" }, Cmd.none )

        TaskRemoved targetId ->
            ( { model | tasks = discardTaskFor targetId model.tasks }, Cmd.none )

        TaskEditing targetId ->
            ( { model | tasks = startEditingTaskFor targetId model.tasks }
            , focusTaskEditInputFor targetId
            )

        TaskEdited targetId newText ->
            ( { model | tasks = editTaskFor targetId newText model.tasks }, Cmd.none )

        TaskEditCancelled targetId ->
            ( { model | tasks = cancelEditingTaskFor targetId model.tasks }, Cmd.none )

        AllTasksDisplayed ->
            ( { model | visibility = AllTasks }, Cmd.none )

        ActiveTasksDisplayed ->
            ( { model | visibility = ActiveTasks }, Cmd.none )

        CompletedTasksDisplayed ->
            ( { model | visibility = CompletedTasks }, Cmd.none )

        CompletedTasksRemoved ->
            ( { model | tasks = discardCompletedTasks model.tasks }, Cmd.none )

        NoOp ->
            ( model, Cmd.none )



----------------
--- HANDLERS ---
----------------


filterTasks : TaskVisibility -> List Task -> List Task
filterTasks visibility tasks =
    case visibility of
        AllTasks ->
            tasks

        ActiveTasks ->
            activeTasks tasks

        CompletedTasks ->
            List.filter isTaskCompleted tasks


activeTasks : List Task -> List Task
activeTasks tasks =
    List.filter isTaskActive tasks


isTaskCompleted : Task -> Bool
isTaskCompleted =
    .completed


isTaskActive : Task -> Bool
isTaskActive =
    not << isTaskCompleted


discardTaskFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
discardTaskFor =
    Dict.remove


discardCompletedTasks : Dict TaskId Task -> Dict TaskId Task
discardCompletedTasks tasks =
    Dict.filter (always isTaskActive) tasks


toggleTaskStatusFor : String -> Bool -> Dict TaskId Task -> Dict TaskId Task
toggleTaskStatusFor targetId isChecked tasks =
    Dict.update targetId (toggleStatus isChecked) tasks


toggleStatus : Bool -> Maybe Task -> Maybe Task
toggleStatus isChecked maybeTask =
    case maybeTask of
        Just task ->
            Just { task | completed = isChecked }

        _ ->
            Nothing


prepareTask : String -> Time.Posix -> Task
prepareTask todoText =
    flip createTaskFor todoText << idFromTime


createTaskFor : TaskId -> String -> Task
createTaskFor id todoText =
    { id = id, text = todoText, completed = False, editing = False }


addTask : Task -> Dict TaskId Task -> Dict TaskId Task
addTask newTask tasks =
    Dict.insert newTask.id newTask tasks


itemsLeftMessage : List Task -> String
itemsLeftMessage tasks =
    let
        count =
            List.length tasks

        words =
            [ String.fromInt count, pluralizeRegular "item" count, "left" ]
    in
    unwords words


allTasksActive : Dict TaskId Task -> Bool
allTasksActive =
    Dict.values >> List.all isTaskActive


startEditingTaskFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
startEditingTaskFor targetId tasks =
    Dict.map (setEditingFor targetId) tasks


editTaskFor : TaskId -> String -> Dict TaskId Task -> Dict TaskId Task
editTaskFor targetId newText =
    Dict.update targetId (Maybe.map (updateTaskText newText))


cancelEditingTaskFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
cancelEditingTaskFor targetId tasks =
    Dict.update targetId (setEditing False) tasks


setEditing : Bool -> Maybe Task -> Maybe Task
setEditing isEditing =
    Maybe.map (updateTaskEditing isEditing)


setEditingFor : TaskId -> TaskId -> Task -> Task
setEditingFor targetId currentTaskId task =
    { task | editing = currentTaskId == targetId }


updateTaskText : String -> Task -> Task
updateTaskText newText task =
    { task | text = newText }


updateTaskEditing : Bool -> Task -> Task
updateTaskEditing isEditing task =
    { task | editing = isEditing }


taskTextIdFor : TaskId -> String
taskTextIdFor =
    (++) "todo-text-"


editInputIdFor : TaskId -> String
editInputIdFor =
    (++) "todo-edit-"


focusTaskEditInputFor : TaskId -> Cmd Msg
focusTaskEditInputFor =
    editInputIdFor >> Dom.focus >> ElmTask.attempt (always NoOp)


scheduleToggleFor : TaskId -> Cmd Msg
scheduleToggleFor targetId =
    Process.sleep 200
        |> ElmTask.perform (always (TaskDelayedToggle targetId))


toggleTaskWhenNotEditingFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
toggleTaskWhenNotEditingFor targetId =
    Dict.update targetId (Maybe.map toggleWhenNotEditing)


toggleWhenNotEditing : Task -> Task
toggleWhenNotEditing task =
    if task.editing then
        task

    else
        { task | completed = not task.completed }



-------------
--- UTILS ---
-------------


idFromTime : Time.Posix -> String
idFromTime =
    String.fromInt << Time.posixToMillis



{- flip from standard library was removed for some reasons -}


flip : (a -> b -> c) -> (b -> a -> c)
flip f a b =
    f b a


{-| Returns the word with a trailing "s" if count is not 1.

    NOTE: This is only for regular nouns that add "s" directly.
    Do not use this for irregular words (e.g., child -> children, fish -> fish)
    or words requiring spelling rule changes (e.g., spy -> spies, bus -> buses).

-}
pluralizeRegular : String -> Int -> String
pluralizeRegular text count =
    if count == 1 then
        text

    else
        text ++ "s"


unwords : List String -> String
unwords =
    String.join " "


hasText : String -> Bool
hasText =
    not << String.isEmpty << stripped


stripped : String -> String
stripped =
    String.trim


onEscape : Msg -> Html.Attribute Msg
onEscape msg =
    let
        isEscape code =
            if code == 27 then
                Decode.succeed msg

            else
                Decode.fail "Not Escape"
    in
    on "keydown" (Decode.andThen isEscape keyCode)
