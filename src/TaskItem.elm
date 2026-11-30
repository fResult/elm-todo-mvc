module TaskItem exposing
    ( Task
    , TaskId
    , createTaskFor
    , editInputIdFor
    , isTaskActive
    , isTaskCompleted
    , setEditing
    , setEditingFor
    , taskTextIdFor
    , toRenderedTaskItemWithCheckbox
    , toggleStatus
    , toggleWhenNotEditing
    , updateTaskEditing
    , updateTaskText
    )

import Html exposing (Html, button, div, input, label, li, p, text)
import Html.Attributes exposing (checked, class, for, id, style, type_, value)
import Html.Attributes.Aria exposing (ariaLabel)
import Html.Events exposing (keyCode, on, onBlur, onCheck, onClick, onDoubleClick, onInput)
import Html.Events.Extra exposing (onEnter)
import Json.Decode as Decode



--------------
--- MODELS ---
--------------


type alias Task =
    { id : TaskId
    , text : String
    , completed : Bool
    , editing : Bool
    }


type alias TaskId =
    String


type alias MsgConfig msg =
    { onStatusToggled : TaskId -> Bool -> msg
    , onTextClicked : TaskId -> msg
    , onEditing : TaskId -> msg
    , onEdited : TaskId -> String -> msg
    , onEditCancelled : TaskId -> msg
    , onRemoved : TaskId -> msg
    }



-------------
--- VIEWS ---
-------------


toRenderedTaskItemWithCheckbox : MsgConfig msg -> Task -> Html msg
toRenderedTaskItemWithCheckbox config task =
    li [ class "todo-item", style "width" "100%" ]
        [ if task.editing then
            toRenderedTaskEditInput config task

          else
            toRenderedTaskView config task
        ]


toRenderedTaskView : MsgConfig msg -> Task -> Html msg
toRenderedTaskView config task =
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
                    , onCheck (config.onStatusToggled task.id)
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
                , onClick (config.onTextClicked task.id)
                , onDoubleClick (config.onEditing task.id)
                ]
                [ text task.text ]
            ]
        , button
            [ class "todo-item__remove-btn"
            , style "padding" "4px"
            , style "width" "2rem"
            , ariaLabel "Remove Task"
            , onClick (config.onRemoved task.id)
            ]
            [ text "🗑️" ]
        ]


toRenderedTaskEditInput : MsgConfig msg -> Task -> Html msg
toRenderedTaskEditInput config task =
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
                , onInput (config.onEdited task.id)
                , onEnter (config.onEditCancelled task.id)
                , onEscape (config.onEditCancelled task.id)
                , onBlur (config.onEditCancelled task.id)
                ]
                []
            ]
        ]


lineThroughWhenCompletedFor : Task -> Html.Attribute msg
lineThroughWhenCompletedFor task =
    style "text-decoration"
        (if task.completed then
            "line-through"

         else
            "none"
        )


subtleTextColoredWhenCompletedFor : Task -> Html.Attribute msg
subtleTextColoredWhenCompletedFor task =
    style "color"
        (if task.completed then
            "#949494"

         else
            "#484848"
        )



----------------
--- HANDLERS ---
----------------


isTaskCompleted : Task -> Bool
isTaskCompleted =
    .completed


isTaskActive : Task -> Bool
isTaskActive =
    not << isTaskCompleted


createTaskFor : TaskId -> String -> Task
createTaskFor id todoText =
    { id = id, text = todoText, completed = False, editing = False }


toggleStatus : Bool -> Maybe Task -> Maybe Task
toggleStatus isChecked maybeTask =
    case maybeTask of
        Just task ->
            Just { task | completed = isChecked }

        _ ->
            Nothing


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


toggleWhenNotEditing : Task -> Task
toggleWhenNotEditing task =
    if task.editing then
        task

    else
        { task | completed = not task.completed }


taskTextIdFor : TaskId -> String
taskTextIdFor =
    (++) "todo-text-"


editInputIdFor : TaskId -> String
editInputIdFor =
    (++) "todo-edit-"



-------------
--- UTILS ---
-------------


onEscape : msg -> Html.Attribute msg
onEscape msg =
    let
        isEscape code =
            if code == 27 then
                Decode.succeed msg

            else
                Decode.fail "Not Escape"
    in
    on "keydown" (Decode.andThen isEscape keyCode)
