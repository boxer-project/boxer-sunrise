@icon("res://media/icons/Box_scene_icon.svg")
extends BoxContainer
class_name Box

@onready var data_box_stylebox = ResourceLoader.load("res://themes/data_box_stylebox.tres")
@onready var doit_box_stylebox = ResourceLoader.load("res://themes/doit_box_stylebox.tres")

signal row_inserted
signal full_screened
signal flipped(box)

@export var row_scene: PackedScene
@export var cha_scene: PackedScene

# This is the analog of a boxes fixed display style property
#@export var fixedSize = false
#func set_fixed_size()

var first_inferior_row
var current_row = null

func get_first_row():
    return %RowsBox.get_child(0)

func is_outermost_box():
    if !self.is_inside_tree():
        return false
    else:
        return $/root/Main.outermost_box == self

# Reference to the actual Boxer box object in common lisp
# Variables prefixed with boxer_* will refer to BoxerLispRef instance pointers
var boxer_box
var boxer_screen_box

var skip_position = false

# defclass Box.name -> name
#   (this is actually a NameRow object in lisp)
@export var box_name = ""

# defclass Display-Style.style -> dislay-style-style
enum DisplayStyle {SUPERSHRUNK = 0, SHRUNK = 1, NORMAL = 2, FIXED = 3}

# Boxtops
# These are from the :boxtop entry in a box's plist
# Regular :standard
# Framed  :framed  <- I'm not totally sure what this is supposed to do...
# Named   :name-only  Just a rectangle with the name
# Named graphic  :boxer-user::hmm  The actual symbol of the box
# Folder  :folder     Picture of a folder with the name underneath
#         :file
#         :xref
# If it's standard/framed and there is a box named boxtop inside of it, use that.`
enum BoxtopType {NONE = 0, STANDARD = 1, FRAMED = 2, NAME_ONLY = 3, FOLDER = 4, GRAPHIC = 5, XREF = 6}
var boxtop_type = BoxtopType.NONE

# Box Type
enum BoxType {DATA, DOIT, PORT}
var box_type = BoxType.DATA:
    get:
        return box_type
    set(value):
        update_box_type(value)
        box_type = value

enum FlippedBoxType {NONE = 0, GRAPHICS = 1, SPRITE = 2}
var flipped_box_type = FlippedBoxType.NONE

func update_box_type(value):
    if value == BoxType.DATA && data_box_stylebox:
        $BoxInternals/OuterBorderPanel.add_theme_stylebox_override("panel", data_box_stylebox)
    elif value == BoxType.DOIT && doit_box_stylebox:
        $BoxInternals/OuterBorderPanel.add_theme_stylebox_override("panel", doit_box_stylebox)

func toggle_to_data():
    box_type = BoxType.DATA

func toggle_to_doit():
    box_type = BoxType.DOIT

# Graphics and Sprite boxes still have text on their flipped side in addition to the graphics or sprite
enum BoxContents {TEXT, GRAPHICS, VIDEO}
var box_contents = BoxContents.TEXT:
    get:
        return box_contents
    set(value):
        box_contents = value
        %RowsBox.visible = false
        %GraphicsSheet.visible = false
        %PanelContainer.custom_minimum_size = Vector2(0,0)
        if value == BoxContents.TEXT:
            %RowsBox.visible = true
        elif value == BoxContents.GRAPHICS:
            %GraphicsSheet.visible = true
        elif value == BoxContents.VIDEO:
            pass
###
#
#  Vars from optional Graphics Sheet which graphics boxes have.
#
###
func set_draw_dims(wid: int, hei: int):
    %GraphicsSheet.set_draw_dims(wid, hei)

func set_background(red, green, blue, alpha):
    %GraphicsSheet.set_background(red, green, blue, alpha)

func set_bit_array(width, height, arr: PackedInt32Array):
    %GraphicsSheet.set_bit_array(width, height, arr)

func push_graphics_command(opcode, arg1, arg2, arg3, arg4, arg5):
    %GraphicsSheet.push_graphics_command(opcode, arg1, arg2, arg3, arg4, arg5)

func clear_box(bitmap = true, graphics_list = true):
    %GraphicsSheet.clear_box(bitmap, graphics_list)

func add_turtle(turtle):
    %GraphicsSheet.add_turtle(turtle)

func set_graphics_boxtop(graphics_sheet):
    graphics_sheet.gui_input.connect(_on_shrunk_box_gui_input)
    # TODO Add check to see if this is already a child
    %Boxtops.add_child(graphics_sheet)
    boxtop_type = BoxtopType.GRAPHIC
    shrink_box()

###
#
#  Vars from box.display-style
#
###


# display-style-graphics-mode?
# boolean that determines if this box is currently showing it's text side, or if it's flipped
# to graphics
var graphics_mode_p = false:
    get:
        return graphics_mode_p
    set(value):
        graphics_mode_p = value
        if graphics_mode_p:
            box_contents = BoxContents.GRAPHICS
        else:
            box_contents = BoxContents.TEXT

func set_graphics_mode_p(value: int):
    if value > 0:
        graphics_mode_p = true
    else:
        graphics_mode_p = false

var display_style = DisplayStyle.NORMAL:
    get:
        return display_style
    set(value):
        update_display_style(value)
        display_style = value

func hide_boxtops():
    for boxtop in $Boxtops.get_children():
        boxtop.hide()

func shrink_box():
    if boxtop_type == BoxtopType.NAME_ONLY:
        $BoxInternals.visible = false
        hide_boxtops()
        %NameOnlyBoxtop.visible = true
        var shrunk_name = ""
        for cha in %NameRow.get_children():
            shrunk_name += cha.text
        %NameOnlyBoxtop/name.text = shrunk_name
    elif boxtop_type == BoxtopType.GRAPHIC:
        $BoxInternals.visible = false
        for boxtop in %Boxtops.get_children():
            if boxtop is GraphicsSheet:
                boxtop.visible = true
            else:
                boxtop.visible = false
    else:
        # Default to regular standard shrunk
        $BoxInternals.visible = true
        hide_boxtops()
        %RowsBox.visible = false
        %ShrunkBox.visible = true
        %OuterBorderPanel.visible = true

func regular_display_box():
    # Currently used for FIXED, NORMAL, and fullscreen boxes
    $BoxInternals.visible = true
    hide_boxtops()
    %RowsBox.visible = true
    %ShrunkBox.visible = false
    %OuterBorderPanel.visible = true

func update_display_style(value):
    if is_outermost_box():
        regular_display_box()
    else:
        match value:
            DisplayStyle.FIXED, DisplayStyle.NORMAL:
                regular_display_box()
            DisplayStyle.SHRUNK:
                shrink_box()
            DisplayStyle.SUPERSHRUNK:
                $BoxInternals.visible = false
                hide_boxtops()
                %SuperShrunkBox.visible = true
            _:
                pass

func add_row() -> Node:
    var row = row_scene.instantiate()
    row.parent_box = self
    %RowsBox.add_child(row)
    row_inserted.emit(row, 0)
    return row

func insert_row_at_row_no(row: Node, row_no: int) -> Node:
    row.parent_box = self
    if row.get_parent():
        var row_parent = row.get_parent()
        row_parent.remove_child(row)
    if rows_box == null:
        rows_box = %RowsBox
    rows_box.add_child(row)
    rows_box.move_child(row, row_no)
    return row

func delete_row_at_row_no(pos: int) -> void:
    if pos < 0 or pos >= %RowsBox.get_child_count():
        return
    var to_remove = %RowsBox.get_child(pos)
    if to_remove:
        %RowsBox.remove_child(to_remove)

func delete_row(row: Row) -> void:
    %RowsBox.remove_child(row)

# rows_box and name_row are here because %var lookups don't work across threads in our queues
@onready
var rows_box = %RowsBox

var queued_name = null
var queued_name_row_boxerref = null
var queued_name_screen_row = null

@onready
var name_row = %NameRow
func get_name_row():
    return name_row

# Called when the node enters the scene tree for the first time.
func _ready() -> void:
    if self.name == "World":
        current_row = add_row()
        first_inferior_row = current_row
    # Sometimes the box_type is set in lisp before it's added to the scene tree so
    # the styles don't update
    box_type = box_type

    %NameRow.parent_box = self # Set reference to this box in name-row

    # This is a hopefully temporary, bizarre workaround for the issue that we can't
    # populate this name row before the box is added to the scene tree, because until it
    # is you can't access subnodes in it's tree
    if queued_name:
        for ch in queued_name:
            var cha = cha_scene.instantiate()
            cha.text = ch
            %NameRow.set_cha(cha, %NameRow.get_child_count())
        queued_name = null
        # TODO update this to use the screen row
        # %NameRow.boxer_row = queued_name_row_boxerref
        %NameRow.boxer_screen_row = queued_name_screen_row
        queued_name_row_boxerref = null
        queued_name_screen_row = null

    $/root/Main.handle_boxer_func("GODOT-INIT-GRAPHICS-SHEET", boxer_box)

## Called every frame. 'delta' is the elapsed time since the previous frame.
func _process(_delta: float) -> void:
    if rows_box == null: rows_box = %RowsBox
    if name_row == null: name_row = %NameRow
    update_display_style(display_style)
    if flipped_box_type == FlippedBoxType.GRAPHICS:
        graphics_mode_p = graphics_mode_p
    # if boxtop_type == BoxtopType.NONE and boxer_box:
    #     $/root/Main.handle_boxer_func("GODOT-UPDATE-BOXTOP", boxer_box)
    if %NameRow and %NameRow.get_child_count() == 0:
        %NameRow.hide()
    else:
        %NameRow.show()



func set_fixed_box_size(wid, hei):
    var scrolled: ScrollContainer = %PanelContainer
    scrolled.horizontal_scroll_mode = ScrollContainer.SCROLL_MODE_AUTO
    scrolled.vertical_scroll_mode = ScrollContainer.SCROLL_MODE_AUTO
    # scrolled.size = Vector2(wid, hei)
    scrolled.custom_minimum_size = Vector2(wid, hei)
    # self.display_style = DisplayStyle.FIXED

func reset_box_size():
    var scrolled: ScrollContainer = %PanelContainer
    scrolled.horizontal_scroll_mode = ScrollContainer.SCROLL_MODE_DISABLED
    scrolled.vertical_scroll_mode = ScrollContainer.SCROLL_MODE_DISABLED
    # scrolled.reset_size()
    scrolled.custom_minimum_size = Vector2(0, 0)
    # self.display_style = DisplayStyle.NORMAL

var moving = false
var moved = false

func _on_lower_right_corner_gui_input(event: InputEvent) -> void:
    if event is InputEventMouseButton and event.pressed:
        moving = event.pressed
    elif event is InputEventMouseButton and not event.pressed:
        moving = event.pressed
        if not moved:
            Global.handle_mouse_input(event, %RowsBox.get_child(0), 0, Global.BoxArea.BOTTOM_RIGHT)
        else:
            $/root/Main.handle_boxer_func("MOUSE-BOX-RESIZE", boxer_box, %PanelContainer.size.x, %PanelContainer.size.y)
        moved = false
    elif event is InputEventMouseMotion and moving:
        %PanelContainer.horizontal_scroll_mode = ScrollContainer.SCROLL_MODE_AUTO
        %PanelContainer.vertical_scroll_mode = ScrollContainer.SCROLL_MODE_AUTO
        moved = true
        %PanelContainer.custom_minimum_size = Vector2(%PanelContainer.size.x + event.relative.x,
            %PanelContainer.size.y + event.relative.y)

func _on_upper_left_corner_gui_input(event: InputEvent) -> void:
    if event is InputEventMouseButton:
        Global.handle_mouse_input(event, %RowsBox.get_child(0), 0, Global.BoxArea.TOP_LEFT)

func _on_shrunk_box_gui_input(event: InputEvent) -> void:
    # Catch all event function for shrunk, supershunk, name, graphics boxtops
    if event is InputEventMouseButton:
        Global.handle_mouse_input(event, %RowsBox.get_child(0), 0, Global.BoxArea.INSIDE)

func _on_upper_right_corner_gui_input(event: InputEvent) -> void:
    if event is InputEventMouseButton:
        Global.handle_mouse_input(event, %RowsBox.get_child(0), 0, Global.BoxArea.TOP_RIGHT)

func _on_lower_left_corner_gui_input(event: InputEvent) -> void:
    if event is InputEventMouseButton:
        Global.handle_mouse_input(event, %RowsBox.get_child(0), 0, Global.BoxArea.BOTTOM_LEFT)

func _on_type_toggle_gui_input(event: InputEvent) -> void:
    if event is InputEventMouseButton:
        Global.handle_mouse_input(event, %RowsBox.get_child(0), 0, Global.BoxArea.TYPE)
