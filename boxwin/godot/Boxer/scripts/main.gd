extends Node

@export var cha_scene: PackedScene
@export var box_scene: PackedScene
@export var row_scene: PackedScene
@export var turtle_scene: PackedScene
@export var graphics_sheet_scene: PackedScene

@onready var open_dialog: FileDialog = get_node("/root/Main/OpenFileDialog")
@onready var note_player: Sampler = get_node("/root/Main/NotePlayer")

###
### Global Vars for State of Boxer Canvas
###
# Keep track of our cursor which we move around the node tree
var cursor
var outermost_box = null
var outermost_box_prev_row: Row = null
var outermost_box_prev_pos: int = 0

signal font_changed(font_no, font)
var cur_font_no: int:
    set(value):
        cur_font_no = value
        font_changed.emit(value, Global.font_cache.get(value, Global.default_sans))

signal font_color_changed(font_color)
var cur_font_color: Color = Color.BLACK:
    set(value):
        cur_font_color = value
        font_color_changed.emit(value)

signal font_size_changed(font_size)
var cur_font_size: int = 16:
    set(value):
        cur_font_size = value
        font_size_changed.emit(value)

var canvas_zoom = 1:
    get:
        return canvas_zoom
    set(value):
        # TODO max and min
        canvas_zoom = value

@export var show_toolbar = true:
    get:
        return show_toolbar
    set(value):
        show_toolbar = value
        if %ToolbarContainer:
            %ToolbarContainer.visible = value

@export var show_statusbar = true:
    get:
        return show_statusbar
    set(value):
        show_statusbar = value
        if %StatusBarContainer:
            %StatusBarContainer.visible = value

var lisp_thread: Thread

func update_outermost_box_size(box: Box):
    # Adjusts `box` to take up the entire size of the window, needed for when the window is resized by the user.
    # TODO this is not quite the right size since the toolbars and whatnot are included
    var size: Vector2 = get_viewport().size
    var internals: Container = box.get_node("BoxInternals")

    if internals.size.x > size.x:
        size.x = internals.size.x
    if internals.size.y > size.y:
        size.y = internals.size.y

    internals.custom_minimum_size = ((size - Vector2(20, 20)) / Global.screen_scale)
    %OutermostBoxHolder.size = internals.size

# Called when the node enters the scene tree for the first time.
func _ready() -> void:
    boxer_event_queue_mutex = Mutex.new()
    boxer_scene_queue_mutex = Mutex.new()
    cursor = $Cursor
    # On the web, boxes come packed in res://, so open from there instead of the browser's
    # empty virtual file system. Lisp loads the res:// paths this returns (see read-internal).
    if OS.has_feature("web"):
        open_dialog.access = FileDialog.ACCESS_RESOURCES
        open_dialog.filters = PackedStringArray(["*.box ; Boxer Files"])
    # Have the main world box take up the entire screen
    update_outermost_box_size(%World)
    outermost_box = %World
    get_viewport().size_changed.connect(_root_viewport_size_changed)
    _root_viewport_size_changed()

    lisp_thread = Thread.new()
    var world_node = get_node("%World")
    var first_row_node = get_node("%World/BoxInternals/OuterBorderPanel/BoxPanel/PanelContainer/RowsBox/Row")
    first_row_node.parent_box = world_node
    lisp_thread.start(_start_lisp.bind($GDBoxer, self, world_node, first_row_node))

    _on_gd_boxer_boxer_point_location(first_row_node, 0)

func _notification(what):
    if what == NOTIFICATION_WM_CLOSE_REQUEST:
        boxer_event_queue_mutex.lock()
        boxer_event_queue.push_front([4])
        boxer_event_queue_mutex.unlock()
        lisp_thread.wait_to_finish()
        get_tree().quit() # default behavior

###
### Access to embedded boxer
###
func _start_lisp(lisp_node, main_node, world_node, first_row_node):
    lisp_node.startup_lisp(main_node, world_node, first_row_node)

# boxer_event_queue will be
# 0 - Type of event
#     0 - nothing (this is not actually pushed from here ever)
#     1 - Keyboard event
#     2 - Mouse event
#     3 - Lisp Function call in Boxer package
#         ex. [3, 2, "functionname", "arg1", "etc"]
#     4 - Shutdown and exit
var boxer_event_queue = []
var boxer_event_queue_mutex: Mutex
func fetch_event_from_queue():
    boxer_event_queue_mutex.lock()
    var next = boxer_event_queue.pop_back()
    boxer_event_queue_mutex.unlock()
    if next:
        return next
    else:
        return []

func handle_character_input(code, bits):
    boxer_event_queue_mutex.lock()
    boxer_event_queue.push_front([1, code, bits])
    boxer_event_queue_mutex.unlock()

func handle_boxer_func(func_name: String, ...args):
    if boxer_event_queue_mutex:
        boxer_event_queue_mutex.lock()
        boxer_event_queue.push_front([3, args.size(), func_name] + args)
        boxer_event_queue_mutex.unlock()

func handle_boxer_func_unique(func_name: String, ...args):
    # Ensures that only one copy of this function is in the queue
    # If it's already in the queue, removes existing one and puts
    # the new copy at the end
    if boxer_event_queue_mutex:
        boxer_event_queue_mutex.lock()
        var new_item = [3, args.size(), func_name] + args
        boxer_event_queue = boxer_event_queue.filter(func(value): return value != new_item)
        boxer_event_queue.push_front(new_item)
        boxer_event_queue_mutex.unlock()

func handle_open_file(path):
    handle_boxer_func("GODOT-OPEN-FILE", path)

func handle_mouse_input(action, row, pos, scr_box, bits, area):
    boxer_event_queue_mutex.lock()
    boxer_event_queue.push_front([2, action, row, pos, scr_box, bits, area])
    boxer_event_queue_mutex.unlock()

func handle_request_cursor_update():
    boxer_event_queue_mutex.lock()
    boxer_event_queue.push_front([3, 0, "GODOT-UPDATE-POINT-LOCATION"])
    boxer_event_queue_mutex.unlock()

func handle_toggle_closet():
    boxer_event_queue_mutex.lock()
    boxer_event_queue.push_front([3, 0, "COM-TOGGLE-CLOSETS"])
    boxer_event_queue_mutex.unlock()


###
### Queue from Lisp -> Boxer
###
var boxer_scene_queue = []
var boxer_scene_queue_mutex: Mutex

# The scene queue is an array or arrays. The elements of each array are:
#   0 - godot node to apply function call to
#   1 - String with the name of the function
#   2..x Remaining arguments to function
func push_to_scene_queue(arr):
    boxer_scene_queue_mutex.lock()
    boxer_scene_queue.push_front(arr)
    boxer_scene_queue_mutex.unlock()

func handle_scene_queue():
    boxer_scene_queue_mutex.lock()
    var next = boxer_scene_queue.pop_back()
    while next:
        next[0].callv(next[1], next.slice(2, next.size()))
        next = boxer_scene_queue.pop_back()
    boxer_scene_queue_mutex.unlock()

###
### End access to embedded boxer
###



# Called when the root's viewport size changes (i.e. when the window is resized).
# This is done to handle multiple resolutions without losing quality.
func _root_viewport_size_changed() -> void:
    # The viewport is resized depending on the window height.
    # To compensate for the larger resolution, the viewport sprite is scaled down.
    %TopLevelContainer.size.x = Global.dpi_scale(get_viewport().size.x)
    %TopLevelContainer.size.y = Global.dpi_scale(get_viewport().size.y)
    %OutermostBoxScroll.size.y = Global.dpi_scale(get_viewport().size.y - %ToolbarContainer.size.y - %MessageBarContainer.size.y - %StatusBarContainer.size.y)


func _process(_delta: float) -> void:
    %World.scale = Vector2(canvas_zoom, canvas_zoom)
    %Cursor.scale = Vector2(canvas_zoom, canvas_zoom)
    %ZoomStatus.text = "Zoom {0}%".format([canvas_zoom * 100])
    if %OutermostBoxHolder.get_child_count() > 0:
        update_outermost_box_size(%OutermostBoxHolder.get_child(0))


    if boxer_scene_queue.size() > 0:
        handle_scene_queue()

    if Input.is_action_just_pressed("ui_paste"):
        paste_to_boxer()
    if Input.is_action_just_pressed("ui_zoom_in"):
        canvas_zoom += 0.25
    if Input.is_action_just_pressed("ui_zoom_out"):
        canvas_zoom -= 0.25
    if Input.is_action_just_pressed("ui_open"):
        open_dialog.popup_centered()
    if Input.is_action_just_pressed("ui_save"):
        handle_boxer_func("COM-SAVE-DOCUMENT")
    if Input.is_action_just_pressed("ui_toggle_closet"):
        print("Boxer Toggle Closet")
        handle_toggle_closet()

func paste_to_boxer():
    if DisplayServer.clipboard_has():
        handle_boxer_func("GODOT-PASTE-TEXT", DisplayServer.clipboard_get())
    elif DisplayServer.clipboard_has_image():
        var img = DisplayServer.clipboard_get_image()
        img.convert(Image.FORMAT_RGBA8)
        var pix_array = []
        for x in img.get_width():
            for y in img.get_height():
                pix_array.append(img.get_pixel(x,y).to_rgba32())
        handle_boxer_func("GODOT-PASTE-IMAGE", img.get_width(), img.get_height(), pix_array)

func _on_box_full_screened(box) -> void:
    print("Full Screening box: ", box)
    box.position = Vector2(0, 0)
    # TODO duplicated size calculation from _ready
    box.get_node("BoxInternals").custom_minimum_size = (get_viewport().size - Vector2i(20, 20)) / Global.screen_scale

func _on_box_flipped(box) -> void:
    pass
    ###
    ### Below is the prototype code for animated box flipping using a texture and viewport
    ###
    #var padding := 7
    #var box_outline := Rect2(box.global_position.x - padding, box.global_position.y, box.size.x + padding + 5, box.size.y + padding)
    #print("Signal flipped box", box_outline)
    #var img := get_viewport().get_texture().get_image().get_region(box_outline)
    #$ScreenClip.texture = ImageTexture.create_from_image(img)
    #var material = $FlippingViewport/FlippingBox.get_surface_override_material(0)
    #material.albedo_texture = ImageTexture.create_from_image(img)
    #$FlippingViewport/FlippingBox.flipping = true

func eclboxer_key_input(event: InputEventKey) -> void:
    # Sends keys/events to the ECL Backend
    # https://docs.godotengine.org/en/stable/classes/class_%40globalscope.html#enum-globalscope-key
    if event is InputEventKey and event.pressed:
        var bits = Global.input_bits(event)
        print("\n>>>>> eclboxer_key_input: ", event, " ||| ctrl: ", event.ctrl_pressed, " mask: ", event.get_modifiers_mask(),
          " bits: ", bits)
        if event.keycode == KEY_BACKSPACE:
            handle_character_input(8, bits)
        elif event.keycode == KEY_UP:
            handle_character_input(-1, bits)
        elif event.keycode == KEY_DOWN:
            handle_character_input(-2, bits)
        elif event.keycode == KEY_LEFT:
            handle_character_input(-3, bits)
        elif event.keycode == KEY_RIGHT:
            handle_character_input(-4, bits)
        elif event.keycode == KEY_ENTER:
            handle_character_input(13, bits)
        elif event.keycode == KEY_TAB:
            handle_character_input(9, bits)
        # TODO hack for testing turtles
        elif event.keycode == KEY_T and bits == 4:
            handle_character_input(116, bits)
        elif event.keycode < 4194304:
            #print("Handling InputEvent: ", event)
            # It seems that with a modifier, something like Ctrl-A returns 0 as the event.unicode. If this is
            # the case we'll use the keycode.  This entire arena of issues requires more looking in to.
            if event.unicode == 0:
                handle_character_input(event.keycode, bits)
            else:
                handle_character_input(event.unicode, bits)
        else:
            pass

func _unhandled_key_input(event: InputEvent) -> void:
    #print("Main scene input: ", event, " Ctrl: ", event.ctrl_pressed)
    eclboxer_key_input(event)

func _on_open_file_dialog_file_selected(path: String) -> void:
    print("Opening file: ", path)
    handle_open_file(path)
    $%OutermostBoxScroll.grab_focus()
    get_tree().call_group("NotCursorInput", "release_focus")

func _on_open_file_dialog_canceled() -> void:
    get_tree().call_group("NotCursorInput", "release_focus")

#
# SIGNALS FROM BOXER ENGINE
#

func _on_gd_boxer_boxer_delete_cha(row: Object, cha_no: int) -> void:
    row.remove_cha(cha_no)

func _on_gd_boxer_boxer_delete_chas_between_cha_nos(row: Object, strt_cha_no: int, stop_cha_no: int) -> void:
    row.remove_chas(strt_cha_no, stop_cha_no)

func _on_gd_boxer_boxer_point_location(row: Object, cha_no: int) -> void:
    if not row:
        print("Ugh, where is the row2??")
        # handle_request_cursor_update()
    else:
        cursor.cur_row = row
        cursor.cur_idx = cha_no

func make_box(boxer_box, boxer_screen_box) -> BoxContainer:
    # Optional first_row to use
    var box = box_scene.instantiate()
    box.boxer_box = boxer_box
    box.boxer_screen_box = boxer_screen_box
    box.full_screened.connect(_on_box_full_screened)
    box.flipped.connect(_on_box_flipped)
    box.current_row = null
    box.first_inferior_row = null
    box.delete_row_at_row_no(0)
    return box

func make_row(boxer_screen_row): # -> HBoxContainer:
    var row = row_scene.instantiate()
    row.boxer_screen_row = boxer_screen_row
    return row

func make_turtle(boxer_turtle):
    var turtle = turtle_scene.instantiate()
    turtle.boxer_turtle = boxer_turtle
    return turtle

func make_graphics_sheet(boxer_graphics_sheet):
    var graphics_sheet = graphics_sheet_scene.instantiate()
    graphics_sheet.boxer_graphics_sheet = boxer_graphics_sheet
    return graphics_sheet

# Called from lisp's setup-initial-fonts via godot-call-main; the font cache lives in Global.
func get_boxer_font(font_no: int, font_name: String, size: int, is_bold, is_italic):
    return Global.get_boxer_font(font_no, font_name, size, is_bold, is_italic)


func set_outermost_screenbox(box: Control):
    # The outermost_box is the currently fullscreened box.
    # TODO TODO TODO Eventually the position of the previous outermost box will need to be passed in
    # from lisp in case it changed while this box was full screened.

    var prev_outermost_box: Box = null
    ###
    ### Replace the previous box
    ###
    if outermost_box_prev_row != null and outermost_box != %World:
        outermost_box.reparent(outermost_box_prev_row)
        outermost_box_prev_row.move_child(outermost_box, outermost_box_prev_pos)
        prev_outermost_box = outermost_box

    ###
    ### Full screen the new box
    ###
    if box == %World:
        %World.reparent(%OutermostBoxHolder)
        # outermost_box_prev = null
        outermost_box_prev_row = null
        outermost_box_prev_pos = 0
    else:
        %World.reparent(%OutermostWaitingArea)
        outermost_box_prev_row = box.get_parent()
        outermost_box_prev_pos = box.get_index()
        # A newly made box (e.g. the initial outermost box from lisp) has no parent yet.
        if box.get_parent():
            box.reparent(%OutermostBoxHolder)
        else:
            %OutermostBoxHolder.add_child(box)

    # Copied from _ready for now
    box.position = Vector2(0, 0)
    box.get_node("BoxInternals").custom_minimum_size = ((get_viewport().size - Vector2i(20, 20)) / Global.screen_scale)
    outermost_box = box

    if prev_outermost_box:
        prev_outermost_box.get_node("BoxInternals").custom_minimum_size = Vector2(0, 0)
        prev_outermost_box.reset_size()
        prev_outermost_box.reset_box_size()

###
### Message and Status Line Area
###
func set_status_line(data: String):
    %BoxerStatusLine.text = data

###
### Highlighting
###

func highlight_row(row: HBoxContainer, start: int, end: int):
    if start == 0 and end == 0: # We are before the first character of the row
        return
    var panel = PanelContainer.new()
    var style = StyleBoxFlat.new()
    var start_child = row.get_child(start)
    var end_child = row.get_child(end-1)
    style.bg_color = Color(0.5, 0.48, 1.0, 0.4)
    panel.add_theme_stylebox_override("panel", style)
    panel.size = end_child.global_position + end_child.size - start_child.global_position
    panel.global_position = start_child.global_position
    %SelectedRegions.add_child(panel)

func reset_highlights():
    for highlight in %SelectedRegions.get_children():
        highlight.queue_free()

###
### Popups
###
func closet_properties_pop_up():
    %ClosetPropertiesPopup.position = get_viewport().get_mouse_position()
    %ClosetPropertiesPopup.show()

func box_types_pop_up():
    %BoxTypesPopup.position = get_viewport().get_mouse_position()
    %BoxTypesPopup.show()

###
### Music / Audio
###
func play_note(note):
    note_player.play_note(note.strip_edges())
