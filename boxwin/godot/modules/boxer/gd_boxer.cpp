#include "gd_boxer.h"

#ifdef BOXER_GDEXTENSION
#include <godot_cpp/core/class_db.hpp>
#include <godot_cpp/classes/file_access.hpp>
#define BOXER_PRINT UtilityFunctions::print
#define BOXER_STRING godot::String
#define BOXER_FILE_EXISTS FileAccess::file_exists
#else
#include "core/object/class_db.h"
#include "core/io/file_access.h"
#define BOXER_PRINT print_line
#define BOXER_STRING String
#define BOXER_FILE_EXISTS FileAccess::exists
#endif

#include <ecl/ecl.h>
#include <cstring>

#ifdef BOXER_GDEXTENSION
using namespace godot;
#endif

extern "C" {
#ifdef BOXER_GDEXTENSION
    void init_lib_BOXER_CORE_LISP(cl_object);
#else
    void init_lib_libboxercore(cl_object);
#endif
}

GDBoxer* the_gdboxer_node;
Node* main_boxer_node;

void GDBoxer::_bind_methods() {
    ClassDB::bind_method(D_METHOD("handle_open_file", "path"), &GDBoxer::handle_open_file);

    ClassDB::bind_method(D_METHOD("startup_lisp"), &GDBoxer::startup_lisp);
    ClassDB::bind_method(D_METHOD("shutdown_lisp"), &GDBoxer::shutdown_lisp);

    ADD_SIGNAL(MethodInfo("boxer_insert_cha", PropertyInfo(Variant::OBJECT, "row"), PropertyInfo(Variant::INT, "ch"),
         PropertyInfo(Variant::INT, "cha_no")));
    ADD_SIGNAL(MethodInfo("boxer_delete_cha", PropertyInfo(Variant::OBJECT, "row"), PropertyInfo(Variant::INT, "cha_no")));
    ADD_SIGNAL(MethodInfo("boxer_delete_chas_between_cha_nos", PropertyInfo(Variant::OBJECT, "row"),
        PropertyInfo(Variant::INT, "strt_cha_no"), PropertyInfo(Variant::INT, "stop_cha_no")));
    ADD_SIGNAL(MethodInfo("boxer_point_location", PropertyInfo(Variant::OBJECT, "row"), PropertyInfo(Variant::INT, "cha_no")));
}

/*
 * Bound Methods
 */

void GDBoxer::toggle_box_type() {
//   PackedByteArray
}

void GDBoxer::handle_open_file(Variant path) {
    BOXER_STRING str_path = String(path);
    // TODO make this work in core engine
    #ifdef BOXER_GDEXTENSION
    cl_object handle_boxer_open_file_funname = ecl_make_symbol("GODOT-OPEN-FILE", "BOXER");
    cl_funcall(2, handle_boxer_open_file_funname, ecl_make_simple_base_string(str_path.ascii().get_data(), str_path.length()));
    #endif

}

/*
 * Functions and signals to send updates from Boxer -> Godot. These are made available to our lisp code.
 */

cl_object convert_godot_to_ecl(Variant value) {
    // BOXER_PRINT("convert_godot_to_ecl: type: ", value.get_type(), " name: ", value.get_type_name(value.get_type()));
    int type = value.get_type();
    if (value.INT == type) {
        return ecl_make_fixnum((int)value);
    }
    else if (value.FLOAT == type) {
        return ecl_make_single_float((double)value);
    }
    else if (value.OBJECT == type) {
        return ((BoxerLispRef*) ((Object*) value))->boxer_obj;
    }
    else if (value.STRING == type) {
        BOXER_STRING str = String(value);
        // TODO does this handle unicode??? try and maybe switch to str.utf8()?
        return ecl_make_simple_base_string(str.ascii().get_data(), str.length());
    }
    else if (value.ARRAY == type) {
        cl_object togo = cl_make_array(1, ecl_make_fixnum(((Array)value).size()));
        for (int i = 0; i < ((Array)value).size(); i++) {
            ecl_aset1(togo, i, convert_godot_to_ecl(((Array)value)[i]));
        }
        return togo;
    }
    else {
        return ECL_NIL;
    }
}

// Caller from common lisp will pass in a vector to fill
cl_object fetch_event_from_queue(cl_object event_arr) {
    Array next = main_boxer_node->call("fetch_event_from_queue");
    if (next.size() > 0) {
        for (int i = 0; i < next.size(); i++) {
            ecl_aset(event_arr, i, convert_godot_to_ecl(next[i]));
        }
    }
    else {
        ecl_aset(event_arr, 0, ecl_make_fixnum(0));
    }
    return event_arr;
}

cl_object lisp_boxer_point_location(cl_object row, cl_object cha_no) {
    Array togo = Array();
    togo.push_back(main_boxer_node);
    togo.push_back("_on_gd_boxer_boxer_point_location");
    togo.push_back(Variant((Object*) ecl_foreign_data_pointer_safe(row)));
    togo.push_back(Variant((int) ecl_fixnum(cha_no)));
    main_boxer_node->call("push_to_scene_queue", togo);
    return ECL_NIL;
}

/*
 * Straightforard creation/make versions of functions to call from Boxer -> Godot
 */

cl_object lisp_boxer_make_box(cl_object boxer_box, cl_object boxer_screen_box) {
    BoxerLispRef* bbox = memnew(BoxerLispRef);
    bbox->boxer_obj = boxer_box;
    BoxerLispRef* bscreenbox = memnew(BoxerLispRef);
    bscreenbox->boxer_obj = boxer_screen_box;
    Object* godot_box = main_boxer_node->call("make_box", Variant((Object *) bbox), Variant((Object *) bscreenbox));
    return ecl_make_foreign_data(ECL_NIL, 0, godot_box);
}

/*
 * box - Godot box instance
 * boxer_screen_box - Lisp screen-box instance
 */
cl_object lisp_boxer_update_screen_box(cl_object box, cl_object boxer_screen_box) {
    Object *godot_box = Variant((Object *)ecl_foreign_data_pointer_safe(box));
    BoxerLispRef* bscreen_box = memnew(BoxerLispRef);
    bscreen_box->boxer_obj = boxer_screen_box;
    godot_box->set_deferred("boxer_screen_box", bscreen_box);
    return ECL_NIL;
}

cl_object lisp_boxer_make_row(cl_object boxer_screen_row) {
    BoxerLispRef* brow = memnew(BoxerLispRef);
    brow->boxer_obj = boxer_screen_row;
    Object *godot_row = main_boxer_node->call("make_row", Variant((Object *) brow));
    return ecl_make_foreign_data(ECL_NIL, 0, godot_row);
}

cl_object lisp_boxer_make_turtle(cl_object boxer_turtle) {
    BoxerLispRef* bturtle = memnew(BoxerLispRef);
    bturtle->boxer_obj = boxer_turtle;
    Object *godot_turtle = main_boxer_node->call("make_turtle", Variant((Object *) bturtle));
    return ecl_make_foreign_data(ECL_NIL, 0, godot_turtle);
}

cl_object lisp_boxer_make_graphics_sheet(cl_object boxer_graphics_sheet) {
    BoxerLispRef* bgraphics_sheet = memnew(BoxerLispRef);
    bgraphics_sheet->boxer_obj = boxer_graphics_sheet;
    Object *godot_graphics_sheet = main_boxer_node->call("make_graphics_sheet", Variant((Object *) bgraphics_sheet));
    return ecl_make_foreign_data(ECL_NIL, 0, godot_graphics_sheet);
}

cl_object lisp_boxer_get_name_row(cl_object box) {
    Object* godot_box = Variant((Object*) ecl_foreign_data_pointer_safe(box));
    Object* godot_name_row = godot_box->call("get_name_row");
    return ecl_make_foreign_data(ECL_NIL, 0, godot_name_row);
}

/*
 * PACKED BYTE ARRAYS
 */
cl_object lisp_boxer_make_packed_byte_array(cl_object size) {
    BOXER_PRINT("Going to try and make a PACKED BYTE ARRAY...\n");
    PackedInt32Array *pba = memnew(PackedInt32Array);
    int arr_size = ecl_fixnum(size);
    pba->resize(arr_size);
    BOXER_PRINT(" Made a PBA:");
    BOXER_PRINT(pba->size());
    BOXER_PRINT(pba);
    return ecl_make_foreign_data(ECL_NIL, 0, pba);
}

cl_object lisp_boxer_packed_byte_array_set(cl_object pbarray, cl_object index, cl_object new_byte) {
    PackedInt32Array *pba = (PackedInt32Array*) ecl_foreign_data_pointer_safe(pbarray);
    // Pixels are unsigned 32 bit with alpha in the top byte, so opaque ones are bignums on wasm32,
    // where fixnums are only 30 bits. ecl_fixnum would read the bignum's pointer bits instead.
    int32_t b = (int32_t) ecl_to_uint32_t(new_byte);
    int idx = ecl_fixnum(index);
    pba->set(idx, b);
    return ECL_NIL;
}

/*
 * Display Style Lists
 */

cl_object lisp_boxer_set_graphics_mode_p(cl_object box, cl_object enabled) {
    Object* godot_box = Variant((Object*) ecl_foreign_data_pointer_safe(box));
    godot_box->call_deferred("set_graphics_mode_p", (int) ecl_fixnum(enabled));
    return ECL_NIL;
}

/*
 * GRAPHICS SHEET BOXES
 */

cl_object lisp_boxer_set_graphics_sheet_bit_array(cl_object box, cl_object width, cl_object height, cl_object pixmap_data) {
    Object *godot_box = Variant((Object *)ecl_foreign_data_pointer_safe(box));
    PackedInt32Array *pba = (PackedInt32Array *)ecl_foreign_data_pointer_safe(pixmap_data);
    godot_box->call_deferred("set_bit_array",
                    Variant((int)ecl_fixnum(width)),
                    Variant((int)ecl_fixnum(height)),
                    Variant(*pba));
    return ECL_NIL;
}

Variant convert_ecl_to_godot (cl_object value) {
    if (value == ECL_NIL) {
        return Variant();
    }
    else if (ECL_SINGLE_FLOAT_P(value)) {
        return Variant(ecl_single_float(value));
    }
    else if (ECL_DOUBLE_FLOAT_P(value)) {
        return Variant(ecl_double_float(value));
    }
    else if (ECL_LONG_FLOAT_P(value)) {
        return Variant((float)ecl_long_float(value));
    }
    else if (ECL_FIXNUMP(value)) {
        return Variant((int)ecl_fixnum(value));
    }
    else if (ECL_FOREIGN_DATA_P(value)) {
        return Variant((Object *)ecl_foreign_data_pointer_safe(value));
    }
    else if (ECL_INSTANCEP(value)) {
        BoxerLispRef* bref = memnew(BoxerLispRef);
        bref->boxer_obj = value;
        return Variant((Object *)bref);
    }
    // The strings need to come before vector and other sequences, since they are also sequences.
    else if (ECL_BASE_STRING_P(value)) {
        char * name = ecl_base_string_pointer_safe (ecl_null_terminated_base_string(value));
        return Variant(name);
    }
    else if (ECL_EXTENDED_STRING_P(value)) {
        // ecl_null_terminated_base_string won't work here for unicode, so we'll copy the chars to a Godot String
        cl_index len = ecl_length(value);
        String togo;
        for (cl_index i = 0; i < len; i++) {
            togo += (char32_t)ecl_char(value, i);
        }
        return Variant(togo);
    }
    else if (ECL_VECTORP(value)) {
        if (value->vector.fillp > 0 && ECL_SYMBOLP(ecl_aref1(value, 0)) &&
            strcmp((char*)cl_symbol_name(ecl_aref1(value, 0)), "RGB")) {
            float r = ecl_single_float(ecl_aref1(value, 1));
            float g = ecl_single_float(ecl_aref1(value, 2));
            float b = ecl_single_float(ecl_aref1(value, 3));
            float a = 1.0;
            if (value->vector.fillp > 4)
                a = ecl_single_float(ecl_aref1(value, 4));
            return Variant(Color(r, g, b, a));
        }
        else {
            // TODO - We don't need vectors for any other drawing commands, but we may want
            // this conversion routine for other operations eventually.
            return 0;
        }
    }
    else {
        BOXER_PRINT("Couldn't figure out type:", ecl_t_of(value));
        return 0;
    }
}

/*
 * MISC
 */
cl_object lisp_boxer_set_property(cl_object box, cl_object prop_name, cl_object prop_value) {
    // TODO, should this be on the insert queue?
    Object *godot_box = Variant((Object *)ecl_foreign_data_pointer_safe(box));
    char * name = ecl_base_string_pointer_safe (ecl_null_terminated_base_string(prop_name));
    godot_box->set_deferred(name, convert_ecl_to_godot(prop_value));
    return ECL_NIL;
}

cl_object lisp_boxer_set_main_node_property(cl_object prop_name, cl_object prop_value) {
    char * name = ecl_base_string_pointer_safe (ecl_null_terminated_base_string(prop_name));
    main_boxer_node->set_deferred(name, convert_ecl_to_godot(prop_value));
    return ECL_NIL;
}

cl_object lisp_boxer_push_boxer_centered_bitmap(cl_object godot_obj, cl_object pbarray, cl_object x, cl_object y, cl_object width, cl_object height) {
    PackedInt32Array *pba = (PackedInt32Array *)ecl_foreign_data_pointer_safe(pbarray);
    Array togo = Array();
    togo.push_back(convert_ecl_to_godot(godot_obj));
    togo.push_back("push_graphics_command");
    togo.push_back(47);
    togo.push_back(Variant(*pba));
    togo.push_back(convert_ecl_to_godot(x));
    togo.push_back(convert_ecl_to_godot(y));
    togo.push_back(convert_ecl_to_godot(width));
    togo.push_back(convert_ecl_to_godot(height));
    main_boxer_node->call("push_to_scene_queue", togo);
    return ECL_NIL;
}

cl_object lisp_boxer_push_to_scene_queue(cl_object args_vector) {
    Array togo = Array();
    for (int i = 0; i < args_vector->vector.fillp; i++) {
        togo.push_back(convert_ecl_to_godot(ecl_aref1(args_vector, i)));
    }
    main_boxer_node->call("push_to_scene_queue", togo);
    return ECL_NIL;
}

cl_object lisp_boxer_push_with_main_node(cl_object args_vector) {
    Array togo = Array();
    togo.push_back(main_boxer_node);
    for (int i = 0; i < args_vector->vector.fillp; i++) {
        togo.push_back(convert_ecl_to_godot(ecl_aref1(args_vector, i)));
    }
    main_boxer_node->call("push_to_scene_queue", togo);
    return ECL_NIL;
}

// Copies bytes read through Godot into a lisp (unsigned-byte 8) vector.
static cl_object godot_bytes_to_octets(const PackedByteArray &src) {
    cl_object octets = ecl_alloc_simple_vector(src.size(), ecl_aet_b8);
    if (src.size() > 0) {
        memcpy(octets->vector.self.b8, src.ptr(), src.size());
    }
    return octets;
}

// Returns the contents of a file in Godot's file system (such as res://) as an (unsigned-byte 8)
// vector, or NIL if it doesn't exist. Files packed into an exported .pck, as on WASM, aren't on any
// file system ECL can open, so lisp reads them through here.
cl_object lisp_boxer_get_file_as_bytes(cl_object path) {
    BOXER_STRING godot_path = String(convert_ecl_to_godot(path));
    if (!BOXER_FILE_EXISTS(godot_path)) {
        return ECL_NIL;
    }
    return godot_bytes_to_octets(FileAccess::get_file_as_bytes(godot_path));
}

// Load lisp files, including those packaged in Godot's res:// file system. Works the same on the desktop,
// exported .pck files, and WASM builds.
static void load_lisp_resource(const BOXER_STRING &path) {
    PackedByteArray src = FileAccess::get_file_as_bytes(path);
    if (src.is_empty()) {
        BOXER_PRINT("Missing lisp file: ", path);
        return;
    }
    // A UTF-8 decoding stream over the raw bytes. We're reading these as octets because ecl_decode_from_cstring
    // was failing out with STORAGE-EXHAUSTED on any larger string.
    cl_object octets = godot_bytes_to_octets(src);
    cl_object stream = si_make_sequence_input_stream(3, octets, ecl_make_keyword("EXTERNAL-FORMAT"), ecl_make_keyword("UTF-8"));
    BOXER_PRINT("Loading ", path);
    cl_load(3, stream, ecl_make_keyword("VERBOSE"), ECL_NIL);
}

// main_boxer_node, world_node, first_row_node
void GDBoxer::startup_lisp(Node* m_node, Node* world_node, Node* first_row_node) {
    cl_object result;

    BOXER_PRINT("Hello from GD Boxer Ready 4.6");
    // Setup the Global node
    main_boxer_node = m_node;

    char * wow = static_cast<char*>(malloc(sizeof(char)));
    wow[0] = 65;
    cl_boot(1, &wow);

#ifdef BOXER_GDEXTENSION
    ecl_init_module(NULL, init_lib_BOXER_CORE_LISP);
#else
    ecl_init_module(NULL, init_lib_libboxercore);
#endif

    //
    // Constructing
    //
    cl_object aux = ecl_make_symbol("GDBOXER-MAKE-BOX", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_make_box, 2);

    aux = ecl_make_symbol("GDBOXER-UPDATE-SCREEN-BOX", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_update_screen_box, 2);

    aux = ecl_make_symbol("FETCH-EVENT-FROM-QUEUE", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) fetch_event_from_queue, 1);
    // define_ecl_lisp_func("FETCH-EVENT-FROM-QUEUE", fetch_event_from_queue, 1);

    aux = ecl_make_symbol("GDBOXER-MAKE-ROW", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_make_row, 1);

    aux = ecl_make_symbol("GDBOXER-MAKE-TURTLE", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_make_turtle, 1);

    aux = ecl_make_symbol("GDBOXER-MAKE-GRAPHICS-SHEET", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_make_graphics_sheet, 1);

    aux = ecl_make_symbol("GDBOXER-GET-NAME-ROW", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_get_name_row, 1);

    //
    // ROWS
    //

    aux = ecl_make_symbol("GDBOXER-POINT-LOCATION", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_point_location, 2);

    //
    // PACKED BYTE ARRAYS
    //
    aux = ecl_make_symbol("GDBOXER-MAKE-PACKED-BYTE-ARRAY", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_make_packed_byte_array, 1);

    aux = ecl_make_symbol("GDBOXER-PACKED-BYTE-ARRAY-SET", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_packed_byte_array_set, 3);

    aux = ecl_make_symbol("GDBOXER-DRAW-BOXER-CENTERED-BITMAP", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_push_boxer_centered_bitmap, 6);


    //
    // Display Style Lists
    //
    aux = ecl_make_symbol("GDBOXER-SET-GRAPHICS-MODE-P", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_set_graphics_mode_p, 2);

    //
    // GRAPHICS SHEET BOXES
    //
    aux = ecl_make_symbol("GDBOXER-SET-GRAPHICS-SHEET-BIT-ARRAY", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_set_graphics_sheet_bit_array, 4);

    //
    // MISC
    //

    aux = ecl_make_symbol("GDBOXER-SET-PROPERTY", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_set_property, 3);

    aux = ecl_make_symbol("GDBOXER-SET-MAIN-PROPERTY", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_set_main_node_property, 2);

    aux = ecl_make_symbol("GDBOXER-CALL-GODOT", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_push_to_scene_queue, 1);

    aux = ecl_make_symbol("GDBOXER-CALL-GODOT-MAIN", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_push_with_main_node, 1);

    //
    // FILES
    //
    aux = ecl_make_symbol("GDBOXER-GET-FILE-AS-BYTES", "BOXER");
    ecl_def_c_function(aux, (cl_objectfn_fixed) lisp_boxer_get_file_as_bytes, 1);

    //
    // END SIGNAL SETUP
    //

    result = cl_eval(c_string_to_object("(bw::start-embedded-boxer nil)"));
    ecl_print(result, ECL_T);

    result = cl_eval(c_string_to_object("(box::run-redisplay-inits)"));
    ecl_print(result, ECL_T);

#ifndef BOXER_GDEXTENSION
    // Matches how the rest of boxercore was compiled for the web.
    cl_eval(c_string_to_object("(pushnew :emscripten *features*)"));
#endif
    // The godot glue files are loaded only now, after the initial box and redisplay
    // are set up, because their hooks change startup behavior if active earlier.
    const char *glue_lisp_files[] = { "embedded-utils", "godot-advice", "music-prims", "video-prims" };
    for (const char *name : glue_lisp_files) {
        load_lisp_resource(BOXER_STRING("res://lisp/") + name + ".lisp");
    }

    cl_object cl_world_node = ecl_make_foreign_data(ECL_NIL, 0, world_node);
    cl_object cl_first_row_node = ecl_make_foreign_data(ECL_NIL, 0, first_row_node);
    cl_object link_initial_box_to_node_fun_name = ecl_make_symbol("LINK_INITIAL_BOX_TO_NODE", "BOXER");
    result = cl_funcall(3, link_initial_box_to_node_fun_name, cl_world_node, cl_first_row_node);

    BOXER_PRINT("Goodbye from GD Boxer Ready 2.7");
    BOXER_PRINT("About to start boxer-command-loop-internal...");
    cl_object eval_loop = ecl_make_symbol("ECL-BOXER-COMMAND-LOOP-INTERNAL", "BOXER");
    cl_funcall(1, eval_loop);

    cl_shutdown();
}

void GDBoxer::shutdown_lisp() {
    cl_shutdown();
}

GDBoxer::GDBoxer() {
    the_gdboxer_node = this;
}

GDBoxer::~GDBoxer() {
}

// BoxerLispRef
BoxerLispRef::BoxerLispRef() {
}

BoxerLispRef::~BoxerLispRef() {
}

void BoxerLispRef::_bind_methods() {
}
