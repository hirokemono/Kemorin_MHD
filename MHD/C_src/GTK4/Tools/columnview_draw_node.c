/***********************************************************************
 *  columnview_draw_node.c
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ************************************************************************/

#include "columnview_draw_node.h"

static void sync_kemoview_draw_node_from_list(GListStore *store, 
                                              struct kemoviewer_type *kemo_sgl){
    Sw1cColumnItem *item;
    int i;
	int num = (int) g_list_model_get_n_items(G_LIST_MODEL(store));
	for(i=0;i<num;i++){
        item = SW1C_COLUMN_ITEM(g_list_model_get_object(G_LIST_MODEL(store), i));
        kemoview_set_draw_mesh_item(NODE_GRP_FLAG, SURFNOD_TOGGLE, i,
                                    item->int1, kemo_sgl);
	};
	return;
};

static struct kv_string *node_group_name_for_table(int index, struct kemoviewer_type *kemo_sgl){
    return kemoview_get_group_name(kemo_sgl, NODE_GRP_FLAG, index);
};

static void sync_list_from_kemoview_draw_node(struct kemoviewer_type *kemo_sgl,
                                              struct kemo_sw1c_columnview *draw_mesh_vws){
    struct kv_string *groupname;
    int iflag_node;
	int i;
    gpointer additions[1];
	int num_list = (int) g_list_model_get_n_items(G_LIST_MODEL(draw_mesh_vws->sw1c_store));
    for(i=0;i<num_list;i++){
        groupname = node_group_name_for_table(i, kemo_sgl);
        iflag_node =  kemoview_get_draw_mesh_item(kemo_sgl, NODE_GRP_FLAG, SURFNOD_TOGGLE,   i);
        additions[0] = G_OBJECT(sw1c_column_item_new(iflag_node, groupname->string));
        kemoview_free_kvstring(groupname);
        
        g_list_store_splice(draw_mesh_vws->sw1c_store, i, IONE, additions, IONE);
    };
    gtk_widget_queue_draw(GTK_WIDGET(draw_mesh_vws->sw1c_view_scroll));
    return;
};

/*  Callbacks  */
/* =========================================================================
 *   GtkColumnView Factory Callbacks for draw node button
 * ========================================================================= */
static void draw_node_flag_change_CB(GObject *object, gpointer user_data) {
    GtkCheckButton *button = GTK_CHECK_BUTTON(object);
    GListStore *store = G_LIST_STORE(g_object_get_data(G_OBJECT(object), "list_store"));
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(object), "kemoview_gl");
    GtkListItem *listitem = GTK_LIST_ITEM(user_data);
    Sw1cColumnItem *item = gtk_list_item_get_item(listitem);
    
    if(item){
        item->int1 = (int) gtk_check_button_get_active(button);
        g_print("Value updated! New integer value: %d\n", item->int1);
        sync_kemoview_draw_node_from_list(store, kemo_gl->kemoview_data);
        draw_full_gl(kemo_gl);
    }
}

/* Setup: Allocate and configure the check button */
static void setup_node_grp_check_CB(GtkSignalListItemFactory *factory,
                                    GtkListItem *listitem,
                                    gpointer user_data){
    GtkWidget *button = gtk_check_button_new();
    gtk_list_item_set_child(listitem, button);
}

// Bind: Populate widget data from model and listen for changes
static void bind_node_grp_check_CB(GtkSignalListItemFactory *factory,
                                   GtkListItem *listitem,
                                   gpointer user_data){
    GListStore *store = G_LIST_STORE(user_data);
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    GtkWidget *button = gtk_list_item_get_child(listitem);
    g_object_set_data(G_OBJECT(button), "kemoview_gl",   G_OBJECT(kemo_gl));
    g_object_set_data(G_OBJECT(button), "list_store", G_OBJECT(store));
    Sw1cColumnItem *item = gtk_list_item_get_item(listitem);

    /* Block signals temporarily to prevent loop during programmatic change */
    g_signal_handlers_block_by_func(button, draw_node_flag_change_CB, listitem);
    gtk_check_button_set_active(GTK_CHECK_BUTTON(button), (gboolean) item->int1);
    g_signal_handlers_unblock_by_func(button, draw_node_flag_change_CB, listitem);

    /* Track user adjustments */
    g_signal_connect(button, "toggled", G_CALLBACK(draw_node_flag_change_CB), listitem);
}

// Unbind: Clean up connection when cell is ready for recycling
static void unbind_node_grp_check_CB(GtkSignalListItemFactory *factory,
                                     GtkListItem *listitem,
                                     gpointer user_data){
    GtkWidget *button = gtk_list_item_get_child(listitem);
    g_signal_handlers_disconnect_by_func(button, draw_node_flag_change_CB, listitem);
}

/* =========================================================================
 *   GtkColumnView Factory Callbacks for label box
 * ========================================================================= */
/* Bind: Populate widget data from model and listen for changes */
/* Setup: Allocate and configure the float-capable GtkSpinButton */
static void setup_str_label_CB(GtkSignalListItemFactory *factory,
                               GtkListItem *listitem,
                               gpointer user_data){
    GtkWidget *label = gtk_label_new(NULL);
    gtk_list_item_set_child(GTK_LIST_ITEM(listitem),label);
}

static void bind_str_label_CB(GtkSignalListItemFactory *factory,
                              GtkListItem *listitem,
                              gpointer user_data){
    GtkWidget *label = gtk_list_item_get_child(listitem);
    Sw1cColumnItem *item = gtk_list_item_get_item(GTK_LIST_ITEM(listitem));
    const char *string = item->str;
    g_print("bind_col1_CB value is %s\n",string); // Show on std out
    gtk_label_set_text(GTK_LABEL(label), string);
}

/* =========================================================================
 *   Callbacks for buttuns to control list model data
 * ========================================================================= */

/* Construct columnview */
static GListStore *init_node_group_list_store(struct kemoviewer_type *kemo_sgl){
    struct kv_string *groupname;
    int iflag_node;
    int i;
    // Create and populate custom list model
    GListStore *store = g_list_store_new(G_TYPE_OBJECT);
    for(i=0;i<kemoview_get_num_of_mesh_group(kemo_sgl, NODE_GRP_FLAG);i++){
        groupname = node_group_name_for_table(i, kemo_sgl);
        iflag_node = kemoview_get_draw_mesh_item(kemo_sgl, NODE_GRP_FLAG, SURFNOD_TOGGLE, i);
        g_list_store_append(store, sw1c_column_item_new(iflag_node, groupname->string));
        kemoview_free_kvstring(groupname);
    };
    return store;
};

static GtkWidget * node_group_columnview_init(struct kemoviewer_gl_type *kemo_gl,
                                              GListStore *store){
    GtkWidget *cview = gtk_column_view_new(NULL);
    g_object_set_data(G_OBJECT(store), "kemoview_gl",   G_OBJECT(kemo_gl));
    
    // Setup sort model then overlay with with columnview
    GtkSorter *sorter = g_object_ref(gtk_column_view_get_sorter (GTK_COLUMN_VIEW(cview)));
    GtkSortListModel *model = gtk_sort_list_model_new(G_LIST_MODEL(store), sorter);
    GtkSingleSelection *selection = gtk_single_selection_new(G_LIST_MODEL (model));
    gtk_single_selection_set_autoselect (selection, TRUE);
    gtk_column_view_set_model(GTK_COLUMN_VIEW(cview), GTK_SELECTION_MODEL (selection));

    // Factory setup and bind for column 1
    GtkListItemFactory *factory3 = gtk_signal_list_item_factory_new();
    g_signal_connect(factory3, "setup",  G_CALLBACK(setup_node_grp_check_CB),  NULL);
    g_signal_connect(factory3, "bind",   G_CALLBACK(bind_node_grp_check_CB),   G_OBJECT(store));
    g_signal_connect(factory3, "unbind", G_CALLBACK(unbind_node_grp_check_CB), NULL);
    GtkColumnViewColumn *column3 = gtk_column_view_column_new("Node", factory3);
    sorter = GTK_SORTER (gtk_numeric_sorter_new(gtk_property_expression_new(SW1C_COLUMN_TYPE_ITEM,
                                                                            NULL, "int1")));
    gtk_column_view_column_set_sorter (column3, GTK_SORTER (sorter));
    gtk_column_view_append_column(GTK_COLUMN_VIEW(cview), column3);
    
    // Factory setup and bind for column 2
    GtkListItemFactory *factory4 = gtk_signal_list_item_factory_new();
    g_signal_connect(factory4, "setup",  G_CALLBACK(setup_str_label_CB),  NULL);
    g_signal_connect(factory4, "bind",   G_CALLBACK(bind_str_label_CB),   NULL);
//    g_signal_connect(factory4, "unbind", G_CALLBACK(unbind_str_label_CB), NULL);
    GtkColumnViewColumn *column4 = gtk_column_view_column_new("Group", factory4);
    sorter = GTK_SORTER (gtk_string_sorter_new(gtk_property_expression_new(SW1C_COLUMN_TYPE_ITEM,
                                                                           NULL, "string")));
    gtk_column_view_column_set_sorter (column4, GTK_SORTER(sorter));
    gtk_column_view_append_column(GTK_COLUMN_VIEW(cview), column4);
    return cview;
}


struct kemo_sw1c_columnview * init_node_group_list_box(struct kemoviewer_gl_type *kemo_gl,
                                                       GtkWidget *mesh_window){
    struct kemo_sw1c_columnview *draw_mesh_vws = alloc_kemo_sw1c_columnview();
    // Add column view.  Put in scrolled window.  
    draw_mesh_vws->sw1c_store = init_node_group_list_store(kemo_gl->kemoview_data); 
    draw_mesh_vws->sw1c_cview = node_group_columnview_init(kemo_gl, draw_mesh_vws->sw1c_store);
    gtk_column_view_set_show_column_separators(GTK_COLUMN_VIEW (draw_mesh_vws->sw1c_cview),TRUE);
    g_object_set_data(G_OBJECT(draw_mesh_vws->sw1c_cview), "list_store",
                      G_OBJECT(draw_mesh_vws->sw1c_store));
    g_object_set_data(G_OBJECT(draw_mesh_vws->sw1c_cview), "kemoview_gl",
                      G_OBJECT(kemo_gl));
    
    GtkWidget *show_all_button = gtk_button_new_with_label("Show data");
    g_signal_connect(G_OBJECT(show_all_button), "clicked",
                     G_CALLBACK(show_all_sw1c_button_CB), G_OBJECT(draw_mesh_vws->sw1c_store));
    
    GtkWidget *show_each_button = gtk_button_new_with_label("Show selected");
    g_signal_connect(G_OBJECT(show_each_button), "clicked",
                     G_CALLBACK(show_each_sw1c_button_CB), G_OBJECT(draw_mesh_vws->sw1c_cview));
    
    
    draw_mesh_vws->sw1c_view_scroll = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(draw_mesh_vws->sw1c_view_scroll), draw_mesh_vws->sw1c_cview);
    
    return draw_mesh_vws;
};

void update_node_group_list(struct kemoviewer_gl_type *kemo_gl,
                            struct kemo_sw1c_columnview *draw_mesh_vws){
    sync_list_from_kemoview_draw_node(kemo_gl->kemoview_data, draw_mesh_vws);
    return;
};

