/***********************************************************************
 *  columnview_sw1_chara_gtk4.h
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ************************************************************************/
#ifndef COLUMNVIEW_SW1_CHARA_GTK4_
#define COLUMNVIEW_SW1_CHARA_GTK4_

#include "calypso_GTK4.h"
/*
 Setup custom type - each item has two strings, one real, and one integer
  which will be displayed in four columns
*/
enum {
    PROP_SW1C_SW1 = 1,
    PROP_SW1C_STR = 2,
    N_PROPS_SW1C
};

struct _Sw1cColumnItem
{
    GObject parent_instance;
    int int1;
    char  *str;
};

struct kemo_sw1c_columnview{
    GtkWidget  *sw1c_view_scroll;
    
    GListStore *sw1c_store; 
    GtkWidget  *sw1c_cview;
};

/*
 * Type declaration for G_OBJECTS
 */
G_BEGIN_DECLS

#define SW1C_COLUMN_TYPE_ITEM (sw1c_column_item_get_type())
G_DECLARE_FINAL_TYPE(Sw1cColumnItem, sw1c_column_item, SW1C_COLUMN, ITEM, GObject)


/* prototypes */
Sw1cColumnItem * sw1c_column_item_new(const int int1, const char *str);

int find_original_index_of_sw1c_column(GtkColumnView *column_view);

void show_all_sw1c_button_CB(GtkButton *button, gpointer user_data);
void show_each_sw1c_button_CB(GtkButton *button, gpointer user_data);

GListStore *init_sw1c_list_store(int num, int *iarray, char **str);
GtkWidget * sw1c_columnview_init(GListStore *store);

struct kemo_sw1c_columnview * alloc_kemo_sw1c_columnview();
struct kemo_sw1c_columnview * init_sw1c_columnview_scroll(int num, int *iarray, char **str);
void dealloc_kemo_sw1c_columnview(struct kemo_sw1c_columnview *sw1c_vws);

G_END_DECLS

#endif /* COLUMNVIEW_SW1_CHARA_GTK4_ */
