/* Nine fixed-pitch ink masks from the desktop font, centred optically.
 * Keep the body and penumbra in separate channels so the letter never swims. */
#include <ft2build.h>
#include FT_FREETYPE_H
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

enum { CELL = 96, SIZE = CELL*3 };
static unsigned char atlas[SIZE][SIZE][4];
static const unsigned long glyphs[] = {'.', '#', '~', '=', '>', 0x03bb, '@', 'T', 'W'};
static const unsigned short px[] = {40, 62, 68, 70, 73, 76, 87, 77, 76};

static int draw_glyph(FT_Face face, int i) {
    if (!FT_Get_Char_Index(face, glyphs[i]) || FT_Set_Pixel_Sizes(face, 0, px[i]) ||
        FT_Load_Char(face, glyphs[i], FT_LOAD_RENDER | FT_LOAD_NO_HINTING)) return 0;
    FT_Bitmap *b = &face->glyph->bitmap;
    int w = (int)b->width, h = (int)b->rows;
    if (w > CELL || h > CELL || !w || !h || b->pixel_mode != FT_PIXEL_MODE_GRAY) return 0;
    for (int y=0; y<CELL; ++y) for (int x=0; x<CELL; ++x) {
        int dx = x-(CELL-w)/2, dy = y-(CELL-h)/2;
        unsigned char *c = atlas[(i/3)*CELL+y][(i%3)*CELL+x];
        c[0] = dx>=0 && dx<w && dy>=0 && dy<h ? b->buffer[dy*b->pitch+dx] : 0;
        double sum = 0, keyline = 0;
        for (int v=0; v<h; v++) for (int u=0; u<w; u++) {
            double ink = b->buffer[v*b->pitch+u];
            if (!ink) continue;
            int d2 = (dx-u)*(dx-u)+(dy-v)*(dy-v);
            if (d2 <= 7 && ink>keyline) keyline=ink;
            if (d2 < 576) sum += ink * exp(-d2 / 98.0);
        }
        c[1] = keyline;
        c[2] = (unsigned char)fmin(255, sum / 307.87608);
        c[3] = 255;
    }
    return 1;
}

int main(int argc, char **argv) {
    FT_Library lib;
    FT_Face regular, bold;
    if (argc!=3 || FT_Init_FreeType(&lib) || FT_New_Face(lib,argv[1],0,&regular) ||
        FT_New_Face(lib,argv[2],0,&bold)) return 1;
    for (int i=0; i<9; ++i) {
        if (!draw_glyph(i==1 ? regular : bold, i)) {
            fprintf(stderr,"Failed to rasterize glyph %d\n", i);
            return 1;
        }
    }
    FT_Done_Face(regular);
    FT_Done_Face(bold);
    FT_Done_FreeType(lib);
    return fwrite(atlas, sizeof atlas, 1, stdout)!=1;
}
