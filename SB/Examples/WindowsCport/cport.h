/* Windows console Cport interface for SB-generated C. */
#ifndef CPORT_H
#define CPORT_H

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <time.h>

typedef int colour_t;
typedef int chanid_t;
typedef struct SBChannel { FILE* fp; chanid_t chanid; int iscon; } SBChannel;

#define SB_CPORT_CHANNEL_COUNT 256
extern SBChannel sb_channo[SB_CPORT_CHANNEL_COUNT];

#define FNO(id) (sb_channo[(id)].fp)
#define NO_TIMEOUT (-1)

FILE* fusechid(chanid_t chid);
chanid_t fgetchid(FILE* fp);

void CP_Initialise(void);
int _SB_Open(SBChannel* channel, char* path, char* mode);
void _SB_Close(SBChannel* channel);
int _SB_Window(FILE* writer, short w, short h, short x, short y);
int _SB_At(FILE* writer, short line, short column);
int _SB_Ink(FILE* writer, colour_t colour);
int _SB_Paper(FILE* writer, colour_t colour);
int _SB_Border(FILE* writer, short width, colour_t colour);
int _SB_Block(FILE* writer, short w, short h, short x, short y, colour_t colour);
int _SB_Csize(FILE* writer, short h, short w);
int _SB_Recol(FILE* writer, colour_t c0, colour_t c1, colour_t c2, colour_t c3, colour_t c4, colour_t c5, colour_t c6, colour_t c7);
int _SB_Scroll(FILE* writer, short val, short part);
void _SB_Randomise(double seed);
double SB_Rnd_f(void);
int SB_Rnd_i(int lower, int upper);
int SB_Date(void);
void SB_Mode(int mode);
void SB_Dir(FILE* writer, char* target);
void SB_Cls(FILE* writer, int mode);
void SB_Line(FILE* writer, int x1, int y1, int x2, int y2);
void SB_Circle(FILE* writer, int x, int y, int radius);
void SB_Strip(FILE* writer, int strip);
void SB_Over(FILE* writer, int over);
void SB_Under(FILE* writer, int under);
void SB_Flash(FILE* writer, int flash);
int SB_Delete(char* name);
int SB_Rename(char* oldName, char* newName);
int io_trunc(chanid_t chid, int timeout);
int sd_pixp(chanid_t chid, int timeout, int x, int y);
int sd_gcur(chanid_t chid, int timeout, double xo, double yo, double x, double y);
int sd_fount(chanid_t chid, int timeout, char* font1, char* font2);
int sd_iscale(chanid_t chid, int timeout, int scale, int x, int y);
int sd_scale(chanid_t chid, int timeout, double scale, double x, double y);
int sd_iarc(chanid_t chid, int timeout, int x1, int y1, int x2, int y2, int angle);
int sd_arc(chanid_t chid, int timeout, double x1, double y1, double x2, double y2, double angle);
int sd_elipse(chanid_t chid, int timeout, double x, double y, double ecc, double radius, double angle);
int sd_ielipse(chanid_t chid, int timeout, int x, int y, int ecc, int radius, int angle);
int SB_Peek(int address);
int SB_Peek_W(int address);
int SB_Peek_L(int address);
void SB_Poke(int address, int value);
void SB_Poke_W(int address, int value);
void SB_Poke_L(int address, int value);

#define SB_Csize(fp,h,w) _SB_Csize(fp,(short)(h),(short)(w))
#define SB_Cursor(fp,x,y) sd_pixp(fgetchid(fp),NO_TIMEOUT,(int)(x),(int)(y))
#define SB_Cursor_gf(fp,x_origin,y_origin,x,y) sd_gcur(fgetchid(fp),NO_TIMEOUT,(double)(x_origin),(double)(y_origin),(double)(x),(double)(y))
#define SB_Recol(fp,c0,c1,c2,c3,c4,c5,c6,c7) _SB_Recol(fp,(int)(c0),(int)(c1),(int)(c2),(int)(c3),(int)(c4),(int)(c5),(int)(c6),(int)(c7))
#define SB_Scale_f(fp,s,x,y) sd_scale(fgetchid(fp),NO_TIMEOUT,(double)(s),(double)(x),(double)(y))
#define SB_Arc_f(fp,x1,y1,x2,y2,a) sd_arc(fgetchid(fp),NO_TIMEOUT,(double)(x1),(double)(y1),(double)(x2),(double)(y2),(double)(a))
#define SB_Elipse_f(fp,xp,yp,rd,ec,ang) sd_elipse(fgetchid(fp),NO_TIMEOUT,(double)(xp),(double)(yp),(double)(ec),(double)(rd),(double)(ang))
#define SB_Scroll(fp,val,part) _SB_Scroll(fp,(int)(val),(int)(part))
#define SB_Set_Font(fp,ad1,ad2) sd_fount(fgetchid(fp),NO_TIMEOUT,(char *)(ad1),(char *)(ad2))
#define SB_Truncate(fp) io_trunc(fgetchid(fp),NO_TIMEOUT)

#endif
