#include "cport.h"

#include <fcntl.h>
#include <io.h>
#include <share.h>
#include <stdint.h>
#include <sys/stat.h>

SBChannel sb_channo[SB_CPORT_CHANNEL_COUNT];

static _Noreturn void unsupported(const char* operation)
{
    fprintf(stderr, "%s is unavailable with the SB Windows console C runtime.\n", operation);
    exit(EXIT_FAILURE);
}

void CP_Initialise(void)
{
    int i;
    for (i = 0; i < SB_CPORT_CHANNEL_COUNT; i++) sb_channo[i] = (SBChannel){ NULL, i, 0 };
    sb_channo[0].fp = stdin;
    sb_channo[1].fp = stdout;
    sb_channo[0].iscon = 1;
    sb_channo[1].iscon = 1;
}

FILE* fusechid(chanid_t chid)
{
    if (chid < 0 || chid >= SB_CPORT_CHANNEL_COUNT) return NULL;
    return sb_channo[chid].fp;
}

chanid_t fgetchid(FILE* fp)
{
    int i;
    for (i = 0; i < SB_CPORT_CHANNEL_COUNT; i++)
    {
        if (fp && sb_channo[i].fp == fp) return sb_channo[i].chanid;
    }
    return -1;
}

static FILE* open_new_file(const char* path)
{
    int descriptor;
    if (_sopen_s(&descriptor, path, _O_CREAT | _O_EXCL | _O_RDWR | _O_BINARY,
                 _SH_DENYRW, _S_IREAD | _S_IWRITE) != 0)
        return NULL;
    FILE* fp = _fdopen(descriptor, "w+b");
    if (!fp) _close(descriptor);
    return fp;
}

int _SB_Open(SBChannel* channel, char* path, char* mode)
{
    /* As on the QL, a file that is open can be opened again only when both are for reading, and one that exists
       is never replaced. */
    int writes = strpbrk(mode, "wa+") != NULL;
    FILE* fp = mode[0] == 'w' ? open_new_file(path) : _fsopen(path, mode, writes ? _SH_DENYRW : _SH_DENYWR);
    if (!fp) return -1;
    _SB_Close(channel);
    channel->fp = fp;
    return 0;
}

void _SB_Close(SBChannel* channel)
{
    if (channel && channel->fp && channel->fp != stdin && channel->fp != stdout && channel->fp != stderr)
    {
        fclose(channel->fp);
    }
    if (channel) { channel->fp = NULL; channel->iscon = 0; }
}

int _SB_Window(FILE* writer, short w, short h, short x, short y) { (void)writer; (void)w; (void)h; (void)x; (void)y; return -1; }
int _SB_At(FILE* writer, short line, short column) { (void)writer; (void)line; (void)column; return -1; }
int _SB_Ink(FILE* writer, colour_t colour) { (void)writer; (void)colour; return -1; }
int _SB_Paper(FILE* writer, colour_t colour) { (void)writer; (void)colour; return -1; }
int _SB_Border(FILE* writer, short width, colour_t colour) { (void)writer; (void)width; (void)colour; return -1; }
int _SB_Block(FILE* writer, short w, short h, short x, short y, colour_t colour) { (void)writer; (void)w; (void)h; (void)x; (void)y; (void)colour; return -1; }
int _SB_Csize(FILE* writer, short h, short w) { (void)writer; (void)h; (void)w; return -1; }
int _SB_Recol(FILE* writer, colour_t c0, colour_t c1, colour_t c2, colour_t c3, colour_t c4, colour_t c5, colour_t c6, colour_t c7) { (void)writer; (void)c0; (void)c1; (void)c2; (void)c3; (void)c4; (void)c5; (void)c6; (void)c7; return -1; }
int _SB_Scroll(FILE* writer, short val, short part) { (void)writer; (void)val; (void)part; return -1; }

void _SB_Randomise(double seed)
{
    srand((unsigned int)(int64_t)seed);
}

double SB_Rnd_f(void)
{
    return (double)rand() / ((double)RAND_MAX + 1.0);
}

int SB_Rnd_i(int lower, int upper)
{
    int minimum = lower < upper ? lower : upper;
    int maximum = lower < upper ? upper : lower;
    double span = (double)maximum - minimum + 1.0;
    return (int)((double)minimum + floor(SB_Rnd_f() * span));
}

int SB_Date(void)
{
    return (int)(time(NULL) + 283996800LL); /* Seconds since 1961-01-01. */
}

void SB_Mode(int mode) { (void)mode; unsupported("MODE"); }
void SB_Dir(FILE* writer, char* target) { (void)writer; (void)target; unsupported("DIR"); }
void SB_Cls(FILE* writer, int mode) { (void)writer; (void)mode; unsupported("CLS"); }
void SB_Line(FILE* writer, int x1, int y1, int x2, int y2) { (void)writer; (void)x1; (void)y1; (void)x2; (void)y2; unsupported("LINE"); }
void SB_Circle(FILE* writer, int x, int y, int radius) { (void)writer; (void)x; (void)y; (void)radius; unsupported("CIRCLE"); }
void SB_Strip(FILE* writer, int strip) { (void)writer; (void)strip; unsupported("STRIP"); }
void SB_Over(FILE* writer, int over) { (void)writer; (void)over; unsupported("OVER"); }
void SB_Under(FILE* writer, int under) { (void)writer; (void)under; unsupported("UNDER"); }
void SB_Flash(FILE* writer, int flash) { (void)writer; (void)flash; unsupported("FLASH"); }
int SB_Delete(char* name) { return remove(name); }
int SB_Rename(char* oldName, char* newName) { return rename(oldName, newName); }
int io_trunc(chanid_t chid, int timeout)
{
    (void)timeout;
    FILE* fp = fusechid(chid);
    if (!fp || sb_channo[chid].iscon || fflush(fp) != 0) return -1;
    long long position = _ftelli64(fp);
    return position < 0 ? -1 : _chsize_s(_fileno(fp), position);
}
int sd_pixp(chanid_t chid, int timeout, int x, int y) { (void)chid; (void)timeout; (void)x; (void)y; return -1; }
int sd_gcur(chanid_t chid, int timeout, double xo, double yo, double x, double y) { (void)chid; (void)timeout; (void)xo; (void)yo; (void)x; (void)y; return -1; }
int sd_fount(chanid_t chid, int timeout, char* font1, char* font2) { (void)chid; (void)timeout; (void)font1; (void)font2; return -1; }
int sd_iscale(chanid_t chid, int timeout, int scale, int x, int y) { (void)chid; (void)timeout; (void)scale; (void)x; (void)y; return -1; }
int sd_scale(chanid_t chid, int timeout, double scale, double x, double y) { (void)chid; (void)timeout; (void)scale; (void)x; (void)y; return -1; }
int sd_iarc(chanid_t chid, int timeout, int x1, int y1, int x2, int y2, int angle) { (void)chid; (void)timeout; (void)x1; (void)y1; (void)x2; (void)y2; (void)angle; return -1; }
int sd_arc(chanid_t chid, int timeout, double x1, double y1, double x2, double y2, double angle) { (void)chid; (void)timeout; (void)x1; (void)y1; (void)x2; (void)y2; (void)angle; return -1; }
int sd_elipse(chanid_t chid, int timeout, double x, double y, double ecc, double radius, double angle) { (void)chid; (void)timeout; (void)x; (void)y; (void)ecc; (void)radius; (void)angle; return -1; }
int sd_ielipse(chanid_t chid, int timeout, int x, int y, int ecc, int radius, int angle) { (void)chid; (void)timeout; (void)x; (void)y; (void)ecc; (void)radius; (void)angle; return -1; }

int SB_Peek(int address) { (void)address; unsupported("PEEK"); }
int SB_Peek_W(int address) { (void)address; unsupported("PEEK"); }
int SB_Peek_L(int address) { (void)address; unsupported("PEEK"); }
void SB_Poke(int address, int value) { (void)address; (void)value; unsupported("POKE"); }
void SB_Poke_W(int address, int value) { (void)address; (void)value; unsupported("POKE"); }
void SB_Poke_L(int address, int value) { (void)address; (void)value; unsupported("POKE"); }
