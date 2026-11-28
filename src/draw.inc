.import __draw_border, __draw_rowbuf
.import __draw_hline
.import __draw_hiline
.import __draw_resetline
.import __draw_rvs_underline
.import __draw_scrollcolorsu
.import __draw_scrollcolorsd
.import __draw_refresh_colors
.import __draw_rvs_line

COLOR_TEXT    = 0
COLOR_NORMAL  = 1
COLOR_RVS     = 2
COLOR_BRKON   = 3
COLOR_BRKOFF  = 4
COLOR_SUCCESS = 5
COLOR_SELECT  = 6
COLOR_FAILURE = 3
COLOR_ERROR   = 7	; palette index for the error-highlight row color

.scope draw
	border          = __draw_border
	rowbuf          = __draw_rowbuf	; scratch for one full-width modal row
	hline           = __draw_hline
	hiline          = __draw_hiline
	resetline       = __draw_resetline
	rvs_line        = __draw_rvs_line
	rvs_underline   = __draw_rvs_underline
	scrollcolorsu   = __draw_scrollcolorsu
	scrollcolorsd   = __draw_scrollcolorsd
	refresh_colors  = __draw_refresh_colors
.endscope
