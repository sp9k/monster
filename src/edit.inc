.importzp __edit_height

.import __edit_base
.import __edit_binary_flag
.import __edit_clear
.import __edit_current_file
.import __edit_debugging
.import __edit_gets
.import __edit_gotoline
.import __edit_goto_buffer
.import __edit_handle_key
.import __edit_highlight_en
.import __edit_highlight_line
.import __edit_highlight_file
.import __edit_highlight_row
.import __edit_init
.import __edit_load
.import __edit_open
.ifdef c64
.import __edit_load_sid
.endif
.import __edit_refresh, __edit_refresh_status
.import __edit_redrawline
.import __edit_refreshline
.import __edit_render_row
.import __edit_reveal_row
.import __edit_resize
.import __edit_visual_line
.import __edit_visual_x
.import __edit_run
.import __edit_set_breakpoint
.import __edit_sethighlight
.import __edit_hl_redraw
.import __edit_sigint
.import __edit_src2screen
.import __edit_typein_error
.import __edit_statusrow
.import __edit_sync_cur
.import __edit_update_progress
.import __edit_universal_key
.import __edit_assembly_file
.import __edit_assembly_quiet
.import __edit_linking_file

.scope edit
	base            = __edit_base
	binary_flag     = __edit_binary_flag
	clear           = __edit_clear
	currentfile     = __edit_current_file
	debugging       = __edit_debugging
	gets            = __edit_gets
	gotoline        = __edit_gotoline
	gotobuffer      = __edit_goto_buffer
	handlekey       = __edit_handle_key
	height          = __edit_height
	highlight_en    = __edit_highlight_en
	highlight_line  = __edit_highlight_line
	highlight_file  = __edit_highlight_file
	highlight_row   = __edit_highlight_row
	init            = __edit_init
	load            = __edit_load
	open            = __edit_open
.ifdef c64
	load_sid        = __edit_load_sid
.endif
	refresh         = __edit_refresh
	refresh_status  = __edit_refresh_status
	redrawline      = __edit_redrawline
	refreshline     = __edit_refreshline
	render_row      = __edit_render_row
	reveal_row      = __edit_reveal_row
	resize          = __edit_resize
	visual_line     = __edit_visual_line
	visual_x        = __edit_visual_x
	run             = __edit_run
	setbreakpoint   = __edit_set_breakpoint
	sethighlight    = __edit_sethighlight
	hl_redraw       = __edit_hl_redraw
	sigint          = __edit_sigint
	src2screen      = __edit_src2screen
	typein_error    = __edit_typein_error
	status_row      = __edit_statusrow
	sync_cur        = __edit_sync_cur
	update_progress = __edit_update_progress
	universalkey    = __edit_universal_key
	assembly_file   = __edit_assembly_file
	assembly_quiet  = __edit_assembly_quiet
	linking_file    = __edit_linking_file
.endscope

;*******************************************************************************
; CONSTANTS
MODE_COMMAND = 1
MODE_INSERT  = 2
MODE_VISUAL  = 3
MODE_VISUAL_LINE = 4
