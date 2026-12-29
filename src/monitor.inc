.import __monitor_begin_io
.import __monitor_clear
.import __monitor_getch
.import __monitor_init
.import __monitor_install_nmi
.import __monitor_int
.import __monitor_inputrow
.import __monitor_line
.import __monitor_rows_printed
.import __monitor_log
.import __monitor_outfile
.import __monitor_puts
.import __monitor_puts_main
.import __monitor_reenter
.import __monitor_quit
.import __monitor_update_pc_view
.import __monitor_update_drive_view
.import __monitor_window
.import __monitor_windowed
.import __monitor_winheight

.scope mon
	begin_io       = __monitor_begin_io
	clear          = __monitor_clear
	getch          = __monitor_getch
	init	       = __monitor_init
	install_nmi    = __monitor_install_nmi
	int	       = __monitor_int
	inputrow       = __monitor_inputrow
	line           = __monitor_line
	rows_printed   = __monitor_rows_printed
	log            = __monitor_log
	outfile        = __monitor_outfile
	puts           = __monitor_puts
	puts_main      = __monitor_puts_main
	reenter        = __monitor_reenter
	quit           = __monitor_quit
	update_pc_view = __monitor_update_pc_view
	update_drive_view = __monitor_update_drive_view
	window         = __monitor_window
	windowed       = __monitor_windowed
	winheight      = __monitor_winheight
.endscope
