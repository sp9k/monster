.import __discover_local_prefix, __discover_identifier_char
.import __discover_get_key
.import __discover_go, __discover_refresh
.import __discover_begin, __discover_line
.import __discover_invalidate
.import __discover_commit, __discover_renamed
.import __discover_edited
.import __discover_finish_line, __discover_finish_prefix

.scope discover
	local_prefix = __discover_local_prefix ; direct in FINAL_BANK_DEBUG
	identifier_char = __discover_identifier_char ; direct in FINAL_BANK_DEBUG
	get_key    = __discover_get_key
	go         = __discover_go
	refresh    = __discover_refresh ; direct entry in FINAL_BANK_MACROS
	commit     = __discover_commit
	renamed    = __discover_renamed
	begin      = __discover_begin
	line       = __discover_line
	invalidate = __discover_invalidate
	edited     = __discover_edited
	finish_prefix = __discover_finish_prefix
	finish_line = __discover_finish_line ; direct entry in FINAL_BANK_SYMBOLS
.endscope
