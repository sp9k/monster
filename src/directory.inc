.import __dir_get_by_type
.import __dir_get_objects
.import __dir_view

.scope dir
	view        = __dir_view
	get_by_type = __dir_get_by_type
	get_objects = __dir_get_objects
.endscope

.ifdef c64
.import __dir_sid
.endif
