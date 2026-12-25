on run argv
	set docxYol to item 1 of argv
	set bekleme to 120
	if (count of argv) > 1 then set bekleme to (item 2 of argv) as integer
	set hfs to (POSIX file docxYol) as text
	set bulundu to false
	tell application "Microsoft Word"
		repeat with t from 1 to bekleme
			try
				set d to first document whose full name is hfs
				set bulundu to true
				exit repeat
			end try
			delay 1
		end repeat
		if not bulundu then error "Belge Word'de açılmadı (dosya erişim izni penceresi olabilir): " & docxYol
		repaginate d
		set sayfa to compute statistics d statistic statistic pages
		set saved of d to false
		save d
		close (first document whose full name is hfs) saving no
	end tell
	return "Word ile kaydedildi (" & sayfa & " sayfa): " & docxYol
end run
