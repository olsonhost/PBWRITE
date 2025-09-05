$IF 0

			   PB-WRITE Simple demo #1
			   1 window on the screen

$ENDIF

$COMPILE EXE
$OPTION GOSUB ON  ' This is a MUST
DECLARE SUB GetStrLoc() 'we have to declare this because we need it

%FALSE = 0
%TRUE  = NOT %FALSE
' These are the parameters that you need to pass to PBWRITE

	   BoxTOP% = 5     ' top of the editor window
	  BoxLEFT% = 10    ' left of window
	BoxBOTTOM% = 20    ' bottom of window
	 BoxRIGHT% = 65    ' right of window
    TextAttribute% = &H07  ' Color of the text   (bg=0, fg=7)
  BorderAttribute% = &H70  ' Color of the border (bg=7, fg=0)
	   Margin% = 60    ' Right margin for word wrap

	CursorRow% = 0     ' default to 0, these contain the current -
	CursorCol% = 0     '  cursor and position within the document -
       DocPointer% = 0     '  allowing you to re-enter the subroutine -
	DocOffset% = 0     '  with the document state preserved.
			   '  Call PBWRITE again later with these
			   '  variables preserved, and you will appear
			   '  inside the document exactly as you left it.

 FileName$ = "NONAME.BAS"  '  This is the default filename for LOAD/SAVE
 ExitCode% = 0             '  returns the scancode of the exit key

' save the screen and cursor position

TEMP$ = SAVESCREEN$:X%=CSRLIN:Y%=POS(0)

' Just call the PBWRITE subroutine.  It is recursive and entirely self
' contained.  You may call it as many times as you want with different
' parameters to edit different documents.

PBWRITE     DOCUMENT$,_         ' string to contain the whole document
	    BoxTOP%,_           ' dimensions of the edit window
	    BoxLEFT%,_          '
	    BoxBOTTOM%,_        '
	    BoxRIGHT%,_         '
	    CursorRow%,_        ' default to 0, these contain the current -
	    CursorCol%,_        ' cursor and position within the document -
	    DocPointer%,_       ' allowing you to re-enter the subroutine -
	    DocOffset%,_        ' with the document state preserved.
	    FileName$,_         ' This is just the default name for SAVE/LOAD
	    TextAttribute%,_    ' The color of the text
	    BorderAttribute%,_  ' The color of the border
	    Margin%,_           ' The Right Margin
	    ExitCode%           ' key used to exit editor

' Restore the screen and cursor position

RESTORESCREEN TEMP$:LOCATE X%, Y%, 1  ' make sure cursor is visible
END
' =========================================================================
$INCLUDE "PBWRITE.BAS"
