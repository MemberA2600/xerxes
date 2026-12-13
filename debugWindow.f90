MODULE debugWindow
   USE WINTERACTER
   USE RESID 
   IMPLICIT NONE

   PRIVATE 
   PUBLIC        :: displayDebug, appendDebug, setdbgBin, writeOutDebug, &
                    displayDebugNum, displayDebugNumTxt, deleteOldDebug, writeOutData

   TYPE(WIN_MESSAGE) :: MESSAGE
   INTEGER           :: ITYPE 

   character(255) :: dbgBin, dbgTxt 

   CONTAINS 

   subroutine setdbgBin(cwd)
         character(*)        :: cwd

         dbgbin = trim(CWD) // '\debug.bin'
         dbgTxt = trim(CWD) // '\debug.txt'

   end subroutine

   SUBROUTINE displayDebugNumTxt(txt, i)
         integer(8)                :: i  
         character(40)             :: t 
         CHARACTER(LEN = *), intent(in)   :: txt

         write(t, "(I0)") i
         call displayDebug(txt // ' ' // t)
   END SUBROUTINE 

   SUBROUTINE displayDebugNum(i)
         integer(8)                :: i  
         character(40)             :: t 
        
         write(t, "(I0)") i
         call displayDebug(t)
   END SUBROUTINE 

   SUBROUTINE displayDebug(txt)
      CHARACTER(LEN = *), intent(in)   :: txt
      
      if (WInfoDialog(CurrentDialog) == 0) then
          CALL WDialogLoad(IDD_DEBUGMSG)
          CALL WDialogSelect(IDD_DEBUGMSG)
        
          CALL WDialogPutString(IDF_DEBUGTXT, txt) 
          CALL WDialogShow(ITYPE=Modal)  
          CALL WDialogUnLoad(IDD_DEBUGMSG)
      else  
          CALL writeOutDebug(txt)        
      end if  
   END SUBROUTINE 

   SUBROUTINE appendDebug(b)
        integer(1)          :: b
        integer(1)          :: rc
        
        !call displayDebug(trim(CWD) // '\debug.bin')

        open(93, FILE = dbgbin, iostat = rc, access='stream', form='unformatted', &
             status='old', position='append')

        if (rc /= 0) open(93, FILE = dbgbin, iostat = rc, access='stream', form='unformatted', &
                          status='replace', position='append')
        if (rc /= 0) call displayDebug("Failed to append a byte to debug!")
        
        write(93) b

        close(93, iostat = rc)
        if (rc /= 0) call displayDebug("Failed to close debug!")

   end subroutine

   SUBROUTINE deleteOldDebug() 
        integer(1)          :: rc

        open(96, FILE = dbgtxt, iostat = rc, status='old')
        if (rc == 0) close(96, iostat = rc, status = 'DELETE')

   END SUBROUTINE 

   subroutine writeOutDebug(txt)
        implicit none
    
        character(len = *), intent(in) :: txt
        integer(1) :: rc, rcClose
        
        open(94, file = dbgtxt, iostat = rc, &
                 status = 'unknown',          &
                 action = 'write',            &
                 position = 'append')
    
        if (rc == 0) then
            write(94, "(A)", iostat = rc) txt
    
            close(94, iostat = rcClose)
            if (rc == 0) rc = rcClose
        end if
        
        if (rc /= 0) call displayDebug("Failed to write debug!")
    
   end subroutine

   subroutine writeOutData(n, v)
        implicit none
    
        character(len = *), intent(in) :: n
        integer(2) :: v
        integer(1) :: rc, rcClose
        
        open(94, file = dbgtxt, iostat = rc, &
                 status = 'unknown',          &
                 action = 'write',            &
                 position = 'append')
    
        if (rc == 0) then
            write(94, "(A, ': ', I0)", iostat = rc) n, v
    
            close(94, iostat = rcClose)
            if (rc == 0) rc = rcClose
        end if
        
        if (rc /= 0) call displayDebug("Failed to write debugdata!")
    
   end subroutine

END MODULE debugWindow
