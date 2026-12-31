MODULE subs

      USE, INTRINSIC :: ISO_C_BINDING
      USE WINTERACTER
      USE RESID
      USE debugWindow  
      USE engineConstants  
      USE screen  
      USE IFWIN
      USE IFWINTY
      use IFPORT
      use dict
      use KERNEL32
      use SHELL32
      USE WINMM
      use winfolderdialog
      use DataLoader  

      IMPLICIT NONE

      PRIVATE
      PUBLIC            :: getScreenSize, autoSizeScreen, setResolutionMenu, &
                           getWindowDim, setScreenSize, timer, setSpeed, &
                           randInt, getTime, FileDialog, countCharInString, &
                           getNextPoz, dFile, f2bitsTo1Bit, getNullTermString, &
                           CWD, setCWD, getScreenSizeId, getSpeed, getDir, getLastOK, &
                           stringHas, WDialogGetStringA, isNum, getCompressedCSV, allocStr 

      logical, parameter      :: printRoutineNames = .FALSE.                                                  
      CHARACTER(20)           :: msgString
      INTEGER(KIND = 1)       :: speed, timer, screenSize
      CHARACTER(MAX_PATH_LEN) :: CWDReal  

      type allocStr
           character(:) , allocatable :: str
      end type

      CONTAINS  

      function isNum(c, negativeAllowed) result(r)
          character(*)   :: c
          logical        :: r, negativeAllowed  

          if (printRoutineNames) call writeOutDebug("isNum")

          r = .FALSE.  

          if (c == "") return  

          if ((negativeAllowed .EQV. .FALSE.) .OR. len(c) == 1) then  
              r = (verify(trim(c), '0123456789') == 0) 
          else
              r = ((verify(c(1:1), '-0123456789') == 0) .AND. (verify(trim(c(2:len(c))), '0123456789') == 0))
          end if    

      end function  

      subroutine WDialogGetStringA(i, d)
           integer                                  :: i, L
           character(:), allocatable, intent(inout) :: d
           integer(1)                               :: rc 
           if (printRoutineNames) call writeOutDebug("WDialogGetStringA")

           if (allocated(d)) then 
               deallocate(d, stat = rc) 
               if (rc /= 0 ) call displayDebug("Failed to deallocate text buffer!")
           end if

           call WDialogGetStringLength(i,L)

           allocate(character(len=L) :: d, stat = rc)
           if (rc /= 0) call displayDebug("Failed to allocate text buffer!")

           call WDialogGetString(i, d)             

      end subroutine  

      function stringHas(full, part) result(r)
          character(*), intent(in) :: full, part
          logical                  :: r
          if (printRoutineNames) call writeOutDebug("stringHas")
        
          r = index(trim(full), trim(part)) > 0
      end function  

      function CWD() result(r)
           character(MAX_PATH_LEN) :: r
           integer                 :: l    
           if (printRoutineNames) call writeOutDebug("CWD")
        
           r = CWDReal 

      end function 
               
      subroutine setCWD()
           character(MAX_PATH_LEN) :: r
           integer                 :: l    
           if (printRoutineNames) call writeOutDebug("setCWD")
        
           l = GetCurrentDirectory(260, CWDReal)
           CWDReal(l + 1:MAX_PATH_LEN) = ""

      end subroutine 

      function getDir(dir) result(dName)
           character(MAX_PATH_LEN)                 :: dname  
           character(260)                          :: d  

           character(*)                            :: dir
           logical                                 :: selected

           logical :: ok
           if (printRoutineNames) call writeOutDebug("getDir")
            
           ok    = browse_for_folder(getWordInCurrentLang('selectFolder'), dir, d)
           dname = trim(d) 

      end function  


      function FileDialog(dir, sav, typ) result(fname)
            character(*)                            :: dir
            character(MAX_PATH_LEN)                 :: fname  
            logical                                 :: sav
            integer                                 :: iflags, ind             
            character(25), dimension(9,3)           :: typeList         
            character(4)                            :: typ
            character(40)                           :: title, ftyp 
            logical                                 :: invert
            if (printRoutineNames) call writeOutDebug("FileDialog")

            typeList(1,1) = 'wave'
            typelist(1,2) = trim(getWordInCurrentLang('waveFiles')) //'|*.wav|'
            typelist(1,3) = getWordInCurrentLang('windowsWaveFile')

            typeList(2,1) = 'xxt '
            typelist(2,2) = trim(getWordInCurrentLang('tiaFiles')) //'(XXT)|*.xxt|'
            typelist(2,3) = getWordInCurrentLang('xerxesTiaFile')

            typeList(3,1) = 'vgm '
            typelist(3,2) = trim(getWordInCurrentLang('vgmFiles')) //'|*.vgm;*.vgz|'
            typelist(3,3) = getWordInCurrentLang('videoGameMusic')

            typeList(4,1) = 'xxa '
            typelist(4,2) = trim(getWordInCurrentLang('adlibFiles')) //'(XXA)|*.xxa|'
            typelist(4,3) = getWordInCurrentLang('xerxesAdlibFile')

            typeList(5,1) = 'bmp '
            typelist(5,2) = trim(getWordInCurrentLang('bitmapFiles')) //'|*.bmp|'
            typelist(5,3) = getWordInCurrentLang('windowsBitmapFile')

            typeList(6,1) = 'xxp '
            typelist(6,2) = trim(getWordInCurrentLang('bitmapFiles')) //'(XXP)|*.xxp|'
            typelist(6,3) = getWordInCurrentLang('xerxesBitmapFile')

            typeList(7,1) = 'xxo '
            typelist(7,2) = trim(getWordInCurrentLang('objectFiles')) //'|*.xxo|'
            typelist(7,3) = getWordInCurrentLang('xerxesObjectFile')

            typeList(8,1) = 'xxm '
            typelist(8,2) = trim(getWordInCurrentLang('mapFiles')) //'|*.xxm|'
            typelist(8,3) = getWordInCurrentLang('xerxesMapFile')

            typeList(9,1) = 'txt '
            typelist(9,2) = trim(getWordInCurrentLang('textFiles')) //'|*.txt|'
            typelist(9,3) = getWordInCurrentLang('textFile')

            iflags = 8 + 32

            title = ""

            invert = (getLang() /= LANG_ENG) 

            if (sav    .EQV. .TRUE.) then 
                iflags = iflags + 1
                title = getWordInCurrentLang("save")
            else
                title = getWordInCurrentLang("open")
            end if
            
            do ind = 1, size(typeList, 1), 1
               if (typeList(ind,1) == typ) then

                   if (invert) then
                        title = trim(typelist(ind,3)) // " " // trim(title)
                   else   
                        title = trim(title) // " " // typelist(ind,3)
                   end if
                   ftyp  = typelist(ind,2)
                   exit 
               end if
            end do

            fname = trim(CWD()) // '\' // trim(dir)
            !call displayDebug(fname)

            call WSelectFile(trim(ftyp), iflags, fname, trim(title))
            if (WinFoDialog(4) /= CommonOK) fname = ""  


      end function    

      subroutine dFile(fname)
            character(MAX_PATH_LEN)                 :: fname  
            integer                                 :: ios, unit
            if (printRoutineNames) call writeOutDebug("dFile")

            unit = 19

            open(unit=unit, file=fname  , &
                 status='old', action='readwrite', iostat=ios)

            if (ios == 0) then
                close(unit, status='delete')
            end if
      end subroutine 

      SUBROUTINE setSpeed(s)
           INTEGER(KIND = 1) :: s
           if (printRoutineNames) call writeOutDebug("setSpeed")

           speed = s
           timer = s 

           if (speed < (speedUpConst - 10)) speed = speedUpConst - speed
           if (speed >  speedUpConst - 1 )  speed = speedUpConst - 1  
           if (speed <  speedUpConst - 10)  speed = speedUpConst - 10  

           !call displayDebugNum(speed)  

      END SUBROUTINE setSpeed

      function getSpeed() result(r)
           integer(1)           :: r 
           if (printRoutineNames) call writeOutDebug("getSpeed")

           r = speed 

      end function    

      FUNCTION getScreenSize() result(scr)
          INTEGER(KIND=2), DIMENSION(2) :: scr
          INTEGER(KIND=1)               :: currMon
           if (printRoutineNames) call writeOutDebug("getScreenSize")

          currMon       = WInfoScreen(ScreenMonitor)
          scr(1)        = WInfoMonitor(MonitorWidth ,currMon )
          scr(2)        = WInfoMonitor(MonitorHeight,currMon )

      END FUNCTION  

      SUBROUTINE autoSizeScreen()
          if (printRoutineNames) call writeOutDebug("autoSizeScreen")

          call setScreenSize(getLastOK() + ID_AUTO)
      END SUBROUTINE 

      FUNCTION getLastOK() result(lastOK)
          INTEGER(KIND=1)               :: num, lastOK 
          INTEGER(KIND=2), DIMENSION(2) :: scr
          if (printRoutineNames) call writeOutDebug("getLastOK")

          scr    = getScreenSize()  

          lastOK = 0

          do num = 1, maxNumberOfScreenSizes, 1
             if (standards(num, 1) >= scr(1) .OR. standards(num, 2) >= scr(2)) exit
             lastOK = num
          end do   

      end function  

      function getScreenSizeId() result(r)
          integer(1)                     :: r  
          if (printRoutineNames) call writeOutDebug("getScreenSizeId")

          r = screenSize - ID_AUTO  

      end function   

      SUBROUTINE setScreenSize(id)
          integer                       :: id     
          INTEGER(KIND=1)               :: lastOK 
          !character(40)                 :: ttt
          if (printRoutineNames) call writeOutDebug("setScreenSize")

          lastOK = getLastOK()  
            
          !write(ttt, "(I0)") lastOK  
          !call displayDebug(ttt)  

          if (id > lastOK + ID_AUTO) id = lastOK + ID_AUTO

          screenSize = id  

          call WindowSizePos(width  = standards(id - ID_AUTO, 1), &
                             height = standards(id - ID_AUTO, 2))  
 
          call initRealScreen(standards(id - ID_AUTO, 1), &
                              standards(id - ID_AUTO, 2)) 

      END SUBROUTINE 

      FUNCTION getWindowDim() result(win)
          INTEGER(KIND=2), DIMENSION(4) :: win
          if (printRoutineNames) call writeOutDebug("getWindowDim")

          win(1) = WinfoWindow(WindowWidth)  
          win(2) = WinfoWindow(WindowHeight)  
          win(3) = WinfoWindow(WindowXPos)
          win(4) = WinfoWindow(WindowYPos)  

          !write(msgString, '(I0, "|", I0, "|", I0, "|", I0)') scr(1), scr(2), win(3), win(4)   
          !call displayDebug(msgString)  

      END FUNCTION 
  
      SUBROUTINE setResolutionMenu()
          INTEGER(KIND=2), DIMENSION(2) :: scr
          INTEGER(KIND=1)               :: num   
          if (printRoutineNames) call writeOutDebug("setResolutionMenu")

          scr    = getScreenSize()

          do num = 1, maxNumberOfScreenSizes, 1
             call WMenuSetState(num + ID_AUTO, iprop=ItemEnabled, ivalue=0)

             if (standards(num, 1) >= scr(1) .OR. standards(num, 2) >= scr(2)) cycle
 
             call WMenuSetState(num + ID_AUTO, iprop=ItemEnabled, ivalue=1)

          end do    

      END SUBROUTINE   

      function getTime() result(ret)
 
        !class(CounterTimer), intent(inout) :: this    
        real(8)                            :: ret
        type(T_LARGE_INTEGER)              :: t, freq
        integer(BOOL)                      :: rc   
        !character(40)                      :: msgString
        if (printRoutineNames) call writeOutDebug("getTime")

        rc = QueryPerformanceFrequency(freq)
        if (rc == 0) then
            call displayDebug("Failed to load Freq!") 
        end if

        rc = QueryPerformanceCounter(t)
        if (rc == 0) then 
            call displayDebug("Failed to load Counter!") 
        end if    

        ret = real(largeToInt64(t), 8) * 1.0d6 / real(largeToInt64(freq), 8)
        !write(msgString, '("ret: ", G0)') ret      
        !call displayDebug(msgString)  

      end function    

     function largeToInt64(li) result(v)
        use ifwin
        type(T_LARGE_INTEGER), intent(in) :: li
        integer(8)                       :: v
        if (printRoutineNames) call writeOutDebug("largeToInt64")
        
        v = ishft(int(li%HighPart, 8), 32) + &
            iand(int(li%LowPart, 8), 4294967295_8)
     end function

     function randInt(low, high) result(r)
          integer, intent(in) :: low, high
          integer             :: r
          real(8)             :: x
          character(60)       :: msgString          
          integer(8)          :: xx  
          if (printRoutineNames) call writeOutDebug("randInt")

          call random_number(x)
          xx = x * getTime() 
          r  = mod(abs(xx), high - low + 1) + low  

     end function

    function countCharInString(text, ch) result(c)
        character(*)             :: text
        character                :: ch
        integer                  :: ind, c

        if (printRoutineNames) call writeOutDebug("countCharInString")
        c = 0

        do ind = 1, len_trim(text), 1
           if (text(ind:ind) == ch) c = c + 1 
        end do

     end function

    function getNextPoz(text, ch, startPoz) result(newPoz)
        character(*)             :: text
        character                :: ch
        integer                  :: startPoz
        integer                  :: newPoz
        integer                  :: ind        
        if (printRoutineNames) call writeOutDebug("getNextPoz")

        newPoz = -1

        do ind = startPoz, len_trim(text), 1
           if (text(ind:ind) == ch) then        
               newPoz = ind 
               return
           end if                  
        end do

    end function 

    function f2bitsTo1Bit(v2bits) result (v1bit)
        
        INTEGER(2) :: v2bits
        INTEGER(1) :: v1bit
        if (printRoutineNames) call writeOutDebug("f2bitsTo1Bit")

        if (v2bits >= 128) then
            v1bit = v2bits  - 256
        else
            v1bit = v2bits 
        end if

    end function

    subroutine getNullTermString(s, d, offset, siz)

        integer(2), dimension(:), allocatable    :: d
        integer(8), intent(inout)                :: offset
        integer(8)                               :: siz, ind, num
        character(:), allocatable, intent(inout) :: s
        character(40)                            :: test

        !write(test, "(Z0, ' | ', Z0)") offset, siz

        !call displayDebug(test)       
        if (printRoutineNames) call writeOutDebug("getNullTermString")

        do ind = offset, siz, 2
           offset = offset + 2 
           if (d(ind) == 0 .AND. d(ind + 1) == 0) then
               exit 
           end if 
        
           num = d(ind) + d(ind + 1) * 256 
           
           s = s // char(num) 
        end do
    end subroutine

    subroutine getCompressedCSV(dbName, h, list)
        character(*), intent(in)                       :: dbName
        logical, intent(in)                            :: h
        type(allocStr), allocatable, intent(out)       :: list(:)
    
        integer(2), allocatable :: bytes(:)
        character(:), allocatable :: c
        integer(8) :: L, ind, startInd, endInd, insertNum
        integer    :: rc
        logical    :: header
    
        if (printRoutineNames) call writeOutDebug("getCompressedCSV")
    
        header = h
    
        call loadBinary(trim(CWD()) // "\data\" // &
                        trim(dbName) // ".xxc", bytes, L, .TRUE.)
    
        allocate(character(len = L) :: c, stat = rc)
    
        if (rc /= 0) then
            call displayDebug("Failed to allocate character for syntax bytes!")
            return
        end if
    
        do ind = 1, L
            c(ind:ind) = achar(bytes(ind))
        end do
    
        ! Count lines
    
        insertNum = merge(-1, 0, header)
    
        do ind = 1, L
            if (c(ind:ind) == achar(10) .OR. ind == L) then
                insertNum = insertNum + 1
            end if
        end do
    
        allocate(list(max(0_8, insertNum)), stat = rc)
    
        if (rc /= 0) then
            call displayDebug("Failed to allocate CSV list!")
            return
        end if
    
        ! Extract lines
    
        startInd  = 1
        insertNum = 0
    
        do ind = 1, L
    
            if (c(ind:ind) /= achar(10) .AND. ind /= L) cycle
    
            endInd = ind
    
            ! Remove LF
    
            if (c(endInd:endInd) == achar(10)) then
                endInd = endInd - 1
            end if
    
            ! Remove CR
    
            if (endInd >= startInd) then
                if (c(endInd:endInd) == achar(13)) then
                    endInd = endInd - 1
                end if
            end if
    
            if (header) then
                header = .FALSE.
            else
                insertNum = insertNum + 1
                list(insertNum)%str = c(startInd:endInd)
            end if
    
            startInd = ind + 1
    
        end do
    
    end subroutine


END MODULE subs


