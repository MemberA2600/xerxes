MODULE panels
    USE debugWindow
    USE engineConstants
    USE colors
    USE WINTERACTER
    USE RESID
    USE ImageFactory
    USE Screen
    USE winapis
    USE Tia
    USE inputreader
    USE dict
    USE subs

    IMPLICIT NONE

    PRIVATE
    PUBLIC                          :: drawPanels, initPanelImageFiles, passThings, setTextPanelActive, &
                                       setBigTextBuffer, checkBigTextBuffer, setAva, delAva

    logical, parameter              :: printRoutineNames = .FALSE.
    
    type(imageFile)                 :: panelAva, panelTop, panelBottom, panelText, &
                                       fontNames, fontSpeech, weatherPic

    logical                         :: bigTextActive = .FALSE., paused = .FALSE., pressedJoy2 = .FALSE.
    integer(1)                      :: mapTyp = MAP_WALKING, weatherSpriteIndex = 1

    integer(2)                      :: bigTextX, bigTextY, bigTextYP, startInd
    integer(2), parameter           :: bigtextFontRelativeYStartPoint = 40, &
                                       bigtextFontRelativeXStartPoint = 55, &
                                       bigtextFontMaxLines            = 7 , &
                                       avaTextDestFromBottom          = 29   

    character(:), allocatable       :: bigTextBuffer
    type(counterTimer)              :: bigTextTimer, weatherTimer

    integer(1), parameter           :: speechFontW = 9, speechFontH = 17, nameFontW = 9, nameFontH = 17, &
                                       avaStartXY = 29 
    integer(2)                      :: writeSpeed    
    character(NAME_MAX_LEN)         :: tiaName
    
    integer(2)                      :: textIndex
    integer(1)                      :: filter, weather, lastW = -1

    type Avatar
        type(imageFile)             :: img, bg
        integer(1)                  :: ind, mode = 0
        type(counterTimer)          :: timer, forceBlink
        character(NAME_MAX_LEN)     :: nextOne

    end type

    type AvaPanel
         integer(2)                 :: x, y, sleepX, sleepY, actX, actY
         character(NAME_MAX_LEN)    :: name = ""
         logical                    :: active   
         type(Avatar)               :: ava

         contains   
         
         procedure ::      drawName => drawName
         procedure ::      drawAva  => drawAva

    end type

    type(AvaPanel), dimension(3),   &
                    target          :: avaPanels
    type(AvaPanel), pointer         :: leftAva, middleAva, rightAva 
    contains

    subroutine drawAva(this, n)
        class(AvaPanel), intent(inout) :: this
        integer(1)                     :: n
        if (printRoutineNames) call writeOutDebug("drawAva")

        if (this%ava%mode == 0) return

        if (this%ava%timer%timerEnded()) then
            call this%ava%timer%timerRestart()

            select case(this%ava%mode)
            case (AVA_BLINKING)
                 if ((randInt(0, 255) > 253) .OR. this%ava%ind > 1 .OR. (this%ava%forceBlink%timerEnded())) then
                     if (this%ava%ind == 1) call this%ava%forceBlink%timerRestart()
                     this%ava%ind = this%ava%ind + 1
                 end if   
            case (AVA_SPEAKING)
                 ! Nothing
            case default
                 this%ava%ind = this%ava%ind + 1

            end select

            if (this%ava%ind > this%ava%img%img%numOfFrames) this%ava%ind = 1
            
        end if

        call this%ava%bg%addPartToScreenBuffer(1, LAYER_FOREGROUND, &
             this%x + avaStartXY, this%y + avaStartXY, filter, &
            (n - 1) * this%ava%img%img%width  + 1, n * this%ava%img%img%width, &
            1, this%ava%img%img%height)

        call this%ava%img%addToScreenBuffer(this%ava%ind, LAYER_FOREGROUND, &
             this%x + avaStartXY, this%y + avaStartXY, filter)

        if (weather == WEATHER_DAY_RAIN .OR. weather == WEATHER_NIGHT_RAIN) then
            if (weatherTimer%timerEnded()) then
                weatherSpriteIndex = weatherSpriteIndex + 1
                if (weatherSpriteIndex > weatherPic%img%numOfFrames) weatherSpriteIndex = 1
                call weatherTimer%timerRestart()
            end if

            call weatherPic%addToScreenBuffer(weatherSpriteIndex, LAYER_FOREGROUND, &
            this%x + avaStartXY, this%y + avaStartXY, NO_FILTER)
        end if

    end subroutine

    subroutine drawName(this)
        class(AvaPanel), intent(inout) :: this
        integer(2)                     :: startX, allY, fontInd, x, y
        integer(1)                     :: num

        if (printRoutineNames) call writeOutDebug("drawName")

        if (len_trim(this%name)            == 0) return

        startX = this%x + (panelAva%img%width  / 2) - ((len_trim(this%name) * nameFontW) / 2)
        allY   = this%y +  panelAva%img%height - avaTextDestFromBottom 

        do num = 1, len_trim(this%name), 1
           fontInd = getFontIndex(this%name(num:num))

           if (fontInd > 0) then
              x = mod(fontInd - 1, 16) *  nameFontW + 1
              y = ((fontInd - 1) / 16) * (nameFontH + 1) + 1

              call fontNames%addPartToScreenBuffer(1, LAYER_FOREGROUND, &
                   startX + ((num - 1) * nameFontW), allY, NO_FILTER, &
                   x, x + nameFontW - 1, y, y + nameFontH - 1)            
           end if
        end do

    end subroutine

    subroutine setAva(num, name, picName, bgName, nextOne)
        integer(1)              :: num
        character(*)            :: name, picName, bgName, nextOne
        character(NAME_MAX_LEN) :: n  
        if (printRoutineNames) call writeOutDebug("setAva")

        avaPanels(num)%active = .TRUE.

        n = getWordInCurrentLang(name)

        if (n == "!!!") then
            avaPanels(num)%name = name
        else
            avaPanels(num)%name = n
        end if
   
        call setAvaImg(  num, getMode(picName), picName)

        avaPanels(num)%ava%bg%name     = "AvaBG" // bgName
        avaPanels(num)%ava%bg%nameLen  = len_trim(avaPanels(num)%ava%bg%name)
        avaPanels(num)%ava%bg%fileName = trim(avaPanels(num)%ava%bg%name) // ".xxp"
        call avaPanels(num)%ava%bg%loadImage()        

        avaPanels(num)%ava%nextOne = nextOne
    end subroutine

    function getMode(n) result(r)
        character(*)            :: n        
        integer(1)              :: r

        r = AVA_NORMAL

        if (stringHas(n, "Speak")) r = AVA_SPEAKING
        if (stringHas(n, "Blink")) r = AVA_BLINKING

        !call writeOutData(trim(n), r)

    end function

    subroutine setAvaImg(num, mode, picName)
        integer(1)              :: mode, num
        character(*)            :: picName
        if (printRoutineNames) call writeOutDebug("setAvaImg")

        avaPanels(num)%ava%ind     = 1
        avaPanels(num)%ava%mode    = mode
        if (mode == AVA_SPEAKING) then
            call avaPanels(num)%ava%timer%timerStart(getTimerTime())
        else
            call avaPanels(num)%ava%timer%timerStart(PERFECT_WAIT)
        end if

        if (mode == AVA_BLINKING) &
        call avaPanels(num)%ava%forceBlink%timerStart(PERFECT_WAIT * 750)

        avaPanels(num)%ava%img%name     = "Ava" // picName 
        avaPanels(num)%ava%img%nameLen  = len_trim(avaPanels(num)%ava%img%name)
        avaPanels(num)%ava%img%fileName = trim(avaPanels(num)%ava%img%name) // ".xxp"

        call avaPanels(num)%ava%img%loadImage()
    end subroutine 

    subroutine delAva(num)
        integer(1)          :: num, ind
        if (printRoutineNames) call writeOutDebug("delAva")

        do ind = 1, 3, 1
           if (ind == num .OR. num == 0) then 
               avaPanels(num)%active = .FALSE. 
           end if 
        end do

    end subroutine

    subroutine speak(mode)
        integer(1) :: num
        logical    :: mode        

        do num = 1, 3, 1 
           if (avaPanels(num)%ava%mode == AVA_SPEAKING) then
               if (mode) then   
                   if (avaPanels(num)%ava%ind == 1) then
                       avaPanels(num)%ava%ind = randInt(2, avaPanels(num)%ava%img%img%numOfFrames)
                   else
                       avaPanels(num)%ava%ind = 1
                   end if  
               else
                   if (avaPanels(num)%ava%nextOne /= "") & 
                   call setAvaImg(num, getMode(avaPanels(num)%ava%nextOne), avaPanels(num)%ava%nextOne)
               end if
            end if
        end do
    
    end subroutine

    subroutine drawText()
        integer(2) :: currentX, currentY
        integer(2) :: ind, fontInd, x, y, lineCount, firstNewLine
        integer(1) :: rc
        if (printRoutineNames) call writeOutDebug("drawText")
    
        if (getInGameControl(IND_JOY_BUTTON2)) then
            if (.not. pressedJoy2) then
                pressedJoy2 = .TRUE.
                
                if (allocated(bigTextBuffer)) then
                    deallocate(bigTextBuffer, stat = rc)
                    if (rc /= 0) call displayDebug("Failed to deallocate Big Text Buffer!")
                end if

                bigTextActive = .FALSE.
                call speak(.FALSE.)
            end if
        else
            pressedJoy2 = .FALSE.
        end if
    
        if (.not. allocated(bigTextBuffer)) return
        if (textIndex == len_trim(bigTextBuffer)) call speak(.FALSE.)

        currentY     = bigTextY + bigtextFontRelativeYStartPoint
        currentX     = bigTextX + bigtextFontRelativeXStartPoint
        lineCount    = 1
        firstNewLine = 0

        if (getInGameControl(IND_JOY_BUTTON1)) then
            if (textIndex < len_trim(bigTextBuffer)) then
                textIndex = textIndex + 5
                if (textIndex > len_trim(bigTextBuffer)) then
                    textIndex = len_trim(bigTextBuffer)
                else
                    call speak(.TRUE.)
                end if

                call bigTextTimer%timerRestart()
            end if
        else
            if (bigTextTimer%timerEnded() .AND. &
                textIndex < len_trim(bigTextBuffer)) then
        
                textIndex = textIndex + 1
        
                if (tiaName /= "") call playTIAbyName(tiaName, 0)
        
                call bigTextTimer%timerRestart()
                call speak(.TRUE.)
            end if
            
        end if    

        do ind = startInd, textIndex, 1
    
            if (bigTextBuffer(ind:ind) == "|") then
                currentX = bigTextX + bigtextFontRelativeXStartPoint
                currentY = currentY + speechFontH + 1
                lineCount = lineCount + 1
                if (firstNewLine == 0) firstNewLine = ind

                if (lineCount > bigtextFontMaxLines) startInd = firstNewLine + 1

                cycle
            end if

            fontInd = getFontIndex(bigTextBuffer(ind:ind))
    
            if (fontInd > 0) then
    
                x = mod(fontInd - 1, 16) *  speechFontW + 1
                y = ((fontInd - 1) / 16) * (speechFontH + 1) + 1
    
                call fontSpeech%addPartToScreenBuffer( &
                    1, LAYER_FOREGROUND, currentX, currentY, NO_FILTER, &
                    x, x + speechFontW - 1, y, y + speechFontH - 1)
    
                currentX = currentX + speechFontW + 1
    
                if (currentX > bigTextX + panelText%img%width - &
                    speechFontW - bigtextFontRelativeXStartPoint) then
    
                    currentX  = bigTextX + bigtextFontRelativeXStartPoint
                    currentY  = currentY + speechFontH + 1
                    lineCount = lineCount + 1
                    if (firstNewLine == 0) firstNewLine = ind

                    if (lineCount > bigtextFontMaxLines) startInd = firstNewLine + 1

                end if
            end if
        end do
    
    end subroutine

    function getFontIndex(c) result(r)
        character(1), intent(in) :: c
        integer(2)               :: r  
        character(*), parameter :: fontChars = &
            "0123456789abcdef" // &
            "ghijklmnopqrstuv" // &
            "wxyzáéóöõúüûäßAB" // &
            "CDEFGHIJKLMNOPQR" // &
            "STUVWXYZÁÉÓÖÕÚÜÛ" // &
            "Ä:;?!""%&'()+-,./" // &
            achar(92) // "_ "

        if (printRoutineNames) call writeOutDebug("getFontIndex")

    
        r = int(index(fontChars, c), 2)
    
    end function

    function checkBigTextBuffer() result(r)
        logical     :: r

        if (printRoutineNames) call writeOutDebug("checkBigTextBuffer")
        r = .FALSE.
    
        if (allocated(bigTextBuffer)) r = (len_trim(bigTextBuffer) > 0 .OR. (bigTextTimer%timerEnded()))

    end function

    function getTimerTime() result(r)
        integer         :: r

        if (printRoutineNames) call writeOutDebug("getTimerTime")

        r = (writeSpeed + 1) * PERFECT_WAIT * 5

    end function

    subroutine setBigTextBuffer(text, ws, tia)
        character(*)                :: text, tia
        integer(1)                  :: rc, num
        integer(2)                  :: ws    
        logical                     :: inp

        if (printRoutineNames) call writeOutDebug("setBigTextBuffer")

        if (allocated(bigTextBuffer)) then
           deallocate(bigTextBuffer, stat = rc) 
           if (rc /= 0) call displayDebug("Failed to deallocate bigTextBuffer!") 
        end if 

        writeSpeed    = ws
        bigTextBuffer = text
        tiaName       = tia
        textIndex     = 0
        startInd      = 1

        call bigTextTimer%timerStart(getTimerTime())

        do num = 1, 3, 1
           if (avaPanels(num)%ava%mode == AVA_SPEAKING) then
               call avaPanels(num)%ava%timer%timerStart(getTimerTime()) 
           end if 
        end do

    end subroutine

    subroutine setTextPanelActive(c)
        logical             :: c
        if (printRoutineNames) call writeOutDebug("setTextPanelActive")

        bigTextActive = c

    end subroutine

    subroutine passThings(m, p, f, w)
        logical    :: p
        integer(1) :: m, f, w
        if (printRoutineNames) call writeOutDebug("passThings")

        mapTyp  = m
        paused  = p
        filter  = f
        weather = w 

        if (w /= lastW ) then
            if (w == WEATHER_DAY_RAIN .OR. w == WEATHER_NIGHT_RAIN) then
                weatherPic%name     = "AvaWERain"
                weatherPic%nameLen  = len_trim(weatherPic%name) 
                weatherPic%fileName = trim(weatherPic%name) // ".xxp" 
                call weatherPic%loadImage()
                call weatherTimer%timerStart(PERFECT_WAIT / 3 * getSpeed())
                weatherSpriteIndex = 1
            end if
            lastW = w
        end if

    end subroutine

    subroutine initPanelImageFiles()
        integer(1)            :: num
        integer(1), parameter :: distance = 15

        if (printRoutineNames) call writeOutDebug("initImageFiles")

        panelAva%name         = "PanelAva"
        panelAva%nameLen      = len_trim(panelAva%name)
        panelAva%fileName     = trim(panelAva%name) // ".xxp"

        panelTop%name         = "PanelTop"
        panelTop%nameLen      = len_trim(panelTop%name)
        panelTop%fileName     = trim(panelTop%name) // ".xxp"

        panelBottom%name      = "PanelBottom"
        panelBottom%nameLen   = len_trim(panelBottom%name)
        panelBottom%fileName  = trim(panelBottom%name) // ".xxp"

        panelText%name        = "PanelText"
        panelText%nameLen     = len_trim(panelText%name)
        panelText%fileName    = trim(panelText%name) // ".xxp"

        fontNames%name        = "FontNames"
        fontNames%nameLen     = len_trim(fontNames%name)
        fontNames%fileName    = trim(fontNames%name) // ".xxp"

        fontSpeech%name       = "FontSpeech"
        fontSpeech%nameLen    = len_trim(fontSpeech%name)
        fontSpeech%fileName   = trim(fontSpeech%name) // ".xxp"

        call panelAva%loadImage()
        call panelTop%loadImage()
        call panelBottom%loadImage()
        call panelText%loadImage()
        call fontNames%loadImage()
        call fontSpeech%loadImage()

        bigTextX  = (WOfScreenBuffer / 2) - (panelText%img%width / 2) 
        bigTextYP =  HOfScreenBuffer - panelText%img%height
        bigTextY  =  HOfScreenBuffer

        leftAva   => avaPanels(1)
        middleAva => avaPanels(2)
        rightAva  => avaPanels(3)

        leftAva%sleepX   = panelAva%img%width  * -1
        leftAva%sleepY   = distance
        leftAva%actY     = leftAva%sleepY
        leftAva%actX     = distance 

        rightAva%sleepX  = WOfScreenBuffer 
        rightAva%sleepY  = distance
        rightAva%actY    = rightAva%sleepY
        rightAva%actX    = WOfScreenBuffer - distance - panelAva%img%width 

        middleAva%sleepX = (WOfScreenBuffer / 2) - (panelAva%img%width / 2) 
        middleAva%sleepY = panelAva%img%height * -1        
        middleAva%actX   = middleAva%sleepX
        middleAva%actY   = distance

        do num = 1, 3, 1
           avaPanels(num)%active = .FALSE. 
           avaPanels(num)%x        = avaPanels(num)%sleepX
           avaPanels(num)%y        = avaPanels(num)%sleepY
           avaPanels(num)%name     = "" 
           avaPanels(num)%ava%mode = AVA_NONE 
        end do
        
    end subroutine

    subroutine drawPanels()
        integer(1)             :: pixelSpeed, num

        if (printRoutineNames) call writeOutDebug("drawPanels")

        if (paused .EQV. .FALSE.) then
            bigTextActive    = .FALSE. 
            leftAVA%active   = .FALSE.
            middleAVA%active = .FALSE.   
            rightAVA%active  = .FALSE.
        end if

        if ((leftAVA%active) .OR. (middleAVA%active) .OR. (rightAVA%active)) then
            bigTextActive = .TRUE. 
        end if

        pixelSpeed = calcPixelSpeed(bigTextYP - bigTextY, 2) 

        if (bigTextActive) then
            if (bigTextY > bigTextYP)       bigTextY = bigTextY - pixelSpeed           
        else
            if (bigTextY < HOfScreenBuffer) bigTextY = bigTextY + pixelSpeed             
        end if
        
        call panelText%addToScreenBuffer(1, LAYER_FOREGROUND, bigTextX, bigTextY, NO_FILTER)

        if (bigTextY == bigTextYP) call drawText()

        do num = 1, 3, 1
        
            if (avaPanels(num)%active) then
        
                call movePanelAxis(avaPanels(num)%x, &
                                   avaPanels(num)%actX)
        
                call movePanelAxis(avaPanels(num)%y, &
                                   avaPanels(num)%actY)
        
            else
        
                call movePanelAxis(avaPanels(num)%x, &
                                   avaPanels(num)%sleepX, &
                                   avaPanels(num)%actX)
        
                call movePanelAxis(avaPanels(num)%y, &
                                   avaPanels(num)%sleepY, &
                                   avaPanels(num)%actY)
            end if
               
            call avaPanels(num)%drawAva(num) 
            call panelAva%addToScreenBuffer(1, LAYER_FOREGROUND, &
                 avaPanels(num)%x, avaPanels(num)%y, NO_FILTER)
            call avaPanels(num)%drawName()

        end do

    end subroutine

    function calcPixelSpeed(inp, div) result(pixelSpeed)
        integer(1)            :: pixelSpeed, div
        integer(1), parameter :: multi = 30
        integer(2)            :: inp, speed
        if (printRoutineNames) call writeOutDebug("calcPixelSpeed")
    
        speed = abs(inp / div)
        speed = min(speed, div * multi)
        speed = max(speed, 1)
    
        pixelSpeed = int(speed, 1)
    
    end function

    subroutine movePanelAxis(pos, destination, origin)
        integer(2), intent(inout)        :: pos
        integer(2), intent(in)           :: destination
        integer(2), intent(in), optional :: origin
        integer(1)                       :: pixelSpeed
    
        if (pos == destination) return
    
        if (present(origin)) then
            pixelSpeed = calcPixelSpeed(pos - origin, 2)
        else
            pixelSpeed = calcPixelSpeed(destination - pos, 2)
        end if
    
        if (pos < destination) then
            pos = min(pos + pixelSpeed, destination)
        else
            pos = max(pos - pixelSpeed, destination)
        end if
    
    end subroutine

END MODULE panels
