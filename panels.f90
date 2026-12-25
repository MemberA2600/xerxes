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

    IMPLICIT NONE

    PRIVATE
    PUBLIC                          :: drawPanels, initPanelImageFiles, passThings, setTextPanelActive, &
                                       setBigTextBuffer, checkBigTextBuffer

    logical, parameter              :: printRoutineNames = .FALSE.
    
    type(imageFile)                 :: panelAva, panelTop, panelBottom, panelText, &
                                       fontNames, fontSpeech

    logical                         :: bigTextActive = .FALSE., paused = .FALSE., pressedJoy2 = .FALSE.
    integer(1)                      :: mapTyp = MAP_WALKING

    integer(2)                      :: bigTextX, bigTextY, bigTextYP, startInd
    integer(2), parameter           :: bigtextFontRelativeYStartPoint = 40, &
                                       bigtextFontRelativeXStartPoint = 55, &
                                       bigtextFontMaxLines            = 7  

    character(:), allocatable       :: bigTextBuffer
    type(counterTimer)              :: bigTextTimer

    integer(1), parameter           :: speechFontW = 9, speechFontH = 17
    integer(2)                      :: writeSpeed    
    character(NAME_MAX_LEN)         :: tiaName
    
    integer(2)                      :: textIndex

    contains

    subroutine drawText()
        integer(2) :: currentX, currentY
        integer(2) :: ind, fontInd, x, y, lineCount, firstNewLine
        integer(1) :: rc
    
        if (getInGameControl(IND_JOY_BUTTON2)) then
            if (.not. pressedJoy2) then
                pressedJoy2 = .TRUE.
                
                if (allocated(bigTextBuffer)) then
                    deallocate(bigTextBuffer, stat = rc)
                    if (rc /= 0) call displayDebug("Failed to deallocate Big Text Buffer!")
                end if

                bigTextActive = .FALSE.
            end if
        else
            pressedJoy2 = .FALSE.
        end if
    
        if (.not. allocated(bigTextBuffer)) return
    
        currentY     = bigTextY + bigtextFontRelativeYStartPoint
        currentX     = bigTextX + bigtextFontRelativeXStartPoint
        lineCount    = 1
        firstNewLine = 0

        if (getInGameControl(IND_JOY_BUTTON1)) then
            if (textIndex < len_trim(bigTextBuffer)) then
                textIndex = textIndex + 5
                if (textIndex > len_trim(bigTextBuffer)) textIndex = len_trim(bigTextBuffer)
                call bigTextTimer%timerRestart()
            end if
        else
            if (bigTextTimer%timerEnded() .AND. &
                textIndex < len_trim(bigTextBuffer)) then
        
                textIndex = textIndex + 1
        
                if (tiaName /= "") call playTIAbyName(tiaName, 0)
        
                call bigTextTimer%timerRestart()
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
    
        r = int(index(fontChars, c), 2)
    
    end function

    function checkBigTextBuffer() result(r)
        logical     :: r

        if (printRoutineNames) call writeOutDebug("checkBigTextBuffer")
        r = .FALSE.
    
        if (allocated(bigTextBuffer)) r = (len_trim(bigTextBuffer) > 0 .OR. (bigTextTimer%timerEnded()))

    end function

    subroutine setBigTextBuffer(text, ws, tia)
        character(*)                :: text, tia
        integer(1)                  :: rc
        integer(2)                  :: ws    
        logical                     :: inp

        if (allocated(bigTextBuffer)) then
           deallocate(bigTextBuffer, stat = rc) 
           if (rc /= 0) call displayDebug("Failed to deallocate bigTextBuffer!") 
        end if 

        writeSpeed    = ws
        bigTextBuffer = text
        tiaName       = tia
        textIndex     = 0
        startInd      = 1

        call bigTextTimer%timerStart((writeSpeed + 1) * PERFECT_WAIT * 5)

    end subroutine

    subroutine setTextPanelActive(c)
        logical             :: c
        if (printRoutineNames) call writeOutDebug("setTextPanelActive")

        bigTextActive = c

    end subroutine

    subroutine passThings(m, p)
        logical    :: p
        integer(1) :: m
        if (printRoutineNames) call writeOutDebug("passThings")

        mapTyp = m
        paused = p

    end subroutine

    subroutine initPanelImageFiles()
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

    end subroutine

    subroutine drawPanels()
        integer(1)             :: pixelSpeed         

        if (printRoutineNames) call writeOutDebug("drawPanels")

        if (paused .EQV. .FALSE.) then
            bigTextActive = .FALSE. 
        end if

        pixelSpeed = calcPixelSpeed(bigTextYP - bigTextY, 2) 

        if (bigTextActive) then
            if (bigTextY > bigTextYP)       bigTextY = bigTextY - pixelSpeed           
        else
            if (bigTextY < HOfScreenBuffer) bigTextY = bigTextY + pixelSpeed             
        end if
        
        call panelText%addToScreenBuffer(1, LAYER_FOREGROUND, bigTextX, bigTextY, NO_FILTER)

        if (bigTextY == bigTextYP) call drawText()

    end subroutine

    function calcPixelSpeed(inp, div) result(pixelSpeed)
        integer(1)                :: pixelSpeed, div
        integer(1), parameter     :: multi = 30         
        integer(2)                :: inp       

        if (printRoutineNames) call writeOutDebug("calcPixelSpeed")

        pixelSpeed = inp / div

        if (pixelSpeed < 0)             pixelSpeed = pixelSpeed * -1

        if (pixelSpeed > div * multi) pixelSpeed = div * multi
        if (pixelSpeed < 1)             pixelSpeed = 1

    end function 

END MODULE panels
