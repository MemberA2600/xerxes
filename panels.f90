MODULE panels
    USE debugWindow
    USE engineConstants
    USE colors
    USE WINTERACTER
    USE RESID
    USE ImageFactory
    USE Screen

    IMPLICIT NONE

    PRIVATE
    PUBLIC                          :: drawPanels, initPanelImageFiles, passThings, setTextPanelActive

    logical, parameter              :: printRoutineNames = .FALSE.
    
    type(imageFile)                 :: panelAva, panelTop, panelBottom, panelText, &
                                       fontNames, fontSpeech

    logical                         :: bigTextActive = .FALSE., paused = .FALSE.
    integer(1)                      :: mapTyp = MAP_WALKING

    integer(2)                      :: bigTextX, bigTextY, bigTextYP 

    contains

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
