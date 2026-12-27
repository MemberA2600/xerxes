!
!     Xerxes Retro Video
!     Game Engine
!
!
      PROGRAM XERXES
!
! Use of the WINTERACTER module is compulsory
!
      USE WINTERACTER
      USE RESID
      USE debugWindow
      USE subs  
      USE colors
      USE engineConstants  
      USE screen
      USE winAPIs
      USE DATALOADER
      USE KERNEL32
      USE WINMM
      USE wavePlayer  
      USE TIA
      USE folderParser
      USE vgm  
      USE adlib  
      USE threadMaster
      use IFWIN
      USE wavePlayerWindow  
      USE inpout  
      USE inputReader
      USE config  
      USE imagefactory  
      USE sprite7up
      USE dict  
      USE gameObject  
      USE gameMap  
      USE triggerAction  
      USE areas
      USE panels

      IMPLICIT NONE
!
! Declare variables to be returned by WMessage
!
      INTEGER                                            :: ITYPE
      TYPE(WIN_MESSAGE)                                  :: MESSAGE
      INTEGER(KIND=2), DIMENSION (2)                     :: scr
      LOGICAL                                            :: editMode, mapEditorActive = .FALSE., firstTime = .TRUE.
      CHARACTER(20)                                      :: msgString
      INTEGER                                            :: intDummy, beepF
      integer(1)                                         :: currMon, lastMon
      CHARACTER(NAME_MAX_LEN), dimension(:), allocatable :: list  
      CHARACTER(1)                                       :: txtDummy  

      !INTEGER(2), dimension(:), allocatable :: tiaTestData  
      !TYPE(TIASfx)                          :: tester  
      !TYPE(var)                      ::  var1, var2  
!
! Initialise Winteracter
!

      inquire(file="xerxes.f90", exist=editMode)
      !editmode = .FALSE.  
      if (editMode .EQV. .FALSE.) call WMenuSetState(ID_DEV, ItemEnabled, 0)  

      CALL setCWD() 
      CALL setdbgBin(CWD()) 
      CALL start256Timer()  
      CALL WInitialise()
      CALL IGrColourModel(24,ColModelDef)
      CALL WBitmapAlloc(1)

!
! Open the root window with a status bar and menu
!
      CALL WindowOpen(FLAGS =SysMenuOn+MinButton+StatusBar+FixedSizeWin, &
                      MENUID=IDM_MAIN,                                   &
                      TITLE ='Xerxes',                                   &
                      ncol256=128 )
      CALL deleteOldDebug()
      CALL getCPUInfo()  
      CALL generateColors() 
      scr  = getScreenSize()
      call autoSizeScreen()  

      call initScreenBuff(layerNum)  
      call initBlockMaps (layerNum, wOfScreenBuffer * 2, hOfScreenBuffer * 2)  

      call WMEssageEnable(BorderSelect, Enabled)
      !CALL WMessageEnable(KeyDown,Enabled)

      CALL IGrArea(0.0,0.0,1.0,1.0)
      CALL IGrAreaClear() 
      CALL IGrPlotMode(' ')  
      call setSpeed(speedUpConst - 5)
      CALL WMessageTimer(1000/MFPS,IREPEAT=Enabled)  
      call WindowClear(RGB=RGB_BLACK)

      call random_seed() 

      call initSpriteNameListPointers()  
      call openAllOuts()    
      call initWavChannels()
      call loadFolders() 

      call openIODLL() 
      call openJoyDLL()   
      call loadSyntax()  
!
!     Call config inits  
!
      call resetSoundSettings()  
      call sendTheValues()  
      call restoreKeyButtons()
      call restoreJoyButtons()
!
!   Start threads
!
      call initThreadList()
      call addThread("playAdlib"       , playAdlibT       )   
      call addThread("playMusic"       , playMusicT       )    
      call addThread("allOthers"       , allOthersT)   

!
!    Put tests here!  
!

      !call displayDebugNum(strToNum("5"))  
      !call displayDebugNum(strToNum("  33 "))  
      !call displayDebugNum(strToNum(" 31025   "))  

      !call var1%setAsInt (69)
      !call var2%setAsChar("Pacal:")
          
      !call displayDebugNumTxt(trim(var2%getAsChar()), &
      !                        var1%getAsInt())

      !call displayDebugNum(getScreenSizeId())  
      !call openVGM()  
      !call displayDebug(trim(CWD()) // "!!")  

      !write(msgString, '(I0)') shortWaitMask2Code(Z'0D') - Z'70' + 1
      !call displayDebug(msgString) 
      !call playAdlibbyName("ultima")   

       !if (inpOutTest() .EQV. .TRUE.) then
       !    call displayDebug("It works!") 
       !else
       !    call displayDebug("It tells you to f*** off!") 
       !end if  

       !call loadBMP() 

       !call loadAllInFolder() 
!
!   Load the config!
!
     call loadConfig()
     call setMenuLabels()

     !call displayDebugNum(getSpeed())
     currMon = getLastOK()
!
!   Main message loop
!
      DO                                 ! Loop until user terminates
        if (firstTime) then
           if (allOpened()) then 
               if (editMode .EQV. .TRUE.) then
                   if (editMode) call playTIAbyName("StartUp", 0)  
                   call WMenuSetState(ID_DEV, ItemEnabled, 1)  
               else             
                    call prepareStartGame()
               end if 
               call WMenuSetState(ID_SoundInput, ItemEnabled, 1)  

           firstTime = .FALSE. 
           end if
        END IF  
        
        lastMon = currMon
        currMon = getLastOK()

        if ( currMon  /= lastMon ) then
             call autoSizeScreen() 
        end if

        CALL WMessagePeek(ITYPE,MESSAGE)   
        CALL setUpTo256()

        SELECT CASE (ITYPE)
          CASE (TimerExpired) 
            CALL setResolutionMenu() 
            CALL buffer2Real() 

          CASE (BorderSelect,Expose,Resize)
            call buffer2Real()

          CASE (MenuSelect)              ! Menu item selected
            SELECT CASE (MESSAGE%VALUE1)
              CASE (ID_AUTO)             ! Exit program (menu option)
                    call autoSizeScreen()  
              CASE (ID_320x240:ID_2048x1536)  
                    call setScreenSize(MESSAGE%VALUE1) 
                    call saveConfig()  
                    call initMapTimer()
              CASE (ID_SPEED)  
                    call setSpeedScreen(editMode) 
                    call saveConfig()               
              CASE (ID_TIA_Noiser)              
                    call tiaMaker()
                    call dropTIAList() 
                    call getFolder("tia"  , "xxt") 
              CASE (ID_VGM2XXA)              
                    call vgmConverter() 
                    call dropAdlibList()     
                    call getFolder("adlib", "xxa")
              CASE (ID_SoundSettings)              
                    call soundSettings()
                    call saveConfig() 
              CASE (ID_InputSettings)
                    call inputWindow()  
                    call saveConfig()
              CASE (ID_BMP2XXP)
                    call bitMapWindow()  
                    call dropImageList()     
                    call getFolder("img", "xxp")
              CASE (ID_DisplayPalette)
                    call displayPalette()  
              CASE (ID_ObjManager)
                    call objManagerWindow()
                    call dropObjList()
                    call getFolder("obj", "xxo")

              CASE (ID_STARTMAPEDITOR)
                    if (openBasicSettingsWindow(.TRUE.) == 1) then
                        editMode        = .FALSE.
                        mapEditorActive = .TRUE.
                    end if

              CASE (ID_MAPEDITOR_BASICS)  
                    intDummy = openBasicSettingsWindow(.FALSE.)
              CASE (ID_SAVEMAP)  
                    call saveMap()
              CASE (ID_LOADMAP)  
                    intDummy = loadMap()
              CASE (ID_ExitMapEditor)
                    call closeMapEditor()

                    editMode        = .TRUE.
                    mapEditorActive = .FALSE.

              CASE (ID_ADD_UNIT)
                    call UnitChooser()

              CASE (ID_STARTGAME)
                    call prepareStartGame()

              CASE (ID_ENGLISH:ID_DEUTSCH)
                    call setLang(MESSAGE%VALUE1 - ID_ENGLISH) 
                    call saveConfig() 
                    call setMenuLabels()

              CASE (ID_SELECT_NONE:ID_SELECT_UNIT)
                    call setSelection(MESSAGE%VALUE1 - ID_SELECT_NONE)

              CASE (ID_TRIGGERS)
                    call triggerActionWindow(TRIGGER_MODE, getMapTyp())

              CASE (ID_ACTIONS)
                    call triggerActionWindow(ACTION_MODE , getMapTyp())
              CASE (ID_AREASETTER)
                    call getAllActionNames(list)
                    call areaSetterWindow(list)
          END SELECT 

          CASE (CloseRequest)            ! Close window (e.g. Alt/F4)
            EXIT   

        END SELECT
        if (editMode .EQV. .FALSE.) then 
            call WMenuSetState(ID_DEV      , ItemEnabled, 0)  

            if (mapEditorActive .EQV. .TRUE.) then
                ! Map Editor
                call WMenuSetState(ID_MAPEDITOR, ItemEnabled, 1)  
                !call searchForDeadUnits()
                call doThingsOnMapEditor()    
            else
                ! Playing the Game
                call WMenuSetState(ID_MAPEDITOR, ItemEnabled, 0)  
                call runGameLogic()    

            end if

            call putSpritesOnBuffer(mapEditorActive)
        else
            call WMenuSetState(ID_DEV, ItemEnabled      , 1)  
            call WMenuSetState(ID_MAPEDITOR, ItemEnabled, 0)  
           
        end if

      END DO
      CALL WindowClose()                 ! Remove program window

      call closeIODLL()  
      !call closeJoyDLL()  
      call closeAllThreads()
      call closeAllOuts()  

      STOP

      CONTAINS  

      subroutine prepareStartGame()
            editMode        = .FALSE.
            mapEditorActive = .FALSE.
            call initPanelImageFiles()
            call disableSolidity("Area")                    
            call loadMapByNameAndRunIt(firstMap)
      end subroutine  

      subroutine setMenuLabels()
            call WMenuSetString(ID_SoundInput       , trim(getWordInCurrentLang( "settings"           )))
            call WMenuSetString(ID_SCREENSIZE       , trim(getWordInCurrentLang( "resolution"         )))
            call WMenuSetString(ID_SPEED            , trim(getWordInCurrentLang( "gameSpeed"          )))
            call WMenuSetString(ID_SoundSettings    , trim(getWordInCurrentLang( "sfxMusic"           )))
            call WMenuSetString(ID_InputSettings    , trim(getWordInCurrentLang( "keyboardController" )))
            call WMenuSetString(ID_DEV              , trim(getWordInCurrentLang( "development"        )))
            call WMenuSetString(ID_TIA_Noiser       , trim(getWordInCurrentLang( "tiaNoiseMaker"      )))
            call WMenuSetString(ID_VGM2XXA          , trim(getWordInCurrentLang( "vgmToXXA"           )))
            call WMenuSetString(ID_BMP2XXP          , trim(getWordInCurrentLang( "bmpToXXP"           )))
            call WMenuSetString(ID_DisplayPalette   , trim(getWordInCurrentLang( "displayPalette"     )))
            call WMenuSetString(ID_LANG             , trim(getWordInCurrentLang( "language"           )))
            call WMenuSetString(ID_STARTGAME        , trim(getWordInCurrentLang( "startGame"          )))
            call WMenuSetString(ID_auto             , trim(getWordInCurrentLang( "auto"               )))
            call WMenuSetString(ID_objManager       , trim(getWordInCurrentLang( "objManager"         )))
            call WMenuSetString(ID_StartMapEditor   , trim(getWordInCurrentLang( "startMapEditor"     )))
            call WMenuSetString(ID_MapEditor        , trim(getWordInCurrentLang( "mapEditor"          )))
            call WMenuSetString(ID_MAPEDITOR_BASICS , trim(getWordInCurrentLang( "basicSettings"      )))
            call WMenuSetString(ID_ADD_UNIT         , trim(getWordInCurrentLang( "addUnit"            )))
            call WMenuSetString(ID_SELECT           , trim(getWordInCurrentLang( "select"             )))
            call WMenuSetString(ID_SELECT_NONE      , trim(getWordInCurrentLang( "clearSelection"     )))
            call WMenuSetString(ID_SELECT_FLOOR     , trim(getWordInCurrentLang( "selectFloor"        )))
            call WMenuSetString(ID_SELECT_UNIT      , trim(getWordInCurrentLang( "selectUnit"         )))
            call WMenuSetString(ID_SELECT_DECORATION, trim(getWordInCurrentLang( "selectDecoration"   )))
            call WMenuSetString(ID_LOADMAP          , trim(getWordInCurrentLang( "mapLoad   "         )))
            call WMenuSetString(ID_SAVEMAP          , trim(getWordInCurrentLang( "mapSave"            )))
            call WMenuSetString(ID_TRIGGERS         , trim(getWordInCurrentLang( "manageTriggers"     )))
            call WMenuSetString(ID_ACTIONS          , trim(getWordInCurrentLang( "manageActions"      )))
            call WMenuSetString(ID_AREASETTER       , trim(getWordInCurrentLang( "areaSetter"         )))

      end subroutine  

      subroutine loadFolders()
           call getFolder("tia"  , "xxt")
           call getFolder("adlib", "xxa")
           call getFolder("img"  , "xxp")
           call getFolder("dict" , "xxd")
           call getFolder("obj"  , "xxo")
      end subroutine  

      function playAdlibT(lpParameter) result(rc)
          use IFWIN

          integer(LPVOID), value   :: lpParameter
          integer                  :: rc
          character(40), parameter :: name = "playAdlib" 

          !DEC$ ATTRIBUTES STDCALL :: playAdlibT

           do while (isThreadRunning(name) .EQV. .TRUE.)
              call threadThings(name)  
           end do

           rc = 0
        end function

      function playMusicT(lpParameter) result(rc)
          use IFWIN

          integer(LPVOID), value   :: lpParameter
          integer                  :: rc
          character(40), parameter :: name = "playMusic" 

          !DEC$ ATTRIBUTES STDCALL :: playMusicT

           do while (isThreadRunning(name) .EQV. .TRUE.)
              call threadThings(name)  
           end do

           rc = 0
        end function

      function allOthersT(lpParameter) result(rc)
          use IFWIN

          integer(LPVOID), value   :: lpParameter
          integer                  :: rc
          character(40), parameter :: name = "allOthers" 

          !DEC$ ATTRIBUTES STDCALL :: allOthersT

           do while (isThreadRunning(name) .EQV. .TRUE.)
              call threadThings(name)  
           end do

           rc = 0
        end function

        subroutine threadThings(name)
          use KERNEL32, only: WinSleep => Sleep

          character(*)              :: name 

          if (getThreadCommand(name) == PAUSE_COMMAND) then
              call pauseThread(name, .TRUE.)
          end if

          do while(isThreadPaused(name) .EQV. .TRUE.)
             call WinSleep(100)

             if (getThreadCommand(name) == UNPAUSE_COMMAND) then
                 call pauseThread(name, .FALSE.)
             end if   
             if (getThreadCommand(name) == FORCE_EXIT) return
          end do   

          if (getThreadCommand(name) /= FORCE_EXIT .AND. &
              getThreadCommand(name) /= PAUSE_COMMAND) then   
              select case(name)
              case("playAdlib")  
                    call playAdlib()
              case("playMusic")  
                    call playMusic()
              case("allOthers")  
                    call soundChannelLoop()
                    call readInput()
                    call dialogChecker()
              end select  
           end if
        end subroutine

        subroutine dialogChecker()
            integer             :: dialogID

            dialogID = WInfoDialog(CurrentDialog)

            select case(dialogID)
            case(IDD_TIA)    
                call TIAchangeSavePlay()
            case(IDD_VGM2XXA)
                call setConverterFields()
            case(IDD_SoundSettings)
                call checkForSoundSettingUpdates()
            case(IDD_InputSetter)
                call checkOnInputSettings()
            case(IDD_BMP2XXP)
                call checkImageWindowFields()
            case(IDD_SpeedSetter)
                call testSpeedLoop(editMode)
                if (editMode .EQV. .FALSE.) call putSpritesOnBuffer(.FALSE.)
            case(IDD_ObjectWindow)
                call objectWindowThings()
            case(IDD_MAP_BASICSETTINGS)
                call mapBasicSettings()
            case(IDD_ADD_UNIT)
                call UnitAdderCheck()
            case(IDD_TRIGGERS)
                call triggerActionLoop()
            case(IDD_AREA_SETTER)
                call areaSetterLoop()
            case default
                if (isItaUnitSettingsDialog()) call getUnitNameDialogLoop()
            end select

        end subroutine

      END PROGRAM XERXES

