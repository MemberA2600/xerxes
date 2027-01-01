MODULE engineConstants

    IMPLICIT NONE

    INTEGER(KIND=2), DIMENSION(9,2), PARAMETER   ::  & 
    standards = reshape((/ &
                320,  240, &   ! half VGA
                640,  480, &   ! VGA
                800,  600, &   ! SVGA
                1024, 768, &   ! XGA
                1152, 864, &   ! XGA+
                1280, 960, &   ! Packed Desktop
                1400, 1050, &  ! SXGA+
                1600, 1200, &  ! UXGA
                2048, 1536  &  ! QXGA
                /), shape(standards), order=(/2,1/))

    integer   , parameter         :: PERFECT_WAIT = 5000, ONE_SECOND = 1000000
    integer(1), parameter         :: speedUpConst = 30   

    integer(2), parameter         :: NOTHING_SELECTED = -999
    integer(1), parameter         :: TRIGGER_MODE = 0, ACTION_MODE = 1, ALL_MODE = -1

    integer(1), parameter         :: layerNum          = 5, &      
                                     LAYER_BACKGROUND  = 1, & 
                                     LAYER_PLAYGROUND  = 2, &
                                     LAYER_WEATHER     = 3, &   
                                     LAYER_FOREGROUND  = 4, &  
                                     LAYER_TRANSITION  = 5

    integer(2), parameter         :: numOfColors = 256 
    INTEGER(KIND=1), PARAMETER    :: maxNumberOfScreenSizes = 9
    INTEGER(kind=2)               :: wOfScreenBuffer        = 640, &
                                     hOfScreenBuffer        = 480  
    INTEGER(KIND = 1), PARAMETER  :: MFPS = 360             ! Maximum frames per second
    INTEGER(2), PARAMETER         :: MAX_PATH_LEN  = 255, &
                                     NAME_MAX_LEN  = 25   
 
    real(8), parameter            :: pi = 3.141592653589793238462643383279502884197
    integer(4), parameter         :: chunkSize = 32767
    character(4), parameter       :: OPL2_FILE_TYPE   = 'OPL2', &
                                     TIA_FILE_TYPE    = 'TIA ', &
                                     CONF_FILE_TYPE   = 'CONF', &
                                     IMG_FILE_TYPE    = 'IMG ', &
                                     OBJ_FILE_TYPE    = 'OBJ ', &
                                     MAP_FILE_TYPE    = 'MAP '

    integer(2), parameter         :: BUTTON_MOUSE_L         = 1,  &
                                     BUTTON_MOUSE_R         = 2,  &
                                     BUTTON_ENTER           = 13, &
                                     BUTTON_ESC             = 27, &
                                     BUTTON_DELETE          = 46

    integer(1), parameter         :: IND_KEY_LEFT           = 1 , &  
                                     IND_KEY_RIGHT          = 2 , &  
                                     IND_KEY_UP             = 3 , &  
                                     IND_KEY_DOWN           = 4 , &  
                                     IND_KEY_ATTACK         = 5 , &  
                                     IND_KEY_CHARGE         = 6 , &  
                                     IND_KEY_SPELL1         = 7 , &  
                                     IND_KEY_SPELL2         = 8 , &
                                     IND_KEY_SPELL3         = 9 , &
                                     IND_KEY_MENU           = 10, &
                                                                            
                                     IND_JOY_LEFT           = 1 , &  
                                     IND_JOY_RIGHT          = 2 , &  
                                     IND_JOY_UP             = 3 , &  
                                     IND_JOY_DOWN           = 4 , &  
                                     IND_JOY_BUTTON1        = 5 , &  
                                     IND_JOY_BUTTON2        = 6 , &  
                                     IND_JOY_BUTTON3        = 7 , &  
                                     IND_JOY_BUTTON4        = 8 , &
                                     IND_JOY_BUTTON5        = 9 , &
                                     IND_JOY_BUTTON6        = 10, &

                                     PRESS_LEFT             = 1 , &  
                                     PRESS_RIGHT            = 2 , &  
                                     PRESS_UP               = 3 , &  
                                     PRESS_DOWN             = 4 , &  
                                     PRESS_ATTACK           = 5 , &  
                                     PRESS_CHARGE           = 6 , &  
                                     PRESS_SPELL1           = 7 , &  
                                     PRESS_SPELL2           = 8 , &
                                     PRESS_SPELL3           = 9 , &
                                     PRESS_MENU             = 10

    integer(1), parameter            :: SIZE_INIT           = 64, &
                                        SIZE_ADD            = 32

    integer(1), parameter            :: configVersion       = 0
    character(8), parameter          :: configName          = "conf.xxc"    

    integer(1), parameter            :: NO_FILTER           = 0,  &
                                        FILTER_RAINBOW      = 1,  &
                                        FILTER_RED          = 2,  &
                                        FILTER_RED1         = 3,  &
                                        FILTER_RED2         = 4,  &
                                        FILTER_BLUE         = 5,  &
                                        FILTER_BLUE1        = 6,  &
                                        FILTER_BLUE2        = 7,  &
                                        FILTER_GREEN        = 8,  &
                                        FILTER_GREEN1       = 9,  &
                                        FILTER_GREEN2       = 10, &
                                        FILTER_YELLOW       = 11, &
                                        FILTER_YELLOW1      = 12, &
                                        FILTER_YELLOW2      = 13, &
                                        FILTER_DARK         = 14, &
                                        FILTER_DARK1        = 15, &
                                        FILTER_DARK2        = 16, &
                                        FILTER_LIGHT        = 17, &
                                        FILTER_LIGHT1       = 18, &
                                        FILTER_LIGHT2       = 19, &
                                        FILTER_SHADOW       = 20, &
                                        FILTER_TRANSP       = 21, &
                                        FILTER_PINK         = 22, &
                                        FILTER_PINK1        = 23, &
                                        FILTER_PINK2        = 24, &
                                        FILTER_TEAL         = 25, &
                                        FILTER_TEAL1        = 26, &
                                        FILTER_TEAL2        = 27

    integer(1), parameter            :: TYPE_EMPTY              = 0   ,&
                                        TYPE_FLOOR              = 1   ,&
                                        TYPE_PLAYER_MAP         = 2   ,&
                                        TYPE_TREE               = 3   ,&
                                        TYPE_WEATHER            = 4   ,&
                                        TYPE_FLOOR_DECORATION   = 5   ,& 
                                        TYPE_PLAYER_SPAWNER     = 6   ,& 
                                        TYPE_FOLLOWER_MAP       = 7   ,& 
                                        TYPE_AREA               = 8   ,& 
                                        TYPE_NPC_1              = 9   ,& 
                                        TYPE_NPC_2              = 10  ,& 

                                        TYPE_COMMON_UNIT      = -128  ,&
                                        TYPE_BOOL             = -128  ,&
                                        TYPE_ACTION           = -127  ,&
                                        TYPE_VALUE            = -126  ,&
                                        TYPE_COMPARE          = -125  ,&
                                        TYPE_ARITHMETIC       = -124  ,& 
                                        TYPE_TIA              = -123  ,& 
                                        TYPE_TRIGGERABLE      = -122  ,& 
                                        TYPE_LOOKER           = -121  ,& 
                                        TYPE_VARIABLE         = -1  

    integer(1), parameter           ::  COLLECT_NORMAL        = 0   ,&
                                        COLLECT_BASEFLOOR     = 1   ,&
                                        COLLECT_LEFTOVERS     = 2
    
    integer(1), parameter            :: WEATHER_DAY_NORM    = 1,  &
                                        WEATHER_NIGHT_NORM  = 2,  &
                                        WEATHER_DAY_RAIN    = 3,  &
                                        WEATHER_NIGHT_RAIN  = 4   

    integer(1), parameter            :: LANG_ENG    = 0,  &
                                        LANG_HUN    = 1,  &
                                        LANG_DEU    = 2

    integer(1), parameter            :: MAP_WALKING  = 1,  &
                                        MAP_FIGHTING = 2,  &
                                        MAP_WATCHING = 3

    integer(1), parameter            :: FLY_INIT_GROUND   = 0,   &
                                        FLY_INIT_HOVERING = 10,  &
                                        FLY_INIT_FYLING   = 96

    integer(1), parameter            :: AVA_NORMAL   = 1,  &
                                        AVA_BLINKING = 2,  &
                                        AVA_SPEAKING = 3,  &
                                        AVA_NONE     = 0    

    character(NAME_MAX_LEN), parameter :: tia_default     = "Puking Ears              ", &
                                          opl2_default    = "Original Plastic Lobotomy", &      
                                          img_default     = "Sexy Sprite              ", &
                                          obj_default     = "Old Ogre Object          ", &
                                          map_default     = "Memorable Map            ", &
                                          trigger_default = "Terror Trigger           ", &
                                          action_default  = "Agressive Action         ", &
                                          area_default    = "Arrogant Area            ", &  
                                          EMPTY_NAME      = "                         "
       
    character(3), parameter                        :: FIX_SPRITE = "FIX" 
    character(NAME_MAX_LEN), dimension(1) , target :: singleSpriteList       = (/ "default" /)
    character(NAME_MAX_LEN), dimension(16), target :: mapCharacterSpriteList = (/&
    "standN", "standNW", "standW", "standSW", "standS", "standSE", "standE", "standNE", &
    "walkN" , "walkNW" , "walkW" , "walkSW" , "walkS" , "walkSE" , "walkE" , "walkNE" /)
    character(NAME_MAX_LEN), dimension(8), target :: mapNPCSpriteList = (/&
    "standN", "standNW", "standW", "standSW", "standS", "standSE", "standE", "standNE"/)

    character(NAME_MAX_LEN), dimension(6) , target :: sixColors     = (/ "color1", "color2", "color3", "color4", "color5", "color6"/)

    CHARACTER(NAME_MAX_LEN), parameter :: firstMap = "TerrainX"

    character(2), dimension(8), parameter :: directions = (/ &
    "N ", "NW", "W ", "SW", "S ", "SE", "E ", "NE" /)    

    integer(1), dimension(8), parameter :: flashing = (/ 0, -1, -2, -3, -3, -2, -1, 0 /)

    integer(1), parameter :: ALIGN_CENTER  = 1, ALIGN_BOTTOM = 2
    integer(1), parameter :: FOLLOWER_STEP = 12
    integer(1), parameter :: NUMBER_OF_STATEMENTPARAMS  = 7
    integer(1), parameter :: NUMBER_OF_CONSTANTBINDINGS = 3, NUMBER_OF_CONSTANTGROUPS = 4

    integer(1), parameter :: FALSE = 0, TRUE = 1
    integer(1), parameter :: VAR_NULL = 0, VAR_INT = 1, VAR_CHAR = 2

    integer(1), parameter :: TRIGGER_TYPE_STARTMAP    = 1  ,&
                             TRIGGER_TYPE_IFVALUE     = 2  ,&
                             TRIGGER_TYPE_ENTER       = 3  ,&
                             TRIGGER_TYPE_ELAPSEDTIME = 4  ,&
                             TRIGGER_TYPE_ALWAYS      = 5  ,&
                             TRIGGER_TYPE_NEVER       = 6  ,&
                             TRIGGER_TYPE_EVERY       = 7  ,&
                             TRIGGER_TYPE_DISTANCE    = 8  ,&
                             TRIGGER_TYPE_PRESS       = 9  ,&
                              ACTION_TYPE_CALL        = 1  ,&
                              ACTION_TYPE_NAME        = 2  ,& 
                              ACTION_TYPE_SPAWNPLAYER = 3  ,& 
                              ACTION_TYPE_ADDFOLLOWER = 4  ,&
                              ACTION_TYPE_SETVALUE    = 5  ,&
                              ACTION_TYPE_MATH        = 6  ,&
                              ACTION_TYPE_DISABLEAREA = 7  ,&
                              ACTION_TYPE_PAUSE       = 8  ,&
                              ACTION_TYPE_DEACTIVATE  = 9  ,&
                              ACTION_TYPE_WAIT        = 10 ,&
                              ACTION_TYPE_TEXT        = 11 ,&
                              ACTION_TYPE_AVA         = 12 ,&
                              ACTION_TYPE_DELAVA      = 13 ,&
                              ACTION_TYPE_NIGHT       = 14 ,&
                              ACTION_TYPE_RAIN        = 15 ,&
                              ACTION_TYPE_CLEARW      = 16 ,&
                              ACTION_TYPE_FLASH       = 17 ,&
                              ACTION_TYPE_LOOKAT      = 18 ,&
                              ACTION_TYPE_LOOK        = 19 ,&

                              ACTION_TYPE_DEBUG       = -128     

    character(1), parameter :: commentChar = "#", closeTriggerChar = "?", closeActionChar = "!", delimiterNormChar = ",", &
                               delimiterOrChar = "|", paramsOpenChar = "(", paramsCloseChar = ")", escapeChar = "\" 

    character(2), parameter :: equal       = "= ", notEqual       = "! ", largerThan = "> ", largerOrEqual = ">=", &
                               smallerThan = "< ", smallerOrEqual = "<=" 

    character(1), parameter :: add = "+", minus = "-", multi = "*", divide = "/", power = "^", root = "~", modul = "%" 

END MODULE engineConstants
