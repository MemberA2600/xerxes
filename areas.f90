MODULE Areas

   USE WINTERACTER
   USE RESID
   USE debugWindow
   USE engineConstants  
   USE subs
   USE winapis
   USE dict
   USE sprite7Up 
   use screen 

   IMPLICIT NONE

   PRIVATE
   PUBLIC        :: areaSetterWindow, areaSetterLoop, addNewArea, dropAreas, getAreaNames, getAreaByName, &
                    areaList, areaListEmpty, returnSpriteName, area, runAreaThings
                    
   logical, parameter           :: printRoutineNames = .FALSE.                                                  

   logical                      :: canKill = .FALSE., stopThis = .FALSE.
   integer                      :: selectedArea, selectedCall, selectedColor, deleteCoolDown, seconds, selectedAreaOld
   character(NAME_MAX_LEN)      :: name      

   character(NAME_MAX_LEN), dimensioN(:), allocatable :: actionList, areaNames   

   type Area
        character(NAME_MAX_LEN) :: name = "", action = ""
        type(CounterTimer)      :: timer
        integer(2)              :: coolDown
        integer(1)              :: color
        logical                 :: delete = .FALSE., playerInside = .FALSE.
   end type     
    
   type(area), dimension(:), allocatable, target :: areaList 

   contains 
 
   function areaListEmpty() result(r)
        logical :: r
        if (printRoutineNames) call writeOutDebug("areaListEmpty")

        r = .FALSE.
        if (allocated(areaList) .EQV. .FALSE.) then
            r = .TRUE.
        else
            if (areaList(1)%name == "") r = .TRUE.
        end if

   end function

   subroutine runAreaThings(n)
        character(*)                :: n
        integer                     :: num

        if (printRoutineNames) call writeOutDebug("runAreaThings")

        do num = 1, size(areaList), 1
           if (areaList(num)%name == n) then
               if (areaList(num)%delete) then
                   call removeAllByTypeAndName(areaList(num)%name, TYPE_AREA, LAYER_PLAYGROUND)
                   exit
               else 
                   areaList(num)%playerInside = .FALSE. 
                   if (areaList(num)%coolDown > 0) call areaList(num)%timer%timerStart(areaList(num)%coolDown * ONE_SECOND) 
               end if      
           end if 
        end do

   end subroutine  

   function returnSpriteName(n) result(r)
        character(*)                :: n
        character(6)                :: r
        integer(4)                  :: num
        if (printRoutineNames) call writeOutDebug("returnSpriteName")

        r = ""

        do num = 1, size(areaList), 1
           if (areaList(num)%name == n) then
               r = sixColors(areaList(num)%color)
               return 
           end if 
        end do

        call displayDebug("Couldn't get Sprite Name for Area " // trim(n) // "!")

   end function 

   subroutine deleteSelectedArea()
        integer          :: num
        if (printRoutineNames) call writeOutDebug("deleteSelectedArea")

        if (selectedArea == NOTHING_SELECTED)  return
        if (allocated(areaList) .EQV. .FALSE.) return
        if (size(areaList) == 0)               return
        if (selectedArea > size(areaList))     return
        
        call removeAllByTypeAndName(areaList(selectedArea)%name, TYPE_AREA, LAYER_PLAYGROUND)

        if (selectedArea < size(areaList)) then
            do num = selectedArea + 1, size(areaList), 1
               areaList(num - 1) = areaList(num) 
            end do
            if (areaList(selectedArea)%name == "") selectedArea = selectedArea - 1
        else
            selectedArea = selectedArea - 1
        end if

        call initFromTo(size(areaList), size(areaList))
        call getAreaNames(areaNames)
        call WDialogPutMenu(IDF_AREA_SELECTED, areaNames, size(areaNames), 0)

        if (selectedArea == 0 .OR. selectedArea > size(areaNames)) then
            selectedArea =  NOTHING_SELECTED
            call setDefaults()
        else
            if (areaList(selectedArea)%name == "") then
                selectedArea =  NOTHING_SELECTED
                call setDefaults()
            else
                call selectArea(selectedArea)
            end if
        end if

   end subroutine  

   subroutine dropAreas()
        integer(1)              :: rc
        if (printRoutineNames) call writeOutDebug("dropAreas")

        if (allocated(areaList)) then
            deallocate(areaList, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate AreaList!")    

        end if

   end subroutine  

   subroutine getAreaNames(list)
        character(NAME_MAX_LEN), dimension(:), allocatable, intent(inout) :: list
        integer(1)         :: rc 
        integer            :: num, c
        if (printRoutineNames) call writeOutDebug("getAreaNames")

        if (allocated(list)) then
            deallocate(list, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate list of Area Names!")    
        end if

        if (allocated(areaList)) then
            c = 0    

            do num = 1, size(areaList), 1
               if (areaList(num)%name /= "") c = c + 1
            end do

            allocate(list(c), stat = rc)
            if (rc /= 0) call displayDebug("Failed to allocate list of Area Names!")    

            c = 0
            do num = 1, size(areaList), 1
               if (areaList(num)%name /= "") then
                   c = c + 1 
                   list(c) = areaList(num)%name
               end if 
            end do

        end if

   end subroutine  

   subroutine areaSetterWindow(list) 
       INTEGER                                            :: ITYPE
       TYPE(WIN_MESSAGE)                                  :: MESSAGE
       character(NAME_MAX_LEN), dimensioN(:), allocatable :: list
       if (printRoutineNames) call writeOutDebug("areaSetterWindow")

       call move_alloc(list, actionList) 
      
       do
         if (WInfoDialog(CurrentDialog) == 0) exit
         call sleep(1)
       end do 
       stopThis        = .FALSE.  
       canKill         = .FALSE.

       CALL WDialogLoad(IDD_Area_Setter) 
       CALL WDialogTitle(getWordInCurrentLang("areaSetter"))
       CALL WDialogPutString(IDF_AREA_SELECTED_L, getWordInCurrentLang("selectedArea")) 
       CALL WDialogPutString(ID_AREAADD, getWordInCurrentLang("add")) 
       CALL WDialogPutString(ID_AREACLEAR, getWordInCurrentLang("clear")) 
       CALL WDialogPutString(ID_AREACLEARA, getWordInCurrentLang("clear")) 
       CALL WDialogPutString(IDF_AREA_NAME_L, getWordInCurrentLang("areaName")) 
       CALL WDialogPutString(IDF_AREA_CALL_L, getWordInCurrentLang("callAction")) 
       CALL WDialogPutString(IDF_Area_Radio1, getWordInCurrentLang("delete")) 
       CALL WDialogPutString(ID_AreaDelete, getWordInCurrentLang("delete")) 
       CALL WDialogPutString(IDF_Area_Radio2, getWordInCurrentLang("cooldown")) 
       CALL WDialogPutString(IDF_AREA_SECONDS_L, getWordInCurrentLang("seconds")) 
       CALL WDialogPutString(IDF_AFTER_ENTER_L, getWordInCurrentLang("afterEnter")) 
       if (allocated(actionList)) call wDialogPutMenu(IDF_AREA_CALL, actionList, size(actionList), 0)  

       call getAreaNames(areaNames) 

       if (allocated(areaNames)) then
           call wDialogPutMenu(IDF_AREA_SELECTED, areaNames, size(areaNames), 0)  
           selectedAreaOld = 1 
           selectedArea    = 1 

           call selectArea(1) 
           CALL setFields()
       else 
           selectedAreaOld = NOTHING_SELECTED 
           CALL setDefaults() 
           CALL setFields() 
       end if 

       do
          CALL WDialogSelect(IDD_Area_Setter)
          CALL WDialogShow(ITYPE=Modal)     

          if (WinfoDialog(CurrentDialog) == IDD_Area_Setter) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     EXIT
                  CASE(ID_AreaOK) 
                     EXIT
                  CASE(ID_AreaAdd)
                     stopThis = .TRUE.   
                     call addNewFromWindow()
                     CALL setFields()
                     stopThis = .FALSE.   

                  CASE(ID_AreaClear)
                     stopThis = .TRUE.   
                     call setDefaults()
                     CALL setFields() 
                     stopThis = .FALSE.   

                  CASE(ID_AreaClearA)
                     stopThis = .TRUE.   
                     call WDialogPutOption(IDF_AREA_CALL, 0)
                     CALL setFields() 
                     stopThis = .FALSE.   

                  CASE(ID_AreaDelete)
                     stopThis = .TRUE.   
                     call deleteSelectedArea()
                     CALL setFields() 
                     stopThis = .FALSE.   

                  END SELECT
              end if
       end do 

       canKill = .TRUE.  
  
   end subroutine

   subroutine addNewFromWindow()
       character(NAME_MAX_LEN), dimension(:), allocatable :: list 
       integer(1)              :: rc 
       character(NAME_MAX_LEN) :: action  
       if (printRoutineNames) call writeOutDebug("addNewFromWindow")

       call getFields() 
        
       if ((allocated(actionList)) .AND. selectedCall /= NOTHING_SELECTED) then
           action = actionList(selectedCall)   
       else
           action = ""
       end if   

       selectedArea = addNewArea(name, action, seconds, (deleteCoolDown == 1), &
                      selectedColor, selectedArea) 

       call getAreaNames(areaNames) 
       call selectArea(selectedArea) 

   end subroutine  

   function addNewArea(areaName, action, coolDown, delete, color, update) result(upNum)
       character(*)     :: areaName, action
       integer(2)       :: coolDown
       logical          :: delete
       integer(1)       :: color, rc          
       integer          :: update, upNum, num 

       if (printRoutineNames) call writeOutDebug("addNewArea")

       if (update /= NOTHING_SELECTED) then
           upNum = update

           if (areaList(upNum)%name /= areaName) then
               call renameAllByType(areaList(upNum)%name, name, TYPE_AREA, LAYER_PLAYGROUND) 
           end if  

           if (areaList(upNum)%color /= color) then
               call changeAllSpritesTo(areaName, "Area", sixColors(color), LAYER_PLAYGROUND)
               call putSpritesOnBuffer(.TRUE.) 
               call buffer2Real()
           end if  

       else
           if (allocated(areaList)) then   
               upNum = 0
               do num = 1, size(areaList), 1 
                  if (areaList(num)%name == "") then
                     upNum = num 
                     exit   
                  end if   
               end do 

               if (upNum == 0) then
                   upNum = size(areaList) + 1 
                   call doubleIt() 
               end if  
           else 
               allocate(areaList(SIZE_INIT), stat = rc)  
               if (rc /= 0) call displayDebug("Failed to allocate init areaList!")
               upNum = 1 
               call initFromTo(2, SIZE_INIT) 
           end if 
       end if 

       areaList(upNum)%name         = areaName
       areaList(upNum)%action       = action
       areaList(upNum)%delete       = delete
       areaList(num)%playerInside   = .FALSE.

       if (delete) then  
           areaList(upNum)%coolDown     = 0
       else 
           areaList(upNum)%coolDown     = coolDown
       end if 

       areaList(upNum)%color        = color
       call areaList(upNum)%timer%timerInit()  

   end function 

   subroutine doubleIt()
       type(area), dimension(:), allocatable :: temp 
       integer(4)                            :: siz 
       integer(1)                            :: rc 
       if (printRoutineNames) call writeOutDebug("doubleIt")

       siz = size(areaList) 
       allocate(temp(siz + SIZE_ADD), stat = rc)
       if (rc /= 0) call displayDebug("Failed to allocate temp for areas!")  

       temp(1:siz) = areaList 
       call move_alloc(temp, areaList) 

       call initFromTo(siz + 2, size(areaList)) 
     
   end subroutine

   subroutine initFromTo(from, to)
        integer :: num
        integer :: from, to
        if (printRoutineNames) call writeOutDebug("initFromTo")

        do num = from, to, 1
           areaList(num)%name         = ""
           areaList(num)%action       = ""
           areaList(num)%delete       = .FALSE. 
           areaList(num)%coolDown     = 0
           areaList(num)%playerInside = .FALSE.
           areaList(num)%color        = 1
           call areaList(num)%timer%timerInit()  
        end do

   end subroutine  

   subroutine setFields()
       integer                  :: ok, num 

       if (printRoutineNames) call writeOutDebug("setFields")

       call getFields() 

       if (selectedArea == NOTHING_SELECTED) then
           CALL WDialogPutString(ID_AREAADD, getWordInCurrentLang("add")) 
           CALL WDialogFieldState(ID_AreaDelete, DISABLED) 
       else 
           CALL WDialogPutString(ID_AREAADD, getWordInCurrentLang("update")) 
           CALL WDialogFieldState(ID_AreaDelete, ENABLED) 
       end if          

       if (deleteCoolDown == 1) then
           CALL WDialogFieldState(IDF_AREA_SECONDS, DISABLED) 
           CALL WDialogPutInteger(IDF_AREA_SECONDS, 0) 
       else 
           CALL WDialogFieldState(IDF_AREA_SECONDS, ENABLED) 
       end if  

       Ok = ENABLED

       if (len_trim(name) < 3) then
           ok = DISABLED 
       else 
           if (allocated(areaList)) then
               do num = 1, size(areaList), 1 
                  if (areaList(num)%name == name) then  
                      if (num /= selectedArea) then  
                          ok = DISABLED  
                          exit  
                      end if  
                  end if  
               end do 
           end if 

       end if   

       if (selectedCall == NOTHING_SELECTED) then 
           CALL WDialogFieldState(ID_AreaClearA, DISABLED) 
       else  
           CALL WDialogFieldState(ID_AreaClearA, ENABLED) 
       end if 
   end subroutine 

   subroutine getFields() 
       if (printRoutineNames) call writeOutDebug("getFields")

       call WDialogGetMenu       (IDF_AREA_SELECTED, selectedArea) 
       call WDialogGetMenu       (IDF_AREA_CALL    , selectedCall)
       call WDialogGetInteger    (IDF_AREA_COLOR   , selectedColor)
       call WDialogGetRadioButton(IDF_Area_Radio1  , deleteCoolDown)
       CALL WDialogGetString     (ID_Area_Name     , name)        
       CALL WDialogGetInteger    (IDF_AREA_SECONDS , seconds) 

   end subroutine 

   subroutine setDefaults()
       if (printRoutineNames) call writeOutDebug("setDefaults")

       selectedAreaOld = selectedArea     
       selectedArea    = NOTHING_SELECTED
       selectedCall    = NOTHING_SELECTED 
       selectedColor   = 1 
       name            = AREA_DEFAULT
       seconds         = 0 
       deleteCoolDown  = 1 

       CALL WDialogPutString(ID_AREA_NAME     , name          ) 
       call WDialogPutOption(IDF_AREA_SELECTED, 0  ) 
       call WDialogPutOption(IDF_AREA_CALL    , 0  ) 
       call WDialogPutRadioButton(IDF_Area_Radio2)
       CALL WDialogPutInteger(IDF_AREA_SECONDS, seconds       ) 
       CALL WDialogPutInteger(IDF_AREA_COLOR  , selectedColor ) 
   end subroutine

   subroutine selectArea(num)
       integer        :: num 
       if (printRoutineNames) call writeOutDebug("selectArea")

       selectedAreaOld = selectedArea     

       if (areaList(num)%name == "") return 

       call wDialogPutMenu(IDF_AREA_SELECTED, areaNames, size(areaNames), num)

       selectedArea    = num
       selectedCall    = getActionNum(areaList(num)%action)
       selectedColor   = areaList(num)%color 
       name            = areaList(num)%name
 
       if (areaList(num)%delete) then
           deleteCoolDown = 1
           call WDialogPutRadioButton(IDF_Area_Radio1)
           seconds        = 0
       else
           deleteCoolDown = 2 
           call WDialogPutRadioButton(IDF_Area_Radio2)
            seconds       = areaList(num)%cooldown
       end if   

       call WDialogPutString(ID_Area_Name, name)
      
       if (selectedCall == NOTHING_SELECTED) then
           call WDialogPutOption(IDF_AREA_CALL, 0)
       else
           call WDialogPutOption(IDF_AREA_CALL, selectedCall)
       end if
       
       call WDialogPutInteger(IDF_AREA_SECONDS, seconds)
       call WDialogPutInteger(IDF_AREA_COLOR, selectedColor)

   end subroutine

   function getActionNum(n) result(r)
        character(*)        :: n     
        integer(4)          :: r
        integer             :: num 
        if (printRoutineNames) call writeOutDebug("getActionNum")

        r = NOTHING_SELECTED
        if (.not. allocated(actionList)) return
        if (n == "") return

        do num = 1, size(actionList), 1
           if (actionList(num) == n) then 
               r = num
               return  
           end if 
        end do

   end function  

   subroutine getAreaByName(n, p) 
        character(*)        :: n     
        type(area), pointer :: p
        integer             :: num 
        if (printRoutineNames) call writeOutDebug("getAreaByName")

        if (associated(p)) nullify(p)
    
        do num = 1, size(areaList), 1
           if (areaList(num)%name == n) then 
               p => areaList(num)
               return  
           end if 
        end do

        call displayDebug("Couldn't find area " // trim(n) // "!")

   end subroutine 

   subroutine areaSetterLoop
        integer                      :: selectedAreaTemp, selectedCallTemp, selectedColorTemp, &
                                        deleteCoolDownTemp, secondsTemp 
        character(NAME_MAX_LEN)      :: nameTemp      
        if (printRoutineNames) call writeOutDebug("areaSetterLoop")

        if (WinfoDialog(CurrentDialog) == IDD_Area_Setter .AND. (stopThis .EQV. .FALSE.)) then 
            call WDialogGetMenu       (IDF_AREA_SELECTED, selectedAreaTemp) 
            call WDialogGetMenu       (IDF_AREA_CALL    , selectedCallTemp)
            call WDialogGetInteger    (IDF_AREA_COLOR   , selectedColorTemp)
            call WDialogGetRadioButton(IDF_Area_Radio1  , deleteCoolDownTemp)
            CALL WDialogGetString     (ID_Area_Name     , nameTemp)        
            CALL WDialogGetInteger    (IDF_AREA_SECONDS , secondsTemp)  

            if (selectedArea   /= selectedAreaTemp) then
                if (selectedAreaTemp /= NOTHING_SELECTED .AND. (stopThis .EQV. .FALSE.) .AND. &
                    (selectedArea /= NOTHING_SELECTED     .OR. &
                     selectedAreaOld /= selectedAreaTemp)) then                    
    
                    if (selectedAreaTemp == NOTHING_SELECTED) then
                        call setDefaults()
                    else
                        call selectArea(selectedAreaTemp)
                    end if
                    call setFields()
                end if
            else
                if (stopThis .EQV. .FALSE.) then
                    if (selectedCall   /= selectedCallTemp           .OR. &
                        selectedColor  /= selectedColorTemp          .OR. &
                        deleteCoolDown /= deleteCoolDownTemp         .OR. &
                        name           /= nameTemp                   .OR. &
                        seconds        /= secondsTemp                     &
                       ) call setFields()
                end if
            end if
        end if

        if (canKill .EQV. .TRUE.) then 
            CALL WDialogUnLoad()
            canKill = .FALSE.
        end if 

   end subroutine 

END MODULE Areas
