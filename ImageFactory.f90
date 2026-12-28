MODULE ImageFactory

    USE debugWindow
    USE dataLoader
    USE WINTERACTER
    USE RESID
    USE subs
    USE engineConstants
    USE winapis
    use IFPORT
    use screen
    use colors
    USE inputReader
    USE KERNEL32, WinSleep => Sleep
    USE dict

    implicit none

    private
    public                  :: bitMapWindow, checkImageWindowFields, dropImageList, dropAllImages, &
                               initImageList, loadImageHeader, loadImageByName, addToSCRBuffByName, &
                               imageFile, assignSpriteToPointer, setSpeedScreen, testSpeedLoop, &
                               loadAllInFolder, getImageList, changeRGB, getImageFileByName, imageData, &
                               returnColorOfPixel 

    logical, parameter :: printRoutineNames = .FALSE.                                                  

    !
    !   Images are pretty complex and compact.
    !   The beginning is typical: 
    !   'IMG ', lenght of name (1 byte), name.
    !
    !   Size of screen, each two bytes 
    !   (max: wOfScreenBuffer and hOfScreenBuffer)
    !   
    !   transpColor: This color is used for transparency, so should be a color that is
    !                not present on the picture. If 1, since black cannot be transparent,
    !                it means the picture is not transparent. By deafult, it's the top-left pixel
    !                of the first frame.
    !
    !   The number of frames. One byte, n+1 is the number, so it can go up to 256.    
    !
    !   The comes the actual picture data.
    !

    type imageData
         integer(2)                                :: numOfFrames, transpColor, &
                                                      width, height
         integer(2), dimension(:,:,:), allocatable :: frames

         contains

         procedure                                 ::  returnColorOfPixel
    end type

    type imageFile
         character(4)                              :: header = IMG_FILE_TYPE
         character(NAME_MAX_LEN)                   :: name 
         integer(2)                                :: nameLen
         character(MAX_PATH_LEN)                   :: fileName 
         type(imageData), allocatable              :: img

         contains

         procedure                                 :: dropImage             => dropImage      
         procedure                                 :: addToScreenBuffer     => addToScreenBuffer 
         procedure                                 :: addPartToScreenBuffer => addPartToScreenBuffer 
         procedure                                 :: loadImage             => loadImage         
    end type

    type(imageFile)                                :: imageLoader
    logical                                        :: canKill = .FALSE., pickerActive = .FALSE., &
                                                      justACancel, pleaseStop = .TRUE.  

    type(imageFile), dimension(:), &
                           allocatable, target     :: imageList
    type(CounterTimer)                             :: counttimer

    integer                                        :: testIndex    

    contains

    function returnColorOfPixel(this, f, x, y) result(c)
        class(imageData)    :: this
        integer(2)          :: f
        integer(4)          :: x, y
        integer(2)          :: c
        if (printRoutineNames) call writeOutDebug("returnColorOfPixel")

        c = this%frames(f, x, y) 

        if (this%transpColor == c .AND. this%transpColor /= 1) c = -1

    end function

    subroutine getImageList(spriteNames )
        character(NAME_MAX_LEN), dimension(:), allocatable, intent(out) :: spriteNames 
        integer(2)                                                      :: rc
        integer(4)                                                      :: num
        if (printRoutineNames) call writeOutDebug("getImageList")

        allocate(spriteNames(size(imageList)), stat = rc)

        if (rc /= 0) call displayDebug("Failed to allocate list of Sprite Names!")

        do num = 1, size(imageList), 1
           spriteNames(num) = imageList(num)%name 
        end do

    end subroutine

    subroutine getImageFileByName(i, name) 
         character(*)                   :: name 
         type(imageFile), pointer       :: i
         integer(8)                     :: num
         if (printRoutineNames) call writeOutDebug("getImageFileByName")

         do num = 1, size(imageList), 1
            if (imageList(num)%name == name) then
                call imageList(num)%loadImage()
                i => imageList(num)
                return  
            end if  
         end do

         call displayDebug("Pointer not set for ImageFile!")

    end subroutine

    subroutine assignSpriteToPointer(n, p)
        character(*)                            :: n
        type(imageFile), pointer, intent(inout) :: p
        integer                                 :: ind, foundInd 
        if (printRoutineNames) call writeOutDebug("assignSpriteToPointer")

        foundInd = 0
        nullify(p)

         do ind = 1, size(imageList), 1
            if (imageList(ind)%name == n) then
                p => imageList(ind)
                foundInd = ind
                exit
            end if
         end do
    
         if (foundInd == 0) then 
            call displayDebug("Image " // trim(n) // " not found!")
         else   
            if (allocated(imageList(foundInd)%img) .EQV. .FALSE.) then
                call imageList(foundInd)%loadImage()
            end if              
         end if   

    end subroutine

    subroutine addToSCRBuffByName(n, frameNum, bufferNum, x, y, filter)
         integer(2)                      :: frameNum, bufferNum, x, y, filter
         integer                         :: ind   
         character(*)                    :: n   
         if (printRoutineNames) call writeOutDebug("addToSCRBuffByName")

         do ind = 1, size(imageList), 1
            if (imageList(ind)%name == n) then
                call imageList(ind)%addToScreenBuffer(frameNum, bufferNum, x, y, filter)
                exit
            end if
         end do

    end subroutine

    subroutine loadImageByName(n)
         integer                                  :: ind   
         character(*)                             :: n   
         if (printRoutineNames) call writeOutDebug("loadImageByName")

         do ind = 1, size(imageList), 1
            if (imageList(ind)%name == n) then
                call imageList(ind)%loadImage()
                exit
            end if
         end do

    end subroutine

    subroutine initImageList(n)
        integer                                   :: n 
        integer(1)                                :: rc

        !write(test, "(I0, L)") size(imageList), (allocated(imageList) .EQV. .TRUE.)
        !call writeOutDebug(test)
        if (printRoutineNames) call writeOutDebug("initImageList")

        if (allocated(imageList)) then
            deallocate(imageList, stat = rc) 
            if (rc /= 0) call displayDebug("Failed to deallocate imageList!")    
        end if 

        allocate(imageList(n), stat = rc) 
        if (rc /= 0) call displayDebug("Failed to allocate imageList!")   

    end subroutine

    subroutine dropImageList()
       integer(1)                                 :: rc
       if (printRoutineNames) call writeOutDebug("dropImageList")
    
       if (allocated(imageList)) then
           call dropAllImages() 

           deallocate(imageList, stat = rc) 
           if (rc /= 0) call displayDebug("Failed to deallocate imageList!")    

       end if 

    end subroutine

    subroutine dropAllImages()
        integer                                    :: ind
        integer(1)                                 :: rc
        if (printRoutineNames) call writeOutDebug("dropAllImages")

        if (allocated(imageList)) then
            do ind = 1, size(imageList), 1
               if (allocated(imageList(ind)%img)) then 
                   if (allocated(imageList(ind)%img%frames)) then
                       deallocate(imageList(ind)%img%frames, stat = rc) 
                       if (rc /= 0) call displayDebug("Failed to deallocate image frames of imageFile!")
                   end if  
                   deallocate(imageList(ind)%img, stat = rc) 
                   if (rc /= 0) call displayDebug("Failed to deallocate image of imageFile!") 
               end if 
            end do

        end if

    end subroutine
    
    function loadBMP() result(r)
         character(MAX_PATH_LEN)               :: fname, newFname
         integer(2)                            :: numOfFrames, dotPoz, slashPoz, ind, rc
         logical                               :: ex, r, forceTransp       
         character(NAME_MAX_LEN)               :: n
         if (printRoutineNames) call writeOutDebug("loadBMP")

         r = .FALSE.

         pleaseStop = .TRUE.
         fname = FileDialog("", .FALSE., "bmp ")
         if (fname == "") then
             pleaseStop = (allocated(imageLoader%img) .EQV. .FALSE.)
             return
         end if

         call imageLoader%dropImage()            
         call eraseBuff()   

         do ind = len_trim(fname), 1, -1
            if (fname(ind:ind) == ".") then
                dotPoz = ind
                exit    
            end if
         end do       

         slashPoz = 0   

         do ind = len_trim(fname), 1, -1
            if (fname(ind:ind) == "\") then
                slashPoz = ind
                exit    
            end if
         end do       

         numOfFrames = 1

         if (fname(dotPoz - 3 : dotPoz - 1) == "000") then
             do ind = 1, 255, 1
                newFname = insertNum(fname, dotPoz - 3, ind)

                inquire(file=newFname, exist = ex)
                if (ex .EQV. .FALSE.) exit
                numOfFrames = numOfFrames + 1
             end do

         end if

        allocate(imageLoader%img, stat = rc) 
        if (rc /= 0) call displayDebug("Failed to allocate image data for tester!")

        imageLoader%img%numOfFrames = numOfFrames 

        if (fname(dotPoz - 3 : dotPoz - 1) == "000") then
            n = fname(slashPoz + 1:dotPoz - 4)
        else
            n = fname(slashPoz + 1:dotPoz - 1)
        end if

        forceTransp = (fname(slashPoz + 1:slashPoz + 1) == '_') 
        if (forceTransp) n = n(2:len_trim(n))

        CALL WDialogPutString(ID_XXPName, n) 

        call extractBMP(fname, 1)

        if ((imageLoader%img%width > wOfScreenBuffer / 4 * 3 .AND. imageLoader%img%height > hOfScreenBuffer / 4 * 3) &
            .OR. forceTransp .EQV. .TRUE.) then
            imageLoader%img%transpColor = 1
        else  
            imageLoader%img%transpColor = getTransColorFromFrame(imageLoader%img%frames)  
        end if
   
        if (numOfFrames > 1) then
             do ind = 1, 255, 1
                newFname = insertNum(fname, dotPoz - 3, ind)

                inquire(file=newFname, exist = ex)
                if (ex .EQV. .FALSE.) exit
                call extractBMP(newFname, ind + 1)

             end do
        end if 
        r = .TRUE.
        pleaseStop = .FALSE.

    end function

    function getTransColorFromFrame(frames) result(r)
        integer(2), dimension(:,:,:), allocatable :: frames
        integer(2)                                :: r, c1, c2, c3, c4, w, h, & 
                                                     mx1, mx2, mx3, mx4, best   
        integer(2)                                :: colors(4)
        if (printRoutineNames) call writeOutDebug("getTransColorFromFrame")

        r = frames(1, 1, 1)
        w = size(frames, 2)    
        h = size(frames, 3)    
    
        if (w < 3 .OR. h < 3) return

        c1 = frames(1, 1, 1)     
        c2 = frames(1, w, 1)        
        c3 = frames(1, 1, h)        
        c4 = frames(1, w, h)        
   
        mx1 = countMaxOccurOnFrame(frames, c1, 1_2, 1_2)
        mx2 = countMaxOccurOnFrame(frames, c2, w,   1_2)
        mx3 = countMaxOccurOnFrame(frames, c3, 1_2, h)
        mx4 = countMaxOccurOnFrame(frames, c4, w,   h)

        colors = (/ c1, c2, c3, c4 /)
        best   = maxloc((/ mx1, mx2, mx3, mx4 /), dim=1)
        r      = colors(best)

    end function

    function countMaxOccurOnFrame(frames, c, startX, startY) result(n)
        integer(2), intent(in) :: frames(:,:,:)
        integer(2), intent(in) :: c, startX, startY
        integer(2)             :: n
        integer                :: dx, dy, stepX, stepY, x, y
        if (printRoutineNames) call writeOutDebug("countMaxOccurOnFrame")
    
        n = 0
    
        if (size(frames, 1) < 1) return
    
        stepX = -1
        stepY = -1
        if (startX == 1) stepX = 1
        if (startY == 1) stepY = 1
    
        do dx = 0, 2
            do dy = 0, 2 - dx
                x = startX + dx * stepX
                y = startY + dy * stepY
    
                if (x < 1 .OR. x > size(frames, 2)) cycle
                if (y < 1 .OR. y > size(frames, 3)) cycle
    
                if (frames(1, x, y) == c) n = n + 1
            end do
        end do
    end function

    subroutine addToScreenBuffer(this, frameNum, bufferNum, x, y, filter)
        class(imageFile), intent(inout) :: this
        integer(2)                      :: frameNum, bufferNum, x, y, filter
        if (printRoutineNames) call writeOutDebug("addToScreenBuffer")

        if (allocated(this%img) .EQV. .FALSE.) call this%loadImage()

        call this%addPartToScreenBuffer(frameNum, bufferNum, x, y, filter, 1, this%img%width, 1, this%img%height)
    end subroutine

    subroutine addPartToScreenBuffer(this, frameNum, bufferNum, x, y, filter, startX, endX, startY, endY)
        class(imageFile), intent(inout) :: this
        integer(2)                      :: frameNum, bufferNum, x, y, filterIn, filter, startX, endX, startY, endY
        integer(2)                      :: xPix, yPix, color, xOnBuff, yOnBuff, div
        integer(2), dimension(3)        :: rgb        
        if (printRoutineNames) call writeOutDebug("addPartToScreenBuffer")

        if (allocated(this%img) .EQV. .FALSE.) call this%loadImage()

        if (startX < 1) startX = 1
        if (startY < 1) startY = 1
        if (endX   < 1) endX   = 1
        if (endY   < 1) endY   = 1

        if (startX > this%img%width)  startX = this%img%width
        if (endX   > this%img%width)  endX   = this%img%width

        if (startY > this%img%height) startY = this%img%height
        if (endY   > this%img%height) endY   = this%img%height

        do yPix = startY , endY, 1
           do xPix = startX , endX, 1

              color = this%img%frames(frameNum, xPix, yPix)  

              xOnBuff = xPix + x - startX
              yOnBuff = yPix + y - startY
            
              if (xOnBuff > wOfScreenBuffer .OR. yOnBuff > hOfScreenBuffer .OR. & 
                  xOnBuff < 1               .OR. yOnBuff < 1) cycle    

              !write(test, "(I0, ' | ', I0)") this%img%transpColor, color
              !call displayDebug(test)  
              if (pickerActive .EQV. .FALSE.) then  
                  if (this%img%transpColor > 1 .AND. this%img%transpColor == color) then
                      !if (xOnBuff <= wOfScreenBuffer .AND. yOnBuff <= hOfScreenBuffer) then   
                      call setBufferPixel(bufferNum, xOnBuff, yOnBuff, -1)
                      cycle   
                      !end if
                  end if
              end if  
              !call writeOutDebug("02")

              select case(filter)
              case(FILTER_RAINBOW)
                   color = color + getUpTo256()
                   if (color > numOfColors) color = color - numOfColors
                    
              case(FILTER_RED)
                   color = changeRGB(color, 1, -1, -1)

              case(FILTER_RED1)
                   color = changeRGB(color, 2, -2, -2)

              case(FILTER_RED2)
                   color = changeRGB(color, 3, -3, -3)

              case(FILTER_BLUE)
                   color = changeRGB(color, -1, -1, 1)

              case(FILTER_BLUE1)
                   color = changeRGB(color, -2, -2, 2)

              case(FILTER_BLUE2)
                   color = changeRGB(color, -3, -3, 3)

              case(FILTER_GREEN)
                   color = changeRGB(color, -1, 1, -1)

              case(FILTER_GREEN1)
                   color = changeRGB(color, -2, 2, -2)

              case(FILTER_GREEN2)
                   color = changeRGB(color, -3, 3, -3)

              case(FILTER_YELLOW)
                   color = changeRGB(color,  1, 1, -1)

              case(FILTER_YELLOW1)
                   color = changeRGB(color,  2, 2, -2)

              case(FILTER_YELLOW2)
                   color = changeRGB(color,  3, 3, -3)

              case(FILTER_DARK)
                   color = changeRGB(color,  -1, -1, -1)

              case(FILTER_DARK1)
                   color = changeRGB(color,  -2, -2, -2)

              case(FILTER_DARK2)
                   color = changeRGB(color,  -3, -3, -3)

              case(FILTER_LIGHT)
                   color = changeRGB(color,   1,  1,  1)

              case(FILTER_LIGHT1)
                   color = changeRGB(color,   2,  2,  2)

              case(FILTER_LIGHT2)
                   color = changeRGB(color,   3,  3,  3)

              case(FILTER_PINK)
                   color = changeRGB(color,  1, -1, 1)

              case(FILTER_PINK1)
                   color = changeRGB(color,  2, -2, 2)

              case(FILTER_PINK2)
                   color = changeRGB(color,  3, -3, 3)

              case(FILTER_TEAL)
                   color = changeRGB(color,  -1, 1, 1)

              case(FILTER_TEAL1)
                   color = changeRGB(color,  -2, 2, 2)

              case(FILTER_TEAL2)
                   color = changeRGB(color,  -3, 3, 3)

              case(FILTER_SHADOW)
                   div = wOfScreenBuffer / standards(getScreenSizeId(), 1)  
                   if (div < 1) div = 1 
                   div = div * 2 

                   if (modulo((xPix + yPix), 2) == 1) then 
                       color = -1 
                   else 
                       color = getBufferPixel(bufferNum, xOnBuff, yOnBuff)
                       if (color /= -1) color = changeRGB(color, -1, -1, -1)
                   end if 

              case(FILTER_TRANSP)
                   if (modulo((xPix + yPix), 2) == 0) color = -1 

              end select

              !write(test, '(I0)') color
              !call displayDebug(test)  
              !call writeOutDebug("03")

              !if (xOnBuff <= wOfScreenBuffer .AND. yOnBuff <= hOfScreenBuffer) then   
              call setBufferPixel(bufferNum, xOnBuff, yOnBuff, color)   
              !end if

           end do 
        end do

    end subroutine    

    function changeRGB(ind, redShift, greenShift, blueShift) result(newInd)
        integer(2), intent(in) :: ind
        integer(2), intent(in) :: redShift, greenShift, blueShift
        integer(2)             :: newInd
    
        integer(2) :: n, group
        integer(2) :: redDigit, greenDigit, blueDigit
        if (printRoutineNames) call writeOutDebug("changeRGB")
    
        n = ind - 1
    
        group      =     n / 64
        redDigit   = mod(n / 16, 4)
        greenDigit = mod(n / 4,  4)
        blueDigit  = mod(n,      4)
    
        redDigit   = max(0_2, min(3_2, redDigit   + redShift))
        greenDigit = max(0_2, min(3_2, greenDigit + greenShift))
        blueDigit  = max(0_2, min(3_2, blueDigit  + blueShift))
    
        newInd = group      * 64  + &
                 redDigit   * 16  + &
                 greenDigit * 4   + &
                 blueDigit        + 1
    end function

    subroutine extractBMP(fname, frameNum)
        character(MAX_PATH_LEN)               :: fname
        integer(2)                            :: frameNum
        integer(2)                            :: red, blue, green
        character(2)                          :: BM   
        integer(4)                            :: dataOffset, infoHeaderSize, w, h, bitsPerPixel, &
                                                 compr, wInd, hInd      
        !character(40)                         :: test   
        integer(2), dimension(:), allocatable :: d
        integer(8)                            :: offset, s   
        integer(1)                            :: rc, rowPadding  
        !integer(1)                            :: t
        if (printRoutineNames) call writeOutDebug("extractBMP")

        offset = 1
        call loadBinary(fname, d, s, .FALSE.)        
        call read2CharFromBin(d, s, offset, BM)    

        if (BM /= "BM") then
            call displayDebug("Invalid BMP file!")
        else
            offset = 11
            
            call readIntFromBin(d, s, offset, dataOffset, 4)
            dataOffset = dataOffset + 1

            !write(test, "(Z4.4)") dataOffset
            !call displayDebug(test)

            call readIntFromBin(d, s, offset, infoHeaderSize, 4)
            if (infoHeaderSize /= 40) then 
                call displayDebug("Header type is not for Windows!")
            else
                call readIntFromBin(d, s, offset, w, 4)
                call readIntFromBin(d, s, offset, h, 4)

                !write(test, "(I0, ' | ', I0)") w, h
                !call displayDebug(test)

                if (frameNum == 1) then
                    imageLoader%img%width  = w 
                    imageLoader%img%height = h 
                else
                    if (imageLoader%img%width /= w .OR. imageLoader%img%height /= h) then  
                        call displayDebug("Image W & H is different from frame #1!")
                        return
                    end if
                end if

                offset = offset + 2
                call readIntFromBin(d, s, offset, bitsPerPixel  , 2)

                !write(test, "(I0)") bmpType
                !call displayDebug(test)       

                if (bitsPerPixel /= 24) then
                    call displayDebug("Must be a 24bit bitmap!")
                    return
                end if

                call readIntFromBin(d, s, offset, compr, 4)
                if (compr /= 0) then
                    call displayDebug("24bit bitmaps cannot be compressed!")
                    return
                end if    
                ! 
                ! The others are not required
                !

                offset = dataOffset

                if (frameNum == 1) then
                    allocate(imageLoader%img%frames( &
                             imageLoader%img%numOfFrames, &
                             w, h), stat = rc)
                    if (rc /= 0) call displayDebug("Failed to allocate image frames!")

                end if

                if (allocated(imageLoader%img%frames)) then
                    rowPadding = modulo(4 - modulo(w * 3, 4), 4)

                    do    hInd = h, 1, -1
                       do wInd = 1, w,  1 
                          blue  = d(offset    )
                          green = d(offset + 1)
                          red   = d(offset + 2)
                                                     
                          imageLoader%img%frames(frameNum, wInd, hInd) = &
                          getClosestColor(red, green, blue)    

                          offset = offset + 3  
                        
                       end do

                  ! Skip the padding at the end of the BMP scanline
                    offset = offset + rowPadding  

                    end do
                end if

            end if
        end if

    end subroutine    

    function insertNum(original, start, num) result(new)
         character(MAX_PATH_LEN)               :: original
         integer(2)                            :: start, num
         character(MAX_PATH_LEN)               :: new
         character(3)                          :: numText
         if (printRoutineNames) call writeOutDebug("insertNum")
         
         write(numText, "(I3.3)") num

         new = original(1 : start - 1) // numText // original(start + 3 : MAX_PATH_LEN )
         !call displayDebug(trim(new))    

    end function 

    subroutine dropImage(this)
         class(imageFile), intent(inout)  :: this
         integer(1)                       :: rc
         if (printRoutineNames) call writeOutDebug("dropImage")

         if (allocated(this%img)) then
             if (allocated(this%img%frames)) then
                 deallocate(this%img%frames, stat = rc)   
                        
                 if (rc /= 0) then
                     call displayDebug("Failed to deallocate image frames!")
                 end if
             end if
             
             deallocate(this%img, stat = rc)   
                        
             if (rc /= 0) then
                 call displayDebug("Failed to deallocate image data!")      
             end if     
         end if

    end subroutine

    subroutine setSpeedScreen(editMode)
       INTEGER                                 :: ITYPE, oldSpeed
       TYPE(WIN_MESSAGE)                       :: MESSAGE
       LOGICAL                                 :: editMode
       if (printRoutineNames) call writeOutDebug("setSpeedScreen")

       canKill      = .FALSE.   

       do
         if (WInfoDialog(CurrentDialog) == 0) exit
         call sleep(1)
       end do 

       CALL WDialogLoad(IDD_SpeedSetter)
       CALL WDialogTitle(getWordInCurrentLang("speedSettings")) 
       CALL WDialogPutString(ID_SpeedOK, getWordInCurrentLang("ok")) 
       CALL WDialogPutString(ID_Speedcancel, getWordInCurrentLang("cancel")) 


       oldSpeed  = speedUpConst - getSpeed() 
       testIndex = 1
   
       call WDialogPutTrackbar(IDF_SpeedTrk, oldSpeed  )
       call WDialogPutInteger( IDF_SpeedVal, oldSpeed  )

       if (editMode .EQV. .TRUE.) then 
           if (allocated(imageLoader%img)) call imageLoader%dropImage()            

           imageLoader%name     = "XXHealMapWalkSE"  
           imageLoader%nameLen  = len_trim(imageLoader%name)
           imageLoader%fileName = "XXHealMapWalkSE.xxp"

           call imageLoader%loadImage()

       end if 
        
       call counttimer.timerStart(PERFECT_WAIT * getSpeed()) 
 
       do
          CALL WDialogSelect(IDD_SpeedSetter)
          CALL WDialogShow(ITYPE=Modal)     
    
          if (WinfoDialog(CurrentDialog) == IDD_SpeedSetter) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     call setSpeed(oldSpeed)
                     EXIT
                  CASE(ID_SpeedCancel) 
                     call setSpeed(oldSpeed)
                     EXIT

                  CASE(ID_SpeedOK)
                     EXIT
                  END SELECT
              end if
       end do 

       canKill = .TRUE.        

    end subroutine

    subroutine testSpeedLoop(editMode)
         logical            :: editMode
         integer            :: s, v, t
         if (printRoutineNames) call writeOutDebug("testSpeedLoop")

         call WDialogGetInteger( IDF_SpeedVal, v)
         call WDialogGetTrackbar(IDF_SpeedTrk, t)

         s = speedUpConst - getSpeed()

         if (v /= s) then
            !s = v
            call WDialogPutTrackbar(IDF_SpeedTrk, v)
            call setSpeed(speedUpConst - v)
         end if

         if (t /= s) then
            !t = v
            call WDialogPutInteger(IDF_SpeedVal, t)
            call setSpeed(speedUpConst - t)
         end if

         if (editMode .EQV. .TRUE.) then
            if (counttimer.timerEnded() .EQV. .TRUE.) then
               testIndex = testIndex + 1 
               call counttimer.timerStart(PERFECT_WAIT * getSpeed())
            end if 

            if (testIndex > imageLoader%img%numOfFrames) testIndex = 1 
            if (testIndex < 1) testIndex = imageLoader%img%numOfFrames 
    
            call imageLoader%addToScreenBuffer(testIndex , 1, 1, 1, NO_FILTER)
         end if   

         CALL setUpTo256()
         CALL buffer2Real() 
    
         if (canKill .EQV. .TRUE.) then 
            if (editMode .EQV. .TRUE.) call eraseBuff() 
            call imageLoader%dropImage()    
            CALL WDialogUnLoad()
            canKill = .FALSE.
        end if


    end subroutine 

    subroutine bitMapWindow()
       INTEGER                                 :: ITYPE, ind, filter
       TYPE(WIN_MESSAGE)                       :: MESSAGE
       !character(10)                  :: msgString
       integer(2)                              :: c 
       if (printRoutineNames) call writeOutDebug("bitMapWindow")

       canKill      = .FALSE.   
       pickerActive = .FALSE.

       do
         if (WInfoDialog(CurrentDialog) == 0) exit
         call sleep(1)
       end do 

       CALL WDialogLoad(IDD_BMP2XXP)
       if (allocated(imageLoader%img)) call imageLoader%dropImage()            

       call counttimer.timerStart(PERFECT_WAIT * getSpeed()) 
       !call displayDebugNum(getSpeed())

       call onlyRunAfterLoad()
       CALL WDialogPutString(ID_XXPName, IMG_DEFAULT)  

       CALL WDialogTitle(getWordInCurrentLang("bmpToXXP")) 
       CALL WDialogPutString(IDF_XXPLABEL1, getWordInCurrentLang("frameIndex")) 
       CALL WDialogPutString(IDF_ANIM, getWordInCurrentLang("animate")) 
       CALL WDialogPutString(IDF_XXPLABEL2, getWordInCurrentLang("transpColor")) 
       CALL WDialogPutString(IDF_TRANS, getWordInCurrentLang("transparent")) 
       CALL WDialogPutString(IDF_ColorPick, getWordInCurrentLang("pickAColor!")) 
       CALL WDialogPutString(IDF_XXPLABEL3, getWordInCurrentLang("testFilter")) 
       CALL WDialogPutString(ID_BMPLoad, getWordInCurrentLang("load")) 
       CALL WDialogPutString(ID_XXPSave, getWordInCurrentLang("save")) 
       CALL WDialogPutString(ID_BMPConvertFolder, getWordInCurrentLang("convertFolder")) 

       justACancel = .FALSE.     
       pleaseStop  = .TRUE.

721    do
          CALL WDialogSelect(IDD_BMP2XXP)
          CALL WDialogShow(ITYPE=Modal)     
    
          if (WinfoDialog(CurrentDialog) == IDD_BMP2XXP) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     EXIT
                  CASE(ID_BMPLoad)
                     if (loadBMP() .EQV. .TRUE.) then
                         call setTrans()
                         call onlyRunAfterLoad()
                     end if

                  CASE(ID_BMPConvertFolder)  
                     call loadAllInFolder()   
                  CASE(ID_XXPSave)
                     call saveBMP2XXP("")

                  CASE(IDF_ColorPick)
                     pickerActive = .TRUE.
                     call WMessageEnable(MouseButDown, Disabled)
                     call WMessageEnable(MouseButUp,   Disabled)

                     call WDialogGetInteger(IDF_SpriteIndex, ind)
                     call WDialogGetInteger(IDF_FilterInd  , filter)
                     call imageLoader%addToScreenBuffer(ind, 1, 1, 1, filter)

                     call WCursorShape(CurCrossHair)
                     call waitAndDraw()

                     c = pickColorFromScreen()   
                     pickerActive = .FALSE.
                     call WCursorShape(CurArrow)

                     call WMessageEnable(MouseButDown, ENABLED)
                     call WMessageEnable(MouseButUp,   ENABLED)

                     if (c > 0) then 
                         imageLoader%img%transpColor = c 
                         call setTrans()
                         call onlyRunAfterLoad()
                     else
                         justACancel = .TRUE.
                     end if

                  END SELECT
              end if
       end do 

       if (justACancel .EQV. .TRUE.) then   
           justACancel = .FALSE.     
           goto 721 
       end if 
       pleaseStop  = .TRUE.
       canKill     = .TRUE.        

    END SUBROUTINE

    subroutine waitAndDraw()
       integer                   :: ind, filter
       if (printRoutineNames) call writeOutDebug("waitAndDraw")

        call WDialogGetInteger(IDF_SpriteIndex, ind)
        call WDialogGetInteger(IDF_FilterInd  , filter)

        call imageLoader%addToScreenBuffer(ind, 1, 1, 1, filter)
        CALL buffer2Real()   

    end subroutine

    subroutine setTrans()
       if (printRoutineNames) call writeOutDebug("setTrans")

        if (imageLoader%img%transpColor == 1) then
            call WDialogPutCheckBox(IDF_Trans , DISABLED)                    
            call WDialogPutInteger(IDF_TransColor , 2)
            call WDialogPutTrackbar(IDF_TransTrk  , 2)
        else
            call WDialogPutCheckBox(IDF_Trans , ENABLED)                    
            call WDialogPutInteger( IDF_TransColor, imageLoader%img%transpColor)
            call WDialogPutTrackbar(IDF_TransTrk  , imageLoader%img%transpColor)
        end if

    end subroutine

    subroutine onlyRunAfterLoad()
       integer(1)                  :: state, state2 
       if (printRoutineNames) call writeOutDebug("onlyRunAfterLoad")

       if (allocated(imageLoader%img)) then
           state  = ENABLED
           if (imageLoader%img%numOfFrames > 1) then  
               state2 = ENABLED
           else
               state2 = DISABLED 
           end if 
 
       else  
           state  = DISABLED
           state2 = DISABLED 
       end if

       CALL WDialogFieldState(ID_XXPSave     , state)  
       CALL WDialogFieldState(IDF_ColorPick  , state)
       CALL WDialogFieldState(IDF_Trans      , state) 
       CALL WDialogFieldState(IDF_Anim       , state2)    
       CALL WDialogFieldState(IDF_FilterInd  , state)  

       call WDialogPutInteger(IDF_SpriteIndex, 1)
       call WDialogPutInteger(IDF_FilterInd  , 0)

    end subroutine 

    subroutine checkImageWindowFields()
       character(NAME_MAX_LEN)   :: name
       integer                   :: ind, filter, animSet, transSet, t1, t2

       if (printRoutineNames) call writeOutDebug("checkImageWindowFields")

       if (canKill .EQV. .FALSE.) then
           if ((pickerActive .EQV. .FALSE.) .AND. (pleaseStop .EQV. .FALSE.)) then
               !call writeOutDebug("2") 
    
               call WDialogGetString(     ID_XXAName, name   )
        
               if (allocated(imageLoader%img)) then 
                   if (imageLoader%img%numOfFrames > 1) then  
                       call WDialogGetCheckBox(IDF_Anim   , animSet)
                       CALL WDialogFieldState(IDF_SpriteIndex, 1 - animSet)
                   else
                       animSet = 0  
                   end if 
        
                   call WDialogGetCheckBox(IDF_Trans     , transSet)
                   CALL WDialogFieldState(IDF_TransColor , transSet) 
                   CALL WDialogFieldState(IDF_TransTrk   , transSet) 
    
                   if (transSet == 1) then
                       CALL WDialogGetInteger( IDF_TransColor, t1)
                       CALL WDialogGetTrackbar(IDF_TransTrk, t2)
                       
                       if (t1 /= imageLoader%img%transpColor) then
                           imageLoader%img%transpColor = t1 
                           CALL WDialogPutTrackbar(IDF_TransTrk, t1)
                       end if 
    
                       if (t2 /= imageLoader%img%transpColor) then
                           imageLoader%img%transpColor = t2 
                           CALL WDialogPutInteger(IDF_TransColor, t2)
                       end if 
    
                   else
                       imageLoader%img%transpColor = 1 
                   end if  
        
                   call WDialogGetInteger(IDF_SpriteIndex, ind)
                   call WDialogGetInteger(IDF_FilterInd  , filter)
    
                   if (animSet == 1) then
                       if (counttimer.timerEnded() .EQV. .TRUE.) then
                           ind = ind + 1 
                           call counttimer.timerStart(PERFECT_WAIT * getSpeed())
                       end if 
                   end if     
    
                   if (ind > imageLoader%img%numOfFrames) ind = 1 
                   if (ind < 1) ind = imageLoader%img%numOfFrames 
    
                   CALL WDialogPutInteger(IDF_SpriteIndex, ind) 
    
                   call imageLoader%addToScreenBuffer(ind, 1, 1, 1, filter)
                   CALL setUpTo256()
                   CALL buffer2Real()    
               
               else 
                   CALL WDialogFieldState(IDF_SpriteIndex, DISABLED) 
                   CALL WDialogFieldState(IDF_TransColor , DISABLED) 
                   CALL WDialogFieldState(IDF_TransTrk   , DISABLED) 
    
               end if  
           end if
        else
           call eraseBuff() 
           call imageLoader%dropImage()
           CALL WDialogUnLoad()
           canKill = .FALSE.
        end if

    end subroutine
 
    subroutine saveBMP2XXP(fun)
        integer(2), dimension(:), allocatable :: d
        integer(2)                            :: rc
        character(NAME_MAX_LEN)               :: name
        character(MAX_PATH_LEN)               :: fname
        character(*)                          :: fun
        integer(8)                            :: offset, s, f, x, y, fullS
        if (printRoutineNames) call writeOutDebug("saveBMP2XXP")

        if (fun == "") then
            fname = FileDialog("img\", .TRUE., "xxp ")  
            call WDialogGetString(ID_XXPName,  name)
            if (fname == "") return
        else
            fname = trim(CWD()) // "\img\" // trim(fun) // ".xxp"
            name  = fun
            
            !call displayDebug(fname)
        end if
            
    !   4   bytes: 'IMG ' 
    !   1   byte : Lenght of Name
    !   lenOfName: Name 
    !   2 bytes  : w       
    !   2 bytes  : h       
    !   1 bytes  : transpColor - 1     
    !   1 bytes  : number of Frames - 1      
    !   (w * h)  * number of Frames  

        fullS = imageLoader%img%width
        fullS = fullS * imageLoader%img%height
        fullS = fullS * imageLoader%img%numOfFrames

        s = 5 + len_trim(name) + 6 + fullS

        allocate(d(s), stat = rc)
        if (rc /= 0) call displayDebug("Failed to allocate XXP bytes!")

        offset = 1

        call writeChars2Bin(d, IMG_FILE_TYPE, 1, 4)

        offset = 5
        call putName(d, offset, trim(name))

        call WriteInt2ToData(d, offset, imageLoader%img%width)
        call WriteInt2ToData(d, offset, imageLoader%img%height)

        d(offset    ) = imageLoader%img%transpColor - 1
        d(offset + 1) = imageLoader%img%numOfFrames - 1
        
        offset = offset + 1

        do f        = 1, imageLoader%img%numOfFrames, 1
           do y     = 1, imageLoader%img%height     , 1
               do x = 1, imageLoader%img%width      , 1
                    offset    = offset + 1   
                    d(offset) = imageLoader%img%frames(f, x, y) - 1
               end do  
           end do 
        end do

        !call writeBin2File(trim(CWD()) // "\img\test.xxp", d, .FALSE., .FALSE.)
        call writeBin2File(fname, d, .TRUE., .TRUE.)

    end subroutine

    subroutine loadImageHeader(num, fname)
        integer(1)                             :: rc
        integer(2)                             :: num
        character(*)                           :: fname
        integer(8)                             :: siz
        integer(2)                             :: stat
        integer(2), dimension(:), allocatable  :: d, temp
        integer(8)                             :: offset
        !character(40)                          :: test
        if (printRoutineNames) call writeOutDebug("loadImageHeader")
        
        call loadBinary(trim(CWD()) // "\img\" // fname, d, siz, .TRUE.)

        !write(test, "(I0)") num    
        !call displayDebug(test // ' ' // fname)    
       
        offset = 1
        call read4CharFromBin(d, siz, offset, imageList(num)%header)  
        if (imageList(num)%header /= IMG_FILE_TYPE) then
            call displayDebug("This is not a valid bitmap file!")
            return
        end if    
    
        call getName(d, offset, imageList(num)%nameLen, imageList(num)%name)
        if (imageList(num)%name == IMG_DEFAULT) call displayDebug(trim(fname) // " has the default IMG name!")

        imageList(num)%fileName = fname    

        deallocate(d, stat = stat)
        if (stat /= 0) call displayDebug("Failed to deallocate the loaded XXP!")

    end subroutine

    subroutine loadImage(this)
        class(imageFile), intent(inout)        :: this
        integer(8)                             :: siz
        integer(2)                             :: stat
        integer(2), dimension(:), allocatable  :: d
        integer(8)                             :: offset, f, x, y
        character(40)                          :: test 
        if (printRoutineNames) call writeOutDebug("loadImage")

        if (allocated(this%img) .EQV. .TRUE.) call this%dropImage()

        call loadBinary(trim(CWD()) // "\img\" // trim(this%fileName), d, siz, .TRUE.)

        offset = 6 + this%nameLen

        allocate(this%img,  stat = stat)
        if (stat /= 0) then
            write(test, "(I0)") stat
            call displayDebug("Failed to allocate imageFile's ImageData! (" // trim(test) // ")")
        else    
            this%img%width       = ReadInt2FromData(d, offset) 
            this%img%height      = ReadInt2FromData(d, offset) 
            this%img%transpColor = d(offset)     + 1
            this%img%numOfFrames = d(offset + 1) + 1

            !write(test, "(I0, ' ', I0, ' ', I0, ' ', I0)") this%img%width, this%img%height, &
            !                                               this%img%transpColor, this%img%numOfFrames
            !
            !call displayDebug(trim(this%fileName) // " " // test)

            allocate(this%img%frames(this%img%numOfFrames, &
                                     this%img%width      , &
                                     this%img%height     ), stat = stat)

            if (stat /= 0) then
                !write(test, "(I0, '|', I0, '|', I0)") this%img%numOfFrames, this%img%width, this%img%height
                !call displayDebug("Dimensions: " // trim(test))

                write(test, "(I0)") stat                
                call displayDebug("Failed to allocate imageFile's frames! (" // trim(test) // ")")
            else   
                offset = offset + 1
    
                do f        = 1, this%img%numOfFrames, 1
                   do y     = 1, this%img%height     , 1
                       do x = 1, this%img%width      , 1
                            offset                   = offset    + 1   
                            this%img%frames(f, x, y) = d(offset) + 1
                       end do  
                   end do 
                end do
            end if
        end if

        deallocate(d, stat = stat)
        if (stat /= 0) call displayDebug("Failed to deallocate the loaded XXP! #2")

    end subroutine

    subroutine loadAllInFolder()
          character(MAX_PATH_LEN)       :: folder, fname
          TYPE(FILE$INFO)               :: DIR_INFO
          INTEGER(KIND=INT_PTR_KIND( )) :: hndl
          INTEGER                       :: NN,i
          character(MAX_PATH_LEN)       :: dirName
       
          character(MAX_PATH_LEN)       :: newFname
          integer(2)                    :: numOfFrames, dotPoz, slashPoz, ind, rc
          logical                       :: ex, r, forceTransp             
          character(NAME_MAX_LEN)       :: n    
          if (printRoutineNames) call writeOutDebug("loadAllInFolder")

          folder = getDir(CWD())  

          if (folder == "") return  

          hndl = FILE$FIRST
          pleaseStop = .TRUE.
          call eraseBuff()   

          DO 
             NN = GETFILEINFOQQ(trim(folder) // '\*.bmp',DIR_INFO, hndl)
	        IF(hndl.eq.FILE$LAST.or.hndl.eq.FILE$ERROR.or.NN.eq.0)exit

             fname = trim(folder) // "\" // dir_info%name
           
             call imageLoader%dropImage()            
    
             do ind = len_trim(fname), 1, -1
                if (fname(ind:ind) == ".") then
                    dotPoz = ind
                    exit    
                end if
             end do       
    
             slashPoz = 0   
    
             do ind = len_trim(fname), 1, -1
                if (fname(ind:ind) == "\") then
                    slashPoz = ind
                    exit    
                end if
             end do       
    
             numOfFrames = 1
    
             if (fname(dotPoz - 3 : dotPoz - 1) == "000") then
                 do ind = 1, 255, 1
                    newFname = insertNum(fname, dotPoz - 3, ind)
    
                    inquire(file=newFname, exist = ex)
                    if (ex .EQV. .FALSE.) exit
                    numOfFrames = numOfFrames + 1
                 end do
    
             end if
    
            allocate(imageLoader%img, stat = rc) 
            if (rc /= 0) call displayDebug("Failed to allocate image data for tester!")
    
            imageLoader%img%numOfFrames = numOfFrames 
    
            if (fname(dotPoz - 3 : dotPoz - 1) == "000") then
                n = fname(slashPoz + 1:dotPoz - 4)
            else
                if (isNum(fname(dotPoz - 3 : dotPoz - 1), .FALSE.)) cycle

                n = fname(slashPoz + 1:dotPoz - 1)
            end if
       
            forceTransp = (fname(slashPoz + 1:slashPoz + 1) == '_') 
            if (forceTransp) n = n(2:len_trim(n))

            call extractBMP(fname, 1)
    
            if ((imageLoader%img%width > wOfScreenBuffer / 4 * 3 .AND. imageLoader%img%height > hOfScreenBuffer / 4 * 3) &
            .OR. forceTransp .EQV. .TRUE.) then
                imageLoader%img%transpColor = 1    
            else  
                imageLoader%img%transpColor = getTransColorFromFrame(imageLoader%img%frames)  
            end if
       
            if (numOfFrames > 1) then
                 do ind = 1, 255, 1
                    newFname = insertNum(fname, dotPoz - 3, ind)
    
                    inquire(file=newFname, exist = ex)
                    if (ex .EQV. .FALSE.) exit
                    call extractBMP(newFname, ind + 1)
    
                 end do
            end if 

            call saveBMP2XXP(n)
            
          END DO

        !pleaseStop = .FALSE.
        call eraseBuff()   
        call imageLoader%dropImage()            

    end subroutine  

END MODULE ImageFactory
