MODULE FolderParser

      USE WINTERACTER
      USE RESID
      USE debugWindow
      USE winAPIs
      use IFPORT
      use engineConstants  
      use TIA  
      use Adlib  
      use subs
      use imageFactory    
      use dict
      use GameObject  

      IMPLICIT NONE  

      PRIVATE
      PUBLIC             :: getFolder
      logical, parameter :: printRoutineNames = .FALSE.                                                  

      CONTAINS
      
      subroutine getFolder(folder, extension)
          character(*)                  :: folder, extension  
          TYPE(FILE$INFO)               :: DIR_INFO
          INTEGER(KIND=INT_PTR_KIND( )) :: hndl
          INTEGER                       :: NN,n,i
          character(MAX_PATH_LEN)       :: dirName
          if (printRoutineNames) call writeOutDebug("getFolder")
            
          call WindowOutStatusBar(1, trim(folder) // '\*.' // (trim(extension)))       

          N = 0
          hndl = FILE$FIRST
          DO 
             NN = GETFILEINFOQQ(trim(CWD()) // '\' // trim(folder) // '\*.' // (trim(extension)),DIR_INFO, hndl)
	        IF(hndl.eq.FILE$LAST.or.hndl.eq.FILE$ERROR.or.NN.eq.0)exit
             N = N + 1
          END DO

          select case(extension)
          case("xxt")
              call initTiaList(N)  
          case("xxa")
              call initAdlibList(N)  
          case("xxp")
              call initImageList(N) 
          case("xxd")
              call setNumOfLangs(N) 
          case("xxo")
              call initObjList(N) 
          end select

          hndl = FILE$FIRST
    
          N = 0  
          DO 
             NN = GETFILEINFOQQ(trim(CWD()) // '\' // trim(folder) // '\*.' // (trim(extension)),DIR_INFO, hndl)
	        IF(hndl.eq.FILE$LAST.or.hndl.eq.FILE$ERROR.or.NN.eq.0)exit
             N = N + 1

             select case(extension)
             case("xxt")
                  call loadTIAFile(N, dir_info%name)
             case("xxa")
                  call loadAdlibHeader(N, dir_info%name)
             case("xxp")
                  call loadImageHeader(N, dir_info%name)
             case("xxd")
                  call loadDict(N, dir_info%name)
             case("xxo")
                  call loadObjFile(N, dir_info%name, .TRUE.)
             end select

          END DO

          call WindowOutStatusBar(1, "")       

      end subroutine       

END MODULE FolderParser
