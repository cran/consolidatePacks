#' drDriver
#'
#' @import vprint
#' @import stringr
#' @import utils
#' @import devtools
#'
#' @description invoke functions to incorporate dependencies into package
#'
#' @param f character string name of the function whose dependencies are to be resolved
#' @param r character string path name of the package containing the dependencies
#' @param pack2Copy character string path name of the package directory that contains function f
#' @param ck Boolean if TRUE perform check() at the end of the processing stream
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#'
#' # or (for this example and others in this package)
#'
#' # download previous archived version of foodwebWrapper
#' # package foodwebWrapper_1.1.0.tar.gz	from
#' # https://cran.r-project.org/src/contrib/Archive/foodwebWrapper/
#' # and
#' # download previous archived version of mvbutils package
#' # mvbutils_2.8.232.tar.gz	from
#' # https://cran.r-project.org/src/contrib/Archive/mvbutils/
#'
#' f<-"foodwebWrapper"
#' r<-"/Users/barryzeeberg/personal/mvbutil_download/mvbutils/"
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' drDriver(f,r,pack2Copy,ck=FALSE,verbose=2)
#' }
#'
#' @details
#' The purpose of this package is to remove the @import dependence of an external package
#' by consolidating the functions into your package. This may be necessary when the @import
#' package is decommissioned by CRAN, and you do not want your dependent package to also
#' be decommissioned.
#'
#' Because changes are made to files in the R package directory files,
#' a copy is automatically made of the input parameter pack2Copy
#'
#' Packages r and pack2Copy should both be loaded in the search() path using library()
#' The contents of the .R file from the package r might need to be copied and pasted into
#' the R Console window or the RStudio Console window, in order to pick up functions that
#' are not exported.
#'
#' Some @import lines from the r file might need to be manually added to the .R file
#' of the packCopy package directory after running drDriver()
#'
#' @return returns no values, but has side effect of modifying some files in packCopy
#'
#' @export
drDriver<-
	function(f,r,pack2Copy,ck=TRUE,verbose=c(1,2,4,5,6)) {

		packCopy<-workingCopy(pack2Copy)
		vprint(4,verbose,sprintf("Working copy of R package directory is %s",packCopy))
		checkConsistency(f,basename(r),basename(packCopy),verbose)

		funcs<-dependsRecDriver(f,sprintf("%s",basename(r)),verbose)

		flist<-getCodes(r,c(funcs,"globalVariables"),verbose) # retrieve the code for given functions from the .R file
		vprint(4,verbose,names(flist))

		addCode(packCopy,flist,basename(r),verbose)
		removeImport(packCopy,basename(r),verbose)
		removeColons(packCopy,basename(r))
		addMan(r,packCopy,funcs,verbose)
		addImports(r,packCopy)

		if(ck) {
			x<-devtools::check(packCopy, vignettes = FALSE, args = c("--no-examples", "--no-tests"))
			vprint(4,verbose,x)
		}

		vprint(1,verbose,"Remember to update version number and date in the DESCRIPTION file")
		vprint(1,"To open the package in RStudio, Finder > Open Project in New Session . . .")
		vprint(1,"For mac, press Command + Shift + G to open the 'Go to the folder' window")
		vprint(1,sprintf("Then copy and paste %s into the text box in the 'Go to the folder' window",dirname(packCopy)))
	}

#' retrieveImports
#'
#' @description retrieve imports from r package
#'
#' @param r character string name of package containing the dependencies
#' @param packCopy character string name of the p package
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' retrieveImports(r="mvbutils",packCopy="foodwebWrapper")
#' }
#'
#' @return returns a vector of character strings containing the names of the needed import packages
#'
#' @export
retrieveImports<-
	function(r,packCopy) {
		imports1<-names(getNamespaceImports(r))
		imports2<-names(getNamespaceImports(packCopy))

		return(setdiff(imports1,imports2))
	}

#' workingCopy
#'
#' @description make a working copy of the orginal R package directory
#'
#' @param pack character string path name of the original package directory
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' packCopy<-workingCopy(pack2Copy)
#' print(sprintf("Working copy of R package directory is %s",packCopy))
#' }
#'
#' @return returns the pathname of the working copy
#'
#' @export
workingCopy<-
	function(pack) {
		packName<-basename(pack)
		dir<-tempdir()
		if(!dir.exists(dir))
			dir.create(dir)
		file.copy(from = pack, to = dir, overwrite=TRUE, recursive=TRUE)
		return(sprintf("%s/%s",dir,packName))
	}

#' checkConsistency
#'
#' @description check whether it is ok for user to proceed
#'
#' @param f character string name of the function whose dependencies are to be resolved
#' @param r character string path name package containing the dependencies
#' @param packCopy character string name of the p package
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' checkConsistency(f="foodwebWrapper",r="mvbutils",packCopy="foodwebWrapper")
#' }
#'
#' @return returns no values, but has side effect of stopping execution if error is detected
#'
#' @export
checkConsistency<-
	function(f,r,packCopy,verbose=5) {
		s<-search()
		# is r loaded in search() path
		if(!(sprintf("package:%s",r) %in% s))
			stop(sprintf("%s must be loaded in search() space",r))

		# is packCopy loaded in search() path
		if(!(sprintf("package:%s",packCopy) %in% s))
			stop(sprintf("%s must be loaded in search() space",packCopy))

		# is f a function in packCopy
		fun<-unique(unlist(strsplit(utils::lsf.str(sprintf("package:%s",packCopy))," : function",fixed=TRUE)))
		if(!(f %in% fun))
			stop(sprintf("%s is not a function in %s",f,packCopy))

		# is r referenced in @import in packCopy
		if(!(r %in% names(getNamespaceImports(packCopy))))
			vprint(5,verbose,sprintf("checkConsistency: %s is not validated as an @import in %s (might be false negative)",r,packCopy))
	}

#' dependsRecDriver
#'
#' @description retrieve names of required functions
#'
#' @param f character string name of a function whose dependencies are to be resolved
#' @param p character string name of package to be used for resolving dependencies in f
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' # a couple levels of recursion
#' v<-dependsRecDriver("foodweb","mvbutils",2)
#' # a lot of levels of recursion
#' v<-dependsRecDriver("HTGM4Ddriver","HTGM4D",2)
#' }
#'
#' @return returns a vector of character strings containing the names of required functions
#'
#' @export
dependsRecDriver<-
	function(f,p,verbose=2) {
		tmp_path <- tempfile(pattern = "my_data", fileext = ".txt")
		file.create(tmp_path)
		functions<-unique(unlist(strsplit(utils::lsf.str(envir = asNamespace(p), all.names = TRUE)," : function",fixed=TRUE)))

		functions<-c(functions,"find.web")
		functions2<-vector("character",length(functions))
		j<-0
		for(i in 1:length(functions))
			if(exists(functions[i])) {
				j<-j+1
				functions2[j]<-functions[i]
				get(functions2[j])
			}

		dependsRec(f,functions2[1:j],0,tmp_path,10,verbose)

		return(unique(readLines(tmp_path)))
	}

#' dependsRec
#'
#' @description recursively retrieve dependencies
#'
#' @param f character string name of a function
#' @param functions vector of character strings names of functions
#' @param n integer designating the level of the recursion
#' @param ofile character string path name of an output file
#' @param maxRec integer terminate recursion after this level
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # best to run this via dependsRecDriver()
#' }
#'
#' @details both() requires that the package in which f is defined should be
#' loaded in the search path
#'
#' @return returns no values but has side effect of writing a file to disk
#'
#' @export
dependsRec<-
	function(f,functions,n,ofile,maxRec=10,verbose=2) {
		# maxRec protects against an infinite loop in the event that a recursive function is encountered
		if(length(f)==0 | n>=maxRec)
			return()

		n<-n+1

		vprint::vprint(2,verbose,"_________________________________________")
		vprint::vprint(2,verbose,sprintf("Recursion Level = %d",n))
		vprint::vprint(2,verbose,f)
		vprint::vprint(2,verbose,"")

		for(i in 1:length(f)) {
		  vprint::vprint(2,verbose,sprintf("Function Number = %d Function = %s",i,f[i]))
			globs<-all.names(body(f[i]), functions = TRUE, unique = TRUE)
			gf<-unique(intersect(globs,functions))
			if(length(gf)>0) {
			  vprint::vprint(2,verbose,"functions list:")
			  vprint::vprint(2,verbose,gf)
				write(gf, file = ofile, append = TRUE, ncolumns = 1)
			}
			dependsRec(gf,functions,n,ofile,maxRec,verbose)
		}
	}

#' retrieveFuncs
#'
#' @description retrieve the code in a set of functions from a loaded package
#'
#' @param funcs vector of character strings containing the names of functions
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' retrieveFuncs("foodweb")
#' }
#'
#' @details although this function works, it is better to use getCodes().
#' getCodes() parses the .R file, whereas retrieveFuncs() can process only
#' the functions that are in the global environment, so it misses funcitons
#' that are not exported.
#'
#' @return returns a list of vectors of character strings containing function code
#'
#' @export
retrieveFuncs<-
	function(funcs) {
		l<-list()
		for(func in funcs) {
			f<-deparse(get(func,envir = .GlobalEnv))
			l[[func]]<-editF(func,f)
		}
		return(l)
	}

#' editF
#'
#' @description minor adjustment of the retrieved code to be suitable for inclusion
#' in package .R file
#'
#' @param fname character string containing function name
#' @param f vector of character strings comprising function code
#'
#' @examples
#' editF(fname="fake",f="fake line")
#'
#' @return returns modified version of function code
#'
#' @export
editF<-
	function(fname,f) {
		lf<-length(f)
		return(c(sprintf("%s<-",fname), f))
	}

#' getCodes
#'
#' @description retrieve the code for given functions from the .R file
#'
#' @param pack character string path name of the p package directory
#' @param fs vector of character string names of the functions to be retrieved
#' @param verbose integer param passed to vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' pack<-"/Users/barryzeeberg/personal/mvbutil_download/mvbutils/"
#' codes<-getCodes(pack,c("globalVariables","foodweb","%&%"))
#' }
#'
#' @return returns a list of the codes for the given functions. The elements of the list are of unusual class
#' "call" or "<-". See details for more info.
#'
#' @details
#'		# print(class(flist))
#'		# [1] "list"
#'		# print(length(flist))
#'		# [1] 10
#'		# print(names(flist))
#' 		# [1] "foodweb"       "find.funs"     "%is.a%"        "extract.named" "%matching%"    "named"         "lsall"
#' 		# [8] "%except%"      "mcachees"      "pos"
#'		# print(class(flist[[1]]))
#'		# [1] "<-"
#'		# x<-deparse(flist[[1]])
#'		# print(class(x))
#'		# [1] "character"
#'		# print(length(x))
#'		# [1] 45
#'		# print(x[1:10])
#' 		# [1] "\"foodweb\" <- function(funs, where = 1, charlim = 80, prune = character(0), "
#' 		# [2] "    rprune, ancestors = TRUE, descendents = TRUE, plotting = TRUE, "
#' 		# [3] "    plotmath = FALSE, generics = c(\"c\", \"print\", \"plot\", \"[\"), "
#' 		# [4] "    lwd = 0.5, xblank = 0.18, border = \"transparent\", boxcolor = \"white\", "
#' 		# [5] "    textcolor = \"black\", color.lines = TRUE, highlight = \"red\", "
#' 		# [6] "    ...) {"
#' 		# [7] "    oldpar <- par(..., no.readonly = TRUE)"
#'		# [8] "    on.exit(par(oldpar))"
#'		# [9] "    charlim <- charlim/par(\"cex\")"
#'		# [10] "    par(lwd = lwd)"
#'
#' @export
getCodes<-
	function(pack,fs,verbose=c(5,6)) {
		# process .R file
		l<-list.files(sprintf("%s/R/",pack),pattern=".*.R",full.names=TRUE)
		if(length(l)==0) {
			vprint(6,verbose,sprintf("%s/R/",pack))
			stop("zero number of .R files in R directory")
		}
		if(length(l)>1) {
			print(sprintf("%s/R/",pack))
			print(l)
			n<-as.integer(readline(prompt = "Enter number of desired .R file: "))
			l[1]<-l[n]
		}

		flist<-list()
		txt<-readLines(l[1],warn=FALSE)
		x<-as.list(parse(l[1]))

		for(f in fs) {
			pattern<-sprintf("^\\s*\"*%s\"*\\s*[<(]",stringr::str_escape(f)) # handles either globalVariables( or "foodweb" <-
			g<-grep(pattern,x)
			if(length(g)!=1) {
				vprint(5,verbose,sprintf("getCode did not find function %s()",f))
				next
			}
			flist[[f]]<-x[[g]]
		}

		return(flist)
	}

#' getCode
#'
#' @description retrieve the code for a given function from the .R file
#'
#' @param pack character string path name of the p package directory
#' @param f character string name of the function to be retrieved
#' @param verbose integer param passed to vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' code<-getCode("/Users/barryzeeberg/personal/mvbutil_download/mvbutils/","globalVariables")
#' }
#'
#' @return returns the code for a given function
#'
#' @export
getCode<-
	function(pack,f,verbose=c(5,6)) {
		# process .R file
		l<-list.files(sprintf("%s/R/",pack),pattern=".*.R",full.names=TRUE)
		if(length(l)==0) {
			vprint(6,verbose,sprintf("%s/R/",pack))
			stop("zero number of .R files in R directory")
		}
		if(length(l)>1) {
			print(sprintf("%s/R/",pack))
			print(l)
			n<-as.integer(readline(prompt = "Enter number of desired .R file: "))
			l[1]<-l[n]
		}

		txt<-readLines(l[1],warn=FALSE)

		x<-as.list(parse(l[1]))

		pattern<-sprintf("^\\s*%s\\s*[<(]",f)

		g<-grep(pattern,x)

		if(length(g)!=1) {
			vprint(5,verbose,sprintf("getCode did not find function %s",f))
			return(NULL)
		}

		return(x[[g]])
	}

#' codeR
#'
#' @description convert contents of funcs into a vector of character strings
#' containing code for functions
#'
#' @param funcs list of character vectors containing code for functions
#'
#' @examples
#' l<-list()
#' l[["fake"]]<-"line of fake"
#' x<-codeR(l)
#'
#' @return returns a vector of character strings containing code for functions
#'
#' @export
codeR<-
	function(funcs) {
		code<-vector("character",0)
		for(func in names(funcs)) {
			x<-funcs[[func]]
			g<-grep("^%",func) # deal with crazy function names like '%in%'
			if(length(g)>0) {
				x[1]<-gsub("^%","'%",x[1])
				x[1]<-gsub("%<-","%'<-",x[1])
			}
			code<-c(code,x)
		}
		return(code)
	}

#' addCode
#'
#' @description add needed functions to package .R file
#'
#' @param pack character string path name of the p package directory
#' @param flist return value of getCodes()
#' @param r character string name of the package containing the needed functions
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' pack<-workingCopy(pack2Copy)
#' p<-"/Users/barryzeeberg/personal/mvbutil_download/mvbutils/"
#' flist<-getCodes(p,c("globalVariables","foodweb","%&%"))
#' addCode(pack,flist,"mvbutils")
#' }
#'
#' @return returns no value but has side effect of saving a file to disk
#'
#' @export
addCode<-
	function(pack,flist,r,verbose=2) {
		l<-list.files(sprintf("%s/R/",pack),pattern=".*.R",full.names=TRUE)
		if(length(l)==0) {
			vprint(6,verbose,sprintf("%s/R/",pack))
			stop("zero number of .R files in R directory")
		}
		if(length(l)>1) {
			print(sprintf("%s/R/",pack))
			print(l)
			n<-as.integer(readline(prompt = "Enter number of desired .R file: "))
		}
		f<-readLines(l[n],warn=FALSE)
		vprint::vprint(2,verbose,sprintf("addCode copying code to %s",l[n]))
		for(i in 1:length(flist)) {
			code<-deparse(flist[[i]])
			# must change package name in "globalVariables" from r to basename(pack)
			if(names(flist)[[i]]=="globalVariables")
				code<-sub(pattern=r,replacement=basename(pack),x=code)
			f<-c(f,code)
		}

		writeLines(f,l[n])
	}

#' removeImport
#'
#' @description remove #' @import from .R file and remove import from DESCRIPTION file
#'
#' @param pack character string path name of the p package directory
#' @param remove character string name of package to be removed from @import
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' pack<-workingCopy(pack2Copy)
#' remove<-"mvbutils"
#' removeImport(pack,remove,2)
#' }
#'
#' @return returns no values, but has side effect of modifying some files in packCopy
#'
#' @export
removeImport<-
	function(pack,remove,verbose=c(2,5)) {
		# process .R file
		l<-list.files(sprintf("%s/R/",pack),pattern=".*.R",full.names=TRUE)
		if(length(l)==0) {
			print(sprintf("%s/R/",pack))
			stop("no .R files in R directory")
		}
		if(length(l)>1) {
			print(sprintf("%s/R/",pack))
			print(l)
			n<-as.integer(readline(prompt = "Enter number of desired .R file: "))
			l[1]<-l[n]
		}

		f<-readLines(l[1],warn=FALSE)

		x<-sprintf("^#' @import.+ %s",remove) # might be import or importFrom
		g<-grep(x, f, value = FALSE)

		if(length(g)!=1)
			vprint(5,verbose,"oops, you must remove @import from .R file by hand")

		else {
		  vprint::vprint(2,verbose,sprintf("removeImport deleting @import from %s",l[1]))
			writeLines(f[-g],l[1])
		}

		# process DESCRIPTION file
		l<-list.files(sprintf("%s/",pack),pattern="DESCRIPTION",full.names=TRUE)
		if(length(l)!=1) {
			print(sprintf("%s/",pack))
			print(l)
			stop("wrong number of DESCRIPTION files")
		}
		f<-readLines(l[1],warn=FALSE)

		x<-sprintf("^\\s*%s,*\\s*$",remove)
		g<-grep(x, f, value = FALSE)

		if(length(g)!=1)
			vprint(5,verbose,"oops, you must remove import directive in DESCRIPTION file by hand")

		else {
		  vprint::vprint(2,verbose,sprintf("removeImport deleting import from %s",l[1]))
			writeLines(f[-g],l[1])
		}

		# process NAMESPACE file
		l<-list.files(sprintf("%s/",pack),pattern="NAMESPACE",full.names=TRUE)
		if(length(l)!=1) {
			print(sprintf("%s/",pack))
			print(l)
			stop("wrong number of NAMESPACE files")
		}
		f<-readLines(l[1],warn=FALSE)

		x<-sprintf("import.+%s",remove) # might be import or importFrom
		g<-grep(x, f, value = FALSE)

		if(length(g)!=1)
			vprint(5,verbose,"oops, you must remove import directive in NAMESPACE file by hand")

		else {
			vprint::vprint(2,verbose,sprintf("removeImport deleting import from %s",l[1]))
			writeLines(f[-g],l[1])
		}
	}

#' removeColons
#'
#' @description remove : or :: or ::: references to a specified package from .R file
#'
#' @param pack character string path name of the p package directory
#' @param remove character string name of package to be removed
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' pack<-workingCopy(pack2Copy)
#' remove<-"mvbutils"
#' removeColons(pack,remove)
#' }
#'
#' @return returns no values, but has side effect of modifying some files in packCopy
#'
#' @export
removeColons<-
	function(pack,remove) {
		# process .R file
		l<-list.files(sprintf("%s/R/",pack),pattern=".*.R",full.names=TRUE)
		if(length(l)==0) {
			print(sprintf("%s/R/",pack))
			stop("no .R files in R directory")
		}
		if(length(l)>1) {
			print(sprintf("%s/R/",pack))
			print(l)
			n<-as.integer(readline(prompt = "Enter number of desired .R file: "))
			l[1]<-l[n]
		}

		f<-readLines(l[1],warn=FALSE)

		x<-sprintf("%s:+",remove) # might be : or :: or :::
		writeLines(gsub(x,"",f),l[1])
	}


#' addMan
#'
#' @description copy .Rd files between two package directories
#'
#' @param man character string path name of the directory supplying the man files
#' @param packCopy character string path name of the p package directory
#' @param funcs vector of character strings, names of functions whose .Rd are needed
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' packCopy<-workingCopy(pack2Copy)
#' man<-"/Users/barryzeeberg/personal/mvbutil_download/mvbutils/"
#' funcs<-"pos"
#' addMan(man,packCopy,funcs)
#' }
#'
#'
#' @return returns no values, but has side effect of modifying some files in packCopy
#'
#' @export
addMan<-
	function(man,packCopy,funcs,verbose=2) {
		for(func in funcs) {
			from<-sprintf("%s/%s.Rd",man,func)
			to<-sprintf("%s/man/%s.Rd",packCopy,func)
			vprint::vprint(2,verbose,sprintf("addMan copying: "))
			vprint::vprint(2,verbose,sprintf("from %s ",from))
			vprint::vprint(2,verbose,sprintf("to %s",to))
			file.copy(from = from, to = to)
		}
	}

#' addImports
#'
#' @description copy imports from r to packCopy
#'
#' @param r character string path name package containing the dependencies
#' @param packCopy character string path name of the p package
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' r<-"/Users/barryzeeberg/personal/mvbutil_download/mvbutils/"
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' packCopy<-workingCopy(pack2Copy)
#' addImports(r,packCopy)
#' }
#'
#' @return returns no value but has side effect of updating some files in packCopy directory
#'
#' @export
addImports<-
	function(r,packCopy,verbose=5) {
		need<-retrieveImports(basename(r),basename(packCopy))
		addImportsToR(packCopy,need,verbose)
		addImportsToDESCRIPTION(packCopy,need,verbose)
	}

#' addImportsToR
#'
#' @description add imports to packCopy package .R file
#'
#' @param pack character string path name of the p package
#' @param need return value of retrieveImports()
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' packCopy<-workingCopy(pack2Copy)
#' addImportsToR(packCopy,need=c("xyz","abc"))
#' }
#'
#' @return returns no value, but has side effect of adding imports to the .R file
#'
#' @export
addImportsToR<-
	function(pack,need,verbose=5) {
		# process .R file
		l<-list.files(sprintf("%s/R/",pack),pattern=".*.R",full.names=TRUE)
		if(length(l)==0) {
			print(sprintf("%s/R/",pack))
			stop("no .R files in R directory")
		}
		if(length(l)>1) {
			print(sprintf("%s/R/",pack))
			print(l)
			n<-as.integer(readline(prompt = "Enter number of desired .R file: "))
			l[1]<-l[n]
		}

		txt<-readLines(l[1],warn=FALSE)
		lines<-grep("^#' @import",txt)

		if(length(lines)==0) {
			vprint(5,verbose,"addImportsToR: did not find #' @import - you need to add #' @import manually: ")
			vprint(5,verbose,need)
		}

		else {
			v<-vector("character",length(need))
			for(i in 1:length(need))
				v[i]<-sprintf("#' @import %s",need[i])

			x<-c(
				txt[1:(lines[1]-1)],
				v,
				txt[lines[1]:length(txt)]
				)

			writeLines(x,l[1])
		}
	}

#' addImportsToDESCRIPTION
#'
#' @description add imports to packCopy package .R file
#'
#' @param pack character string path name of the p package
#' @param need return value of retrieveImports()
#' @param verbose integer parameter for vprint()
#'
#' @examples
#' \dontrun{
#' # run this with your own packages
#' dir1<-"/Users/barryzeeberg/personal/hearts/"
#' dir2<-"hearts_card_game_bayesian_inference/packages/foodwebWrapper"
#' pack2Copy<-sprintf("%s/%s",dir1,dir2)
#' packCopy<-workingCopy(pack2Copy)
#' addImportsToDESCRIPTION(packCopy,need=c("xyz","abc"))
#' }
#'
#' @return returns no value, but has side effect of adding imports to the DESCRIPTION file
#'
#' @export
addImportsToDESCRIPTION<-
	function(pack,need,verbose=5) {
		# process DESCRIPTION file
		l<-list.files(sprintf("%s/",pack),pattern="DESCRIPTION",full.names=TRUE)
		if(length(l)!=1) {
			print(sprintf("%s/",pack))
			print(l)
			stop("wrong number of DESCRIPTION files")
		}
		txt<-readLines(l[1],warn=FALSE)

		lines<-grep("Imports:",txt)

		if(length(lines)==0) {
			vprint(5,verbose,"addImportsToDESCRIPTION: did not find Imports: - you need to add Imports: manually: ")
			vprint(5,verbose,need)
		}

		else {
			v<-vector("character",length(need))
			for(i in 1:length(need))
				v[i]<-sprintf("\t%s,",need[i])


			x<-c(
				txt[1:lines[1]],
				v,
				txt[(lines[1]+1):length(txt)]
				)

			writeLines(x,l[1])
		}
	}
