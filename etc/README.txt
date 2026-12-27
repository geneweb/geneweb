GeneWeb 7.01

Open the START.htm page

If you intend to open a base, you must have started the gwd program
by double clicking on the gwd.bat (Windows), gwd.command (macOS) or gwd.sh (Linux) icon.
If you intend to manage or create a base,  you must have started the gwsetup program
by double clicking on the gwsetup.bat (Windows), gwsetup.command (macOS) or gwsetup.sh (Linux) icon.

geneweb.command (macOS) or geneweb.sh (Linux) stops the gwd and gwsetup that use the same
ports, starts both programs and opens START.htm. On macOS, it also minimises its window.

Folder of the bases

On macOS and Linux, your bases are in the folder
  ~/.local/share/geneweb/bases
(or $XDG_DATA_HOME/geneweb/bases if this variable is set).
The option -bd of gwd and gwsetup chooses another one, for example:
  ./gwd.sh -bd /path/to/my/bases

In the previous versions, the bases were in the folder "bases" of the distribution.
To find them again, with their images and their .gwf files, stop gwd and gwsetup,
then copy the old folder (nothing is overwritten):
  mkdir -p ~/.local/share/geneweb/bases
  rsync -av --ignore-existing /old/distribution/bases/ ~/.local/share/geneweb/bases/

On macOS, security constraints from Apple will require several steps before you can run GeneWeb:
- when clicking on one of the xxx.command icons, or launching ./xxx in command line mode
  you will be prevented from executing the command or the program
- earlier versions of macOS may simply ask you to confirm that you wont to execute the program
- with more recent versions, you have to open "systems settings", "privacy and security" where you 
  will be asked to authorize execution of program xxx.
  When effectively running the program, you may be asked to provide the system password

Installation in CGI mode

CGI mode is somewhat more tricky to install and assumes you have installed Apache.
The full source files distribution contains an example of CGI Installation in the test folder.

Before executing install-cgi.sh, you must adjust some of your own configuration
in the install-cgi.sh script and in install-cgi/gwd.cgi:
- WEB-ROOT : the web root of your Apache server
- MY-BASES : your bases folder

     -----------------

See the file CHANGES in the present directory for the changes since
the previous versions.
Changes are also reported in the download documentation WiKi page
https://geneweb.tuxfamily.org/wiki/download

     -----------------

GeneWeb is Copyright (c) 1998-2023 INRIA.
Original creator Daniel de Rauglaudre

Remarks, suggestions, questions, bug reports to:
  https://github.com/geneweb/geneweb/issues
  or
  https://framalistes.org/sympa/subscribe/geneweb

Please specify the version number above, the system you use (Unix,
Windows, Mac) and if possible the commit number shown when positioning the
mouse over the version number on the welcome page.
