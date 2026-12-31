;;; ngit-instaweb.el --- configure a local Gitweb server -*- lexical-binding: t; -*-

(require 'ngit-write)
(require 'ngit-transport)

(defvar ngit-http-wire--scratch)
(defvar ngit-http-wire--start)

(defconst ngit-instaweb--usage
  (concat "usage: git instaweb [options] (--start | --stop | --restart)\n\n"
          "    -l, --[no-]local      only bind on 127.0.0.1\n"
          "    -p, --[no-]port ...   the port to bind to\n"
          "    -d, --[no-]httpd ...  the command to launch\n"
          "    -b, --[no-]browser ...\n"
          "                          the browser to launch\n"
          "    -m, --[no-]module-path ...\n"
          "                          the module path (only needed for apache2)\n\n"
          "Action\n"
          "    --[no-]stop           stop the web server\n"
          "    --[no-]start          start the web server\n"
          "    --[no-]restart        restart the web server\n\n"))

(defconst ngit-instaweb--long-options
  '("--local" "--port" "--httpd" "--browser" "--module-path" "--stop" "--start"
    "--restart" "--no-local" "--no-port" "--no-httpd" "--no-browser" "--no-module-path"
    "--no-stop" "--no-start" "--no-restart" "--help"))

(defun ngit-instaweb--option (key)
  "Expand a unique Instaweb option prefix KEY."
  (if (or (member key ngit-instaweb--long-options)
          (equal key "--") (not (string-prefix-p "--" key)))
      key
    (let ((options (seq-filter (lambda (option) (string-prefix-p key option))
                               ngit-instaweb--long-options)))
      (cond ((not options) key)
            ((not (cdr options)) (car options))
            (t (ngit-native-write-stderr
                (format "error: ambiguous option: %s (could be %s or %s)\n"
                        (substring key 2) (car options) (cadr options)))
               (ngit-native-write-stderr ngit-instaweb--usage)
               (ngit--die-with 129 ""))))))

(defconst ngit-instaweb--mimetypes
  '((".pdf" . "application/pdf")
    (".sig" . "application/pgp-signature")
    (".spl" . "application/futuresplash")
    (".class" . "application/octet-stream")
    (".ps" . "application/postscript")
    (".torrent" . "application/x-bittorrent")
    (".dvi" . "application/x-dvi")
    (".gz" . "application/x-gzip")
    (".pac" . "application/x-ns-proxy-autoconfig")
    (".swf" . "application/x-shockwave-flash")
    (".tar.gz" . "application/x-tgz")
    (".tgz" . "application/x-tgz")
    (".tar" . "application/x-tar")
    (".zip" . "application/zip")
    (".mp3" . "audio/mpeg")
    (".m3u" . "audio/x-mpegurl")
    (".wma" . "audio/x-ms-wma")
    (".wax" . "audio/x-ms-wax")
    (".ogg" . "application/ogg")
    (".wav" . "audio/x-wav")
    (".gif" . "image/gif")
    (".jpg" . "image/jpeg")
    (".jpeg" . "image/jpeg")
    (".png" . "image/png")
    (".xbm" . "image/x-xbitmap")
    (".xpm" . "image/x-xpixmap")
    (".xwd" . "image/x-xwindowdump")
    (".css" . "text/css")
    (".html" . "text/html")
    (".htm" . "text/html")
    (".js" . "text/javascript")
    (".asc" . "text/plain")
    (".c" . "text/plain")
    (".cpp" . "text/plain")
    (".log" . "text/plain")
    (".conf" . "text/plain")
    (".text" . "text/plain")
    (".txt" . "text/plain")
    (".dtd" . "text/xml")
    (".xml" . "text/xml")
    (".mpeg" . "video/mpeg")
    (".mpg" . "video/mpeg")
    (".mov" . "video/quicktime")
    (".qt" . "video/quicktime")
    (".avi" . "video/x-msvideo")
    (".asf" . "video/x-ms-asf")
    (".asx" . "video/x-ms-asf")
    (".wmv" . "video/x-ms-wmv")
    (".bz2" . "application/x-bzip")
    (".tbz" . "application/x-bzip-compressed-tar")
    (".tar.bz2" . "application/x-bzip-compressed-tar")
    ("" . "text/plain")))

(defun ngit-instaweb--webroot ()
  "Find the installed Gitweb assets without executing Git."
  (or (seq-find (lambda (path) (file-regular-p (expand-file-name "gitweb.cgi" path)))
                (append
                 (mapcar (lambda (dir) (expand-file-name "../share/gitweb" (file-name-as-directory dir)))
                         (split-string (or (getenv "PATH") "") path-separator t))
                 '("/usr/local/share/gitweb" "/usr/share/gitweb")))
      "/usr/share/gitweb"))

(defun ngit-instaweb--quote (value)
  "Quote VALUE inside a double-quoted server configuration field."
  (replace-regexp-in-string "[\\\\\"]" "\\\\\\&" value))

(defun ngit-instaweb--write (path text)
  (ngit-write-file path (encode-coding-string text 'utf-8)))

(defun ngit-instaweb--perl (root directory)
  (ngit-instaweb--write
   (expand-file-name "gitweb_config.perl" directory)
   (format (concat "#!/usr/bin/perl\nour $projectroot = \"%s\";\n"
                   "our $git_temp = \"%s\";\nour $projects_list = $projectroot;\n\n"
                   "$feature{'remote_heads'}{'default'} = [1];\n")
           (ngit-instaweb--quote (directory-file-name root))
           (ngit-instaweb--quote (expand-file-name "tmp" directory)))))

(defun ngit-instaweb--lighttpd (file root directory pid port local)
  (ngit-instaweb--write
   file
   (concat
    (format (concat "server.document-root = \"%s\"\nserver.port = %s\n"
                    "server.modules = ( \"mod_setenv\", \"mod_cgi\" )\n"
                    "server.indexfiles = ( \"gitweb.cgi\" )\n"
                    "server.pid-file = \"%s\"\nserver.errorlog = \"%s\"\n\n"
                    "# to enable, add \"mod_access\", \"mod_accesslog\" to server.modules\n"
                    "# variable above and uncomment this\n#accesslog.filename = \"%s\"\n\n")
            (ngit-instaweb--quote root) port (ngit-instaweb--quote pid)
            (ngit-instaweb--quote (expand-file-name "lighttpd/error.log" directory))
            (ngit-instaweb--quote (expand-file-name "lighttpd/access.log" directory)))
    "setenv.add-environment = ( \"PATH\" => env.PATH, \"GITWEB_CONFIG\" => env.GITWEB_CONFIG )\n\n"
    "cgi.assign = ( \".cgi\" => \"\" )\n\n# mimetype mapping\nmimetype.assign             = (\n"
    (mapconcat (lambda (row) (format "  %-16s=>      \"%s\""
                                     (concat "\"" (car row) "\"") (cdr row)))
               ngit-instaweb--mimetypes ",\n")
    "\n )\n"
    (when local "server.bind = \"127.0.0.1\"\n"))))

(defun ngit-instaweb--apache (program file root directory gitdir pid port local module-path)
  (let ((base (format (concat "ServerName \"git-instaweb\"\nServerRoot \"%s\"\nDocumentRoot \"%s\"\n"
                              "ErrorLog \"%s\"\nCustomLog \"%s\" combined\nPidFile \"%s\"\n"
                              "Listen %s%s\nTypesConfig \"%s\"\nDirectoryIndex gitweb.cgi\n")
                      root root (expand-file-name "apache2/error.log" directory)
                      (expand-file-name "apache2/access.log" directory) pid
                      (if local "127.0.0.1:" "") port (expand-file-name "mime.types" gitdir))))
    (ngit-instaweb--write file base)
    (ngit-instaweb--write (expand-file-name "mime.types" gitdir) "text/css css\n")
    (require 'ngit-diff-helper)
    (let* ((modules (cdr (ngit-diff-helper--run nil program '("-l") nil t)))
           (builtin (or (string-search "mod_cgi.c" modules)
                        (string-search "mod_cgid.c"
                                       (cdr (ngit-diff-helper--run nil program '("-l") nil t)))))
           (cgi (expand-file-name "mod_cgi.so" module-path)))
      (unless (or builtin (file-regular-p cgi))
        (princ "You have no CGI support!\n")
        (ngit--die-with 2 ""))
      (ngit-instaweb--write
       file (concat base (unless builtin
                           (format "LoadModule cgi_module %s\n" cgi))
                    "Options ExecCGI\nAddHandler cgi-script .cgi\n"
                    "SetEnv GITWEB_CONFIG " (expand-file-name "gitweb_config.perl" directory) "\n"))
      nil)))


(defun ngit-instaweb--mongoose (file root directory gitdir port)
  (let ((exec-path (or (getenv "GIT_EXEC_PATH")
                       (let ((candidate (expand-file-name "../../libexec/git-core"
                                                          (file-name-as-directory root))))
                         (if (file-directory-p candidate) candidate "/usr/lib/git-core")))))
    (ngit-instaweb--write
     file
     (concat "# Mongoose web server configuration file.\n# Lines starting with '#' and empty lines are ignored.\n"
             "# For detailed description of every option, visit\n"
             "# https://code.google.com/p/mongoose/wiki/MongooseManual\n\n"
             (format "root\t\t%s\nports\t\t%s\nindex_files\tgitweb.cgi\n#ssl_cert\t%s\n"
                     root port (expand-file-name "ssl_cert.pem" directory))
             (format "error_log\t%s\naccess_log\t%s\n\n"
                     (expand-file-name "mongoose/error.log" directory)
                     (expand-file-name "mongoose/access.log" directory))
             (format "#cgi setup\ncgi_env\t\tPATH=%s,GIT_DIR=%s,GIT_EXEC_PATH=%s,GITWEB_CONFIG=%s\n"
                     (concat exec-path path-separator (getenv "PATH"))
                     (directory-file-name gitdir) exec-path
                     (expand-file-name "gitweb_config.perl" directory))
             "cgi_interp\t/usr/bin/perl\ncgi_ext\t\tcgi,pl\n\n# mimetype mapping\nmime_types\t"
             (mapconcat #'identity
			'(
                          ".gz=application/x-gzip"
                          ".tar.gz=application/x-tgz"
                          ".tgz=application/x-tgz"
                          ".tar=application/x-tar"
                          ".zip=application/zip"
                          ".gif=image/gif"
                          ".jpg=image/jpeg"
                          ".jpeg=image/jpeg"
                          ".png=image/png"
                          ".css=text/css"
                          ".html=text/html"
                          ".htm=text/html"
                          ".js=text/javascript"
                          ".c=text/plain"
                          ".cpp=text/plain"
                          ".log=text/plain"
                          ".conf=text/plain"
                          ".text=text/plain"
                          ".txt=text/plain"
                          ".dtd=text/xml"
                          ".bz2=application/x-bzip"
                          ".tbz=application/x-bzip-compressed-tar"
                          ".tar.bz2=application/x-bzip-compressed-tar") ",")
             "\n"))))


(defun ngit-instaweb--script (kind file root)
  "Prepare the assets and launcher for KIND underneath FILE's directory."
  (let ((directory (expand-file-name kind (file-name-directory file))))
    (pcase kind
      ("python"
       (let ((cgi (expand-file-name "cgi-bin" directory)))
         (make-directory cgi t)
         (dolist (link (list (cons (expand-file-name "gitweb.cgi" root)
                                  (expand-file-name "gitweb.cgi" cgi))
                             (cons (expand-file-name "static" root)
                                  (expand-file-name "static" directory))))
           (unless (or (file-exists-p (cdr link)) (file-symlink-p (cdr link)))
             (make-symbolic-link (car link) (cdr link))))))
      ("webrick"
       (let ((wrapper (expand-file-name "wrapper.sh" directory)))
         (unless (file-exists-p wrapper)
           (ngit-instaweb--write wrapper "#!/bin/sh\nexec \"$GITWEBDIR/gitweb.cgi\" \"$@\"\n")
           (set-file-modes wrapper (ngit-native-creation-mode #o777))))))
    (unless (file-exists-p file)
      (ngit-instaweb--write
       file
       (pcase kind
         ("python"
          (concat "import http.server\nimport os\n"
                  "os.chdir(os.path.join(os.path.dirname(os.path.abspath(__file__)), 'python'))\n"
                  "class GitWeb(http.server.CGIHTTPRequestHandler):\n"
                  "    def do_GET(self):\n"
                  "        if self.path == '/':\n"
                  "            self.send_response(303)\n"
                  "            self.send_header('Location', '/cgi-bin/gitweb.cgi')\n"
                  "            self.end_headers()\n"
                  "            return\n"
                  "        super().do_GET()\n"
                  "    def is_cgi(self):\n"
                  "        if self.path == '/' or self.path.startswith('/?'):\n"
                  "            self.path = '/cgi-bin/gitweb.cgi' + self.path[1:]\n"
                  "        return super().is_cgi()\n"
                  "server = http.server.ThreadingHTTPServer((os.environ['NGIT_INSTAWEB_BIND'],\n"
                  "    int(os.environ['NGIT_INSTAWEB_PORT'])), GitWeb)\n"
                  "server.serve_forever()\n"))
         ("webrick"
          (concat "require 'webrick'\nrequire 'webrick/httpservlet/cgihandler'\n"
                  "server = WEBrick::HTTPServer.new(:BindAddress => ENV.fetch('NGIT_INSTAWEB_BIND'),\n"
                  "  :Port => Integer(ENV.fetch('NGIT_INSTAWEB_PORT')), :DocumentRoot => ENV.fetch('GITWEBDIR'))\n"
                  "server.mount('/gitweb.cgi', WEBrick::HTTPServlet::CGIHandler, File.join(__dir__, 'webrick', 'wrapper.sh'))\n"
                  "File.write(ENV.fetch('NGIT_INSTAWEB_PID'), Process.pid.to_s + \"\\n\")\n"
                  "trap('TERM') { server.shutdown }\nserver.start\n"))
         ("plackup"
          (concat "#!/usr/bin/perl\n\nuse strict;\nuse warnings;\n\n"
                  "# Serve the CGI application and static Gitweb assets.\n"
                  "# Read the address, port and paths from the launch environment.\n\n"
                  "use Plack::MIME;\nuse Plack::Runner;\n"
                  "use Plack::App::CGIBin;\nuse Plack::App::File;\nuse Plack::Builder;\n"
                  "my $root = $ENV{GITWEBDIR};\n"
                  "my $cgi = Plack::App::CGIBin->new(root => $root)->to_app;\n"
                  "my $static = Plack::App::File->new(root => \"$root/static\")->to_app;\n"
                  "my $dispatch = sub { my $env = shift;\n"
                  "    $env->{PATH_INFO} = '/gitweb.cgi' if ($env->{PATH_INFO} // '/') eq '/';\n"
                  "    return $cgi->($env); };\n"
                  "my $app = builder { mount '/static' => $static; mount '/' => $dispatch; };\n"
                  "my $runner = Plack::Runner->new;\n"
                  "shift @ARGV;\n"
                  "$runner->parse_options('--host', $ENV{NGIT_INSTAWEB_BIND}, '--port', $ENV{NGIT_INSTAWEB_PORT}, @ARGV);\n"
                  "$runner->run($app);\n"))))
      (set-file-modes file (if (equal kind "webrick")
                               (ngit-native-creation-mode #o777)
                             (logior #o111 (ngit-native-creation-mode #o666)))))))

(defun ngit-instaweb--stop (pidfile)
  "Stop the process recorded in PIDFILE, if there is one."
  (when (file-regular-p pidfile)
    (let ((pid (string-trim (ngit--read-file pidfile))))
      (when (and (string-match-p "\\`[0-9]+\\'" pid) (> (string-to-number pid) 1))
        (syscall-direct 62 (string-to-number pid) 15 0 0 0 0))
      (delete-file pidfile))))

(defun ngit-instaweb--wait (command port)
  "Wait for COMMAND's server to accept a loopback connection on PORT."
  (require 'ngit-transport-http)
  (require 'ngit-http-wire)
  (let* ((owner (nl-ffi-memory-allocate 64))
         (ngit-http-wire--scratch (nl-ffi-memory-address owner))
         (ngit-http-wire--start (ngit-http-wire--clock))
         (end (+ ngit-http-wire--start 10000))
         (socket nil)
         (connect (lambda ()
                    (condition-case nil
                        (ngit-http-wire--tcp "127.0.0.1" port
                                             (+ (ngit-http-wire--clock) 200) nil)
                      (error nil)))))
    (unwind-protect
        (progn
          (setq socket (funcall connect))
          (unless socket
            (princ (format "Waiting for '%s' to start " command))
            (while (and (not socket) (< (ngit-http-wire--clock) end))
              (princ ".")
              (if (fboundp 'sleep-for) (sleep-for 0.1)
                (call-process "sleep" nil nil nil "0.1"))
              (setq socket (funcall connect)))
            (if socket
                (princ " (done)\n")
              (princ "\n")
              (ngit--die-with 1 "Could not connect to the web server"))))
      (when socket (syscall-direct 3 socket 0 0 0 0 0))
      (nl-ffi-memory-release owner))))

(defun ngit-instaweb--browser (repo name port)
  "Open the local server URL with browser NAME when configured."
  (let* ((url (format "http://127.0.0.1:%s" port))
         (browser (or name (ngit-config-get repo "web.browser") (getenv "BROWSER")))
         (command (and browser (ngit-config-get repo (concat "browser." browser ".cmd"))))
         (program (and browser (or (ngit-config-get repo (concat "browser." browser ".path")) browser))))
    (if (or command program)
        (progn
          (require 'ngit-diff-helper)
          (let ((result (ngit-diff-helper--run
                         repo (or command program)
                         (if (and (not command) (equal browser "firefox"))
                             (list "-new-tab" url)
                           (list url))
                         nil (not command))))
            (unless (equal (cdr result) "") (ngit--emit (cdr result)))
            (or (car result) 1)))
      (ngit--emit url "\n")
      0)))

(defun ngit-cmd-instaweb (repo args)
  "Configure and control Gitweb's server for REPO."
  (let ((action 'browse)
        (httpd (or (ngit-config-get repo "instaweb.httpd") "lighttpd -f"))
        (port (or (ngit-config-get repo "instaweb.port") "1234"))
        (local (ngit-config-bool repo "instaweb.local" nil))
        (browser (ngit-config-get repo "instaweb.browser"))
        (modules (or (ngit-config-get repo "instaweb.modulepath") "/usr/lib/apache2/modules")))
    (while args
      (when (and (> (length (car args)) 2) (string-match-p "\\`-[lhpdbm]" (car args)))
        (require 'ngit-cli-options)
        (setq args (ngit-cli-options--short-options args nil "lh" "pdbm" nil t)))
      (let* ((arg (pop args))
             (at (string-search "=" arg))
             (key (ngit-instaweb--option (if at (substring arg 0 at) arg)))
             (value (and at (substring arg (1+ at)))))
        (when (member key '("--httpd" "-d" "--port" "-p" "--browser" "-b" "--module-path" "-m"))
          (setq value (or value (pop args)))
          (unless value
            (ngit--die-with 129 "error: option `%s' requires a value"
                            (string-remove-prefix "--" key))))
        (pcase key
          ((or "-h" "--help") (princ ngit-instaweb--usage) (ngit--die-with 129 ""))
          ((or "-l" "--local") (setq local t))
          ("--no-local" (setq local nil))
          ((or "--httpd" "-d") (setq httpd value))
          ("--no-httpd" (setq httpd "lighttpd -f"))
          ((or "--port" "-p") (setq port value))
          ("--no-port" (setq port "1234"))
          ((or "--browser" "-b") (setq browser value))
          ("--no-browser" (setq browser nil))
          ((or "--module-path" "-m") (setq modules value))
          ("--no-module-path" (setq modules "/usr/lib/apache2/modules"))
          ((or "start" "--start") (setq action 'start))
          ((or "stop" "--stop") (setq action 'stop))
          ((or "restart" "--restart") (setq action 'restart))
          ("--no-start" (when (eq action 'start) (setq action 'browse)))
          ("--no-stop" (when (eq action 'stop) (setq action 'browse)))
          ("--no-restart" (when (eq action 'restart) (setq action 'browse)))
          ("--" nil)
          (_
           (ngit-native-write-stderr
            (format "error: unknown option `%s'\n" (string-remove-prefix "--" arg)))
           (ngit-native-write-stderr ngit-instaweb--usage)
           (ngit--die-with 129 "")))))
    (unless (and port (string-match-p "\\`[0-9]+\\'" port) (<= 1 (string-to-number port) 65535))
      (ngit--die-with 1 "Invalid port: %s" port))
    (let* ((gitdir (ngit-repo-gitdir repo))
           (directory (expand-file-name "gitweb" gitdir))
           (pidfile (expand-file-name "pid" gitdir))
           (argv (ngit-cli--split-command-line httpd "instaweb.httpd"))
           (program (car argv))
           (kind (file-name-nondirectory program))
           (root (ngit-instaweb--webroot))
           (file (expand-file-name (concat kind ".conf") directory))
           (env (copy-sequence process-environment)))
      (make-directory (expand-file-name "tmp" directory) t)
      (when (file-exists-p pidfile)
        (when (memq action '(browse start))
          (ngit--emit "Instance already running. Restarting...\n"))
        (ngit-instaweb--stop pidfile))
      (if (eq action 'stop) 0
        (unless (or (equal kind "webrick")
                    (condition-case nil (ngit-transport--executable program) (error nil)))
          (ngit--die-with 1 "%s not found. Install %s or use --httpd to specify another httpd daemon."
                          program program))
        (make-directory (expand-file-name kind directory) t)
        (unless (member kind '("lighttpd" "httpd" "apache2" "mongoose" "python" "webrick" "plackup"))
          (princ (format "Unknown httpd specified: %s\n" kind))
          (ngit--die-with 1 ""))
        (setq argv
              (pcase kind
                ("lighttpd"
                 (unless (file-exists-p file)
                   (ngit-instaweb--lighttpd file root directory pidfile port local))
                 (append argv (unless (member "-f" argv) '("-f")) (list file)))
                ((or "apache2" "httpd")
                 (unless (file-exists-p file)
                   (ngit-instaweb--apache program file root directory gitdir pidfile port local modules))
                 (append argv (unless (member "-f" argv) '("-f")) (list file)))
                ("mongoose"
                 (unless (file-exists-p file)
                   (ngit-instaweb--mongoose file root directory gitdir port))
                 (append argv (list file)))
                (_
                 (let ((script (expand-file-name (pcase kind ("python" "gitweb.py")
                                                        ("webrick" "webrick.rb") (_ "gitweb.psgi"))
                                                 directory)))
                   (ngit-instaweb--script kind script root)
                   (pcase kind
                     ("webrick" (list "ruby" script file))
                     ("python" (append argv (list script file)))
                     (_ (append (list script file) (cdr argv))))))))
        (unless (file-exists-p (expand-file-name "gitweb_config.perl" directory))
          (ngit-instaweb--perl (or (ngit-repo-toplevel repo) gitdir) directory))
        (let ((process-environment env))
          (setenv "GIT_DIR" gitdir)
          (setenv "GITWEBDIR" root)
          (setenv "NGIT_INSTAWEB_BIND" (if local "127.0.0.1" "0.0.0.0"))
          (setenv "NGIT_INSTAWEB_PORT" port)
          (setenv "NGIT_INSTAWEB_PID" pidfile)
          (setenv "GITWEB_CONFIG" (expand-file-name "gitweb_config.perl" directory))
          (setcar argv (ngit-transport--executable (car argv)))
          (let ((conn (ngit-transport--spawn argv process-environment
                                             (or (ngit-repo-toplevel repo) gitdir) 'inherit t)))
            (unless conn (ngit--die-with 1 "Could not start %s" program))
            (if (member kind '("python" "webrick" "plackup" "mongoose"))
                (unless (or (equal kind "webrick") (file-exists-p pidfile))
                  (ngit-instaweb--write pidfile (format "%d\n" (aref conn 1))))
              (let ((status (ngit-transport-close conn)))
                (when (and status (/= status 0)) (ngit--die-with status ""))))))
        (if (eq action 'browse)
            (progn
              (ngit-instaweb--wait (if (and (equal kind "lighttpd") (equal httpd "lighttpd"))
                                       "lighttpd -f" httpd)
                                   port)
              (ngit-instaweb--browser repo browser port))
          0)))))

(provide 'ngit-instaweb)
