
#++
(ql:quickload '("hunchentoot" "easy-routes" "find-port"))

(uiop:define-package unpolytest
    (:use cl))

(in-package :unpolytest)

(defvar *server* nil)


(easy-routes:defroute route/root ("/" :method :get) ()
  (str:from-file #p"unpoly.html"))

(easy-routes:defroute route/single-page ("/page" :method :get) ()
    (format nil "<main> juste one page </main>" ))

;; This isn't working with Unpoly O_o
(easy-routes:defroute route/pages ("/pages/:page" :method :get) ()
    (format nil "<main> page: ~a with unpoly? </main>" page))

(easy-routes:defroute route/users/new ("/users/new" :method :get) ()
  (format nil "<main> a new user

<h3> Hello it's working! </3>

lorem ipsum

<input>  </input>

</main>"))


(defun start-app (&key (port (find-port:find-port)))
  (setf *server* (make-instance 'easy-routes:easy-routes-acceptor :port port))
  (hunchentoot:start *server*))

#++
(start-app)
