;;; pi-conf.el --- Configure Pi IDE integration -*- lexical-binding: t; -*-

;; pi-ide loads on the first of these commands.
(autoload 'pi-ide "pi-ide" nil t)
(autoload 'pi-ide-send-region "pi-ide" nil t)

(define-key k/tools-map (kbd "p") #'pi-ide)
(define-key k/tools-map (kbd "P") #'pi-ide-send-region)

(provide 'pi-conf)
;;; pi-conf.el ends here
