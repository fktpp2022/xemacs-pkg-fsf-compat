# fsf-compat - FSF Emacs compatibility files.
cmake_minimum_required(VERSION 3.16)

if(NOT DEFINED XEMACS_PKG_INSTALL_PREFIX)
  project(xemacs-pkg-fsf-compat VERSION 1.24 LANGUAGES NONE)
  list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/../../cmake")
  find_package(XEmacs REQUIRED)
  include(XEmacsPackage)
  set(XEMACS_PKG_INSTALL_PREFIX "share/xemacs/xemacs-packages")
  set(XEMACS_PKG_SOURCE_DIR_fsf-compat "${CMAKE_CURRENT_SOURCE_DIR}" CACHE INTERNAL "")
endif()

xemacs_add_package(
  NAME fsf-compat
  VERSION 1.24
  PKG_TYPE single-file
  CATEGORY standard
  REQUIRES xemacs-base
  MAINTAINER "XEmacs Development Team <xemacs-beta@xemacs.org>"

  ELCS
    button.elc cl-lib.elc goto-addr.elc nadvice.elc overlay.elc
    thingatpt.elc timer.elc subr-fsf.elc x-popup-menu.elc

  EXTRA_SOURCES README
)
