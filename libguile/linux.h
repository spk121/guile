#ifndef SCM_LINUX_H
#define SCM_LINUX_H

SCM_INTERNAL void scm_init_linux (void);

SCM_API SCM scm_clone (SCM flags);
SCM_API SCM scm_unshare (SCM flags);

#endif  /* SCM_LINUX_H */
