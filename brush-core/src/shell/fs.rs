//! Filesystem interaction in the shell.

use std::path::{Component, Path, PathBuf};

use normalize_path::NormalizePath as _;

use crate::{
    ExecutionParameters, ShellFd,
    env::{EnvironmentLookup, EnvironmentScope},
    error, openfiles,
    pathcache::CachedOrigin,
    pathsearch,
    sys::users,
    variables,
};

impl<SE: crate::extensions::ShellExtensions> crate::Shell<SE> {
    /// Sets the shell's current working directory to the given path.
    ///
    /// # Arguments
    ///
    /// * `target_dir` - The path to set as the working directory.
    pub fn set_working_dir(&mut self, target_dir: impl AsRef<Path>) -> Result<(), error::Error> {
        let abs_path = self.logical_dir(target_dir.as_ref());

        match std::fs::metadata(&abs_path) {
            Ok(m) => {
                if !m.is_dir() {
                    return Err(error::ErrorKind::NotADirectory(abs_path).into());
                }
            }
            Err(e) => {
                return Err(e.into());
            }
        }

        // Normalize the path (but don't canonicalize it).
        let cleaned_path = abs_path.normalize();

        let pwd = cleaned_path.to_string_lossy().to_string();

        self.env.update_or_add(
            "PWD",
            variables::ShellValueLiteral::Scalar(pwd),
            |_| Ok(()),
            EnvironmentLookup::Anywhere,
            EnvironmentScope::Global,
        )?;
        let oldpwd = std::mem::replace(self.working_dir_mut(), cleaned_path);

        self.env.update_or_add(
            "OLDPWD",
            variables::ShellValueLiteral::Scalar(oldpwd.to_string_lossy().to_string()),
            |_| Ok(()),
            EnvironmentLookup::Anywhere,
            EnvironmentScope::Global,
        )?;

        Ok(())
    }

    /// Resolves `target` as `cd -L` does: each `..` drops the component before it, which must
    /// name a directory. When that fails, `target` resolves physically, and a deleted working
    /// directory still has its parent.
    fn logical_dir(&self, target: &Path) -> PathBuf {
        let abs_path = self.absolute_path(target);
        if let Some(lexical) = lexical_dir(&abs_path) {
            return lexical;
        }
        let cwd = self.working_dir();
        let cwd = std::fs::read_link(cwd).map_or_else(
            |_| cwd.to_path_buf(),
            |link| cwd.parent().unwrap_or(cwd).join(link),
        );
        let after_parent = target
            .strip_prefix(".")
            .unwrap_or(target)
            .strip_prefix("..");
        let physical = match (cwd.parent(), after_parent) {
            (Some(parent), Ok(rest)) if !cwd.exists() => parent.join(rest),
            _ => abs_path,
        };
        if physical.is_dir()
            && let Ok(canonical) = physical.canonicalize()
        {
            return canonical;
        }
        physical
    }

    /// Tilde-shortens the given string, replacing the user's home directory with a tilde.
    ///
    /// # Arguments
    ///
    /// * `s` - The string to shorten.
    pub fn tilde_shorten(&self, s: String) -> String {
        if let Some(home_dir) = self.home_dir()
            && let Some(stripped) = s.strip_prefix(home_dir.to_string_lossy().as_ref())
            // Home must match whole path components: /home/user is not a prefix of /home/users.
            && (stripped.is_empty() || stripped.starts_with(std::path::is_separator))
        {
            return format!("~{stripped}");
        }
        s
    }

    /// Returns the shell's current home directory, if available.
    pub(crate) fn home_dir(&self) -> Option<PathBuf> {
        if let Some(home) = self.env.get_str("HOME", self) {
            Some(PathBuf::from(home.to_string()))
        } else {
            // HOME isn't set, so let's sort it out ourselves.
            users::get_current_user_home_dir()
        }
    }

    /// Returns the directories of the shell's current PATH in search order. An empty entry
    /// names the working directory, as `.`. A relative entry is searched in the shell's
    /// working directory.
    fn command_search_dirs(&self) -> CommandSearchDirs {
        let path_var = self.env.get_str("PATH", self).unwrap_or_default();
        let reported: Vec<PathBuf> = crate::sys::fs::split_paths(path_var.as_ref())
            .map(|dir| {
                if dir.as_os_str().is_empty() {
                    PathBuf::from(".")
                } else {
                    dir
                }
            })
            .collect();
        let searched = reported.iter().map(|dir| self.absolute_path(dir)).collect();
        CommandSearchDirs { reported, searched }
    }

    /// Finds executables with the given name in the shell's current PATH, yielding each match
    /// in search order.
    ///
    /// # Arguments
    ///
    /// * `filename` - The name of the executable to look for.
    pub fn find_executables_in_path<'a>(
        &'a self,
        filename: &'a str,
    ) -> impl Iterator<Item = PathBuf> + 'a {
        let dirs = self.command_search_dirs();
        dirs.reported
            .into_iter()
            .zip(dirs.searched)
            .flat_map(move |(reported, searched)| {
                pathsearch::search_for_executable(std::iter::once(searched), filename)
                    .filter_map(move |found| Some(reported.join(found.file_name()?)))
            })
    }

    /// Finds executables in the shell's current default PATH, with filenames matching the
    /// given prefix.
    ///
    /// # Arguments
    ///
    /// * `filename_prefix` - The prefix to match against executable filenames.
    pub fn find_executables_in_path_with_prefix(
        &self,
        filename_prefix: &str,
        case_insensitive: bool,
    ) -> impl Iterator<Item = PathBuf> {
        let path_var = self.env.get_str("PATH", self).unwrap_or_default();
        let paths = crate::sys::fs::split_paths(path_var.as_ref());

        pathsearch::search_for_executable_with_prefix(paths, filename_prefix, case_insensitive)
    }

    /// Determines whether the given filename is the name of an executable in one of the
    /// directories in the shell's current PATH. If found, returns the path.
    ///
    /// # Arguments
    ///
    /// * `candidate_name` - The name of the file to look for.
    pub fn find_first_executable_in_path<S: AsRef<str>>(
        &self,
        candidate_name: S,
    ) -> Option<PathBuf> {
        self.find_executables_in_path(candidate_name.as_ref())
            .next()
    }

    /// Uses the shell's hash-based path cache to check whether the given filename is the name
    /// of an executable in one of the directories in the shell's current PATH. If found,
    /// ensures the path is in the cache and returns it.
    ///
    /// # Arguments
    ///
    /// * `candidate_name` - The name of the file to look for.
    pub fn find_first_executable_in_path_using_cache<S: AsRef<str>>(
        &mut self,
        candidate_name: S,
    ) -> Option<PathBuf>
    where
        String: From<S>,
    {
        if let Some(cached_path) = self.program_location_cache.get(&candidate_name) {
            Some(cached_path)
        } else if let Some(found_path) = self.find_first_executable_in_path(&candidate_name) {
            let origin = self.search_origin(&found_path);
            self.program_location_cache
                .set_with_origin(candidate_name, found_path.clone(), origin);
            Some(found_path)
        } else {
            None
        }
    }

    /// Responds to an assignment to the variable `name`, or to its unset: a change of `PATH`
    /// empties the table of hashed programs, as each program may now be found elsewhere, and
    /// a change of `GLOBIGNORE` sets `dotglob` at the next check, also for the same value.
    ///
    /// # Arguments
    ///
    /// * `name` - The name of the variable.
    pub fn note_variable_assignment(&mut self, name: &str) {
        if name == "PATH" {
            self.program_location_cache.reset();
        }
        if name == "GLOBIGNORE" {
            self.globignore_seen = Some("\0".to_owned());
        }
    }

    /// Resolves a command name by searching the shell's current PATH.
    ///
    /// Unlike [`Self::find_first_executable_in_path`], a non-executable entry in the PATH
    /// resolves as the command; the shell reports it as the command and then fails to run it.
    /// See [`pathsearch::resolve_command`].
    ///
    /// # Arguments
    ///
    /// * `candidate_name` - The name of the command to resolve.
    pub fn resolve_command_in_path<S: AsRef<str>>(&self, candidate_name: S) -> Option<PathBuf> {
        let dirs = self.command_search_dirs();
        pathsearch::resolve_command(&dirs.searched, candidate_name.as_ref())
            .map(|found| dirs.report(found))
    }

    /// Like [`Self::resolve_command_in_path`], but consults the shell's hash-based path cache
    /// first and caches whatever a search turns up.
    ///
    /// # Arguments
    ///
    /// * `candidate_name` - The name of the command to resolve.
    pub fn resolve_command_in_path_using_cache<S: AsRef<str>>(
        &mut self,
        candidate_name: S,
    ) -> Option<PathBuf>
    where
        String: From<S>,
    {
        let name = String::from(candidate_name);
        if let Some(cached_path) = self.hashed_program(&name) {
            self.program_location_cache.hit(&name);
            return Some(cached_path);
        }

        let found_path = self.resolve_command_in_path(&name)?;
        if let Some((crate::env::EnvironmentScope::Command, _)) = self.env().get("PATH") {
            return Some(found_path);
        }
        let origin = self.search_origin(&found_path);
        self.program_location_cache
            .set_with_origin(name.as_str(), found_path, origin);
        self.program_location_cache.hit(name)
    }

    /// Returns how a search of PATH came to `found`: past the working directory when a
    /// relative entry that names the working directory is the entry of `found` or comes
    /// before it.
    fn search_origin(&self, found: &Path) -> CachedOrigin {
        let Ok(working_dir) = self.working_dir.canonicalize() else {
            return CachedOrigin::Searched;
        };
        let dirs = self.command_search_dirs();
        for (reported, searched) in dirs.reported.iter().zip(&dirs.searched) {
            if reported.is_relative() && searched.canonicalize().is_ok_and(|dir| dir == working_dir)
            {
                return CachedOrigin::SearchedPastWorkingDir;
            }
            if found.parent() == Some(reported.as_path()) {
                break;
            }
        }
        CachedOrigin::Searched
    }

    /// Returns the path that the hash table gives for the command `name`, as the shell runs
    /// it. A path that a search found through a relative PATH entry is given from the working
    /// directory, such as `./bin/prog`, and is left out once no file has it there.
    ///
    /// # Arguments
    ///
    /// * `name` - The name of the command.
    pub fn hashed_program(&self, name: &str) -> Option<PathBuf> {
        let entry = self.program_location_cache.entry(name)?;
        let path = entry.path();
        if entry.origin() == CachedOrigin::SearchedPastWorkingDir
            && pathsearch::search_for_executable(std::iter::once(self.working_dir()), name)
                .next()
                .is_some()
        {
            return Some(Path::new(".").join(name));
        }
        if entry.origin() == CachedOrigin::Given || path.is_absolute() {
            return Some(path.to_owned());
        }
        if !self.absolute_path(path).is_file() {
            return None;
        }
        match path.components().next() {
            Some(std::path::Component::CurDir) => Some(path.to_owned()),
            _ => Some(Path::new(".").join(path)),
        }
    }

    /// Resolves the name of an external command to the program to run, as running
    /// the command would: a name with a path separator is a path, relative to the
    /// working directory; any other is looked up in `PATH`, as
    /// [`Self::resolve_command_in_path_using_cache`] does.
    ///
    /// # Arguments
    ///
    /// * `name` - The name of the command.
    pub fn resolve_external_command(&mut self, name: &str) -> Option<PathBuf> {
        if crate::sys::fs::contains_path_separator(name) {
            Some(crate::sys::fs::resolve_executable_path(
                PathBuf::from(name),
                self.working_dir(),
            ))
        } else {
            self.resolve_command_in_path_using_cache(name)
        }
    }

    /// Gets the absolute form of the given path.
    ///
    /// # Arguments
    ///
    /// * `path` - The path to get the absolute form of.
    pub fn absolute_path(&self, path: impl AsRef<Path>) -> PathBuf {
        let path = path.as_ref();
        if path.as_os_str().is_empty() || path.is_absolute() {
            path.to_owned()
        } else {
            self.working_dir().join(path)
        }
    }

    /// Opens the given file, using the context of this shell and the provided execution parameters.
    ///
    /// # Arguments
    ///
    /// * `options` - The options to use opening the file.
    /// * `path` - The path to the file to open; may be relative to the shell's working directory.
    /// * `params` - Execution parameters.
    pub(crate) fn open_file(
        &self,
        options: &std::fs::OpenOptions,
        path: impl AsRef<Path>,
        params: &ExecutionParameters,
    ) -> Result<openfiles::OpenFile, std::io::Error> {
        // Give platform-specific code a chance to handle special files
        // (e.g. /dev/null on Windows, which needs to open NUL instead).
        // This is checked before absolute_path so that paths like /dev/null
        // are intercepted on platforms where they aren't valid native paths.
        if let Some(result) = crate::sys::fs::try_open_special_open_file(path.as_ref()) {
            return result;
        }

        let path_to_open = self.absolute_path(path.as_ref());

        // See if this is a reference to a file descriptor. These paths should
        // reflect the shell's current execution fds, which can differ from the
        // host process fds after redirections like here-docs.
        if let Some(fd_num) = shell_fd_path_to_fd(&path_to_open)
            && let Some(open_file) = params.try_fd(self, fd_num)
        {
            return Ok(open_file);
        }

        Ok(crate::sys::resource::with_more_open_files(|| options.open(&path_to_open))?.into())
    }

    /// Replaces the shell's currently configured open files with the given set.
    /// Typically only used by exec-like builtins.
    ///
    /// # Arguments
    ///
    /// * `open_files` - The new set of open files to use.
    pub fn replace_open_files(
        &mut self,
        open_fds: impl Iterator<Item = (ShellFd, openfiles::OpenFile)>,
    ) {
        self.open_files = openfiles::OpenFiles::from(open_fds);
    }

    pub(crate) const fn persistent_open_files(&self) -> &openfiles::OpenFiles {
        &self.open_files
    }
}

fn shell_fd_path_to_fd(path: &Path) -> Option<ShellFd> {
    match path.to_str()? {
        "/dev/stdin" => return Some(openfiles::OpenFiles::STDIN_FD),
        "/dev/stdout" => return Some(openfiles::OpenFiles::STDOUT_FD),
        "/dev/stderr" => return Some(openfiles::OpenFiles::STDERR_FD),
        _ => {}
    }

    if let Some(parent) = path.parent()
        && parent == Path::new("/dev/fd")
        && let Some(filename) = path.file_name()
    {
        filename.to_string_lossy().parse::<ShellFd>().ok()
    } else {
        None
    }
}

/// Drops each `..` of `path` with the component before it, which must name a directory.
/// Returns the result if it names a directory.
fn lexical_dir(path: &Path) -> Option<PathBuf> {
    let mut lexical = PathBuf::new();
    for component in path.components() {
        if component != Component::ParentDir {
            lexical.push(component);
        } else if lexical.is_dir() {
            lexical.pop();
        } else {
            return None;
        }
    }
    lexical.is_dir().then_some(lexical)
}

/// The directories of PATH as the shell searches them, and as it reports what it finds in
/// them: a command found through a relative entry keeps the relative form of the entry.
struct CommandSearchDirs {
    reported: Vec<PathBuf>,
    searched: Vec<PathBuf>,
}

impl CommandSearchDirs {
    /// Gives a path found in one of the directories the form of its PATH entry.
    fn report(&self, found: PathBuf) -> PathBuf {
        let (Some(parent), Some(name)) = (found.parent(), found.file_name()) else {
            return found;
        };
        self.searched
            .iter()
            .zip(&self.reported)
            .find(|(searched, _)| searched.as_path() == parent)
            .map_or_else(|| found.clone(), |(_, reported)| reported.join(name))
    }
}
