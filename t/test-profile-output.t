# Test that --outfile and --output-path, and file extensions and a style
# sheet name containing a directory separator, are ignored with a warning
# in a configuration file: a .perltidyrc found in the current directory,
# which may come with code from someone else, must not decide where
# perltidy writes.  They still work on the command line.
use strict;
use warnings;
use Cwd        ();
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

plan tests => 20;

my $dir = tempdir( CLEANUP => 1 );

open( my $fh, '>', "$dir/a.pl" ) or die "cannot write '$dir/a.pl': $!\n";
print {$fh} "my \$x=1;\n";
close($fh) or die "cannot close '$dir/a.pl': $!\n";

sub run_perltidy {
    my ( $perltidyrc, @args ) = @_;
    my $stderr_string = q{};
    my $err           = Perl::Tidy::perltidy(
        argv       => [ @args, "$dir/a.pl" ],
        perltidyrc => \$perltidyrc,
        stderr     => \$stderr_string,
    );
    return ( $err, $stderr_string );
}

# --outfile in a config file
my ( $err, $stderr ) = run_perltidy("-o=$dir/elsewhere.pl\n");
like(
    $stderr,
    qr/ignoring --outfile in config file/,
    '--outfile in a config file: warning'
);
ok( !-e "$dir/elsewhere.pl", '--outfile in a config file: ignored' );
ok( -f "$dir/a.pl.tdy",      '--outfile in a config file: default output' );
unlink("$dir/a.pl.tdy");

# --output-path in a config file
mkdir("$dir/out") or die "cannot create '$dir/out': $!\n";
( $err, $stderr ) = run_perltidy("--output-path=$dir/out\n");
like(
    $stderr,
    qr/ignoring --output-path in config file/,
    '--output-path in a config file: warning'
);
ok( !-e "$dir/out/a.pl.tdy", '--output-path in a config file: ignored' );
ok( -f "$dir/a.pl.tdy",      '--output-path in a config file: default output' );
unlink("$dir/a.pl.tdy");

# --output-file-extension with a directory separator in a config file
mkdir("$dir/a.pl_") or die "cannot create '$dir/a.pl_': $!\n";
( $err, $stderr ) = run_perltidy("-oext=_/../c.out\n");
like(
    $stderr,
    qr/ignoring --output-file-extension with a directory separator/,
    '--output-file-extension with a separator in a config file: warning'
);
ok( !-e "$dir/c.out",
    '--output-file-extension with a separator in a config file: ignored' );
ok( -f "$dir/a.pl.tdy",
    '--output-file-extension with a separator in a config file: default' );
unlink("$dir/a.pl.tdy");

# Other extensions still work in a config file
( $err, $stderr ) = run_perltidy("-oext=new\n");
ok(
    -f "$dir/a.pl.new" && $stderr eq q{},
    '--output-file-extension in a config file'
);

# All of them still work on the command line
( $err, $stderr ) = run_perltidy( q{}, "-o=$dir/b.out" );
ok( -f "$dir/b.out", '--outfile on the command line' );
( $err, $stderr ) = run_perltidy( q{}, "-opath=$dir/out" );
ok( -f "$dir/out/a.pl.tdy", '--output-path on the command line' );
( $err, $stderr ) = run_perltidy( q{}, '-oext=_/../d.out' );
ok( -f "$dir/d.out",
    '--output-file-extension with a separator on the command line' );

# A '/' in --backup-file-extension, which asks to delete the backup, is
# still accepted in a config file
( $err, $stderr ) = run_perltidy( "-bext=old/\n", '-b' );
is( $stderr, q{}, '--backup-file-extension with a / in a config file' );
ok( !-e "$dir/a.pl.old", '--backup-file-extension: backup deleted' );
open( $fh, '<', "$dir/a.pl" ) or die "cannot read '$dir/a.pl': $!\n";
my $text = do { local $/ = undef; <$fh> };
close($fh);
is( $text, "my \$x = 1;\n", '--backup-file-extension: file modified' );

# --html-linked-style-sheet with a directory separator in a config file:
# the style sheet would otherwise be created anywhere
( $err, $stderr ) = run_perltidy( "-css=$dir/style.css\n", '-html' );
like(
    $stderr,
    qr/ignoring --html-linked-style-sheet with a directory separator/,
    '--html-linked-style-sheet with a separator in a config file: warning'
);
ok( !-e "$dir/style.css",
    '--html-linked-style-sheet with a separator in a config file: ignored' );
unlink("$dir/a.pl.html");

# A plain file name still works in a config file: the style sheet is
# written in the current directory
my $cwd = Cwd::getcwd();
chdir($dir) or die "cannot change to '$dir': $!\n";
( $err, $stderr ) = run_perltidy( "-css=plain.css\n", '-html' );
chdir($cwd) or die "cannot change to '$cwd': $!\n";
ok(
    -f "$dir/plain.css" && $stderr eq q{},
    '--html-linked-style-sheet in a config file'
);
unlink("$dir/a.pl.html");

# And a directory separator still works on the command line
( $err, $stderr ) = run_perltidy( q{}, '-html', "-css=$dir/style.css" );
ok( -f "$dir/style.css",
    '--html-linked-style-sheet with a separator on the command line' );
