# Test that '-' on the command line reads from standard input, even when no
# file named '-' exists.
use strict;
use warnings;
use Cwd qw( getcwd );
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

plan tests => 2;

# Run in an empty directory, so that there is no file named '-'
my $cwd = getcwd();
my $dir = tempdir( CLEANUP => 1 );
chdir($dir) or die "cannot chdir to '$dir': $!\n";

# Replace STDIN with an in-memory file
my $stdin_text = "my \$from_stdin=2;\n";
open( my $saved_stdin, '<&', \*STDIN ) or die "cannot dup STDIN: $!\n";
close(STDIN);
open( STDIN, '<', \$stdin_text ) or die "cannot reopen STDIN: $!\n";

my $output;
my $stderr_string;
my $err = Perl::Tidy::perltidy(
    argv        => [ '-npro', '-se', '-' ],
    destination => \$output,
    stderr      => \$stderr_string,
);

close(STDIN);
open( STDIN, '<&', $saved_stdin ) or die "cannot restore STDIN: $!\n";
chdir($cwd) or die "cannot chdir back to '$cwd': $!\n";

ok( !$err, 'perltidy ran without errors' )
  or diag("stderr: $stderr_string");
like( $output, qr/\$from_stdin = 2;/, "'-' is read from STDIN" );
