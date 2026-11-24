# Test that input from stdin ('-') is read from STDIN itself.
# perltidy used to read it with <>, which reads the magic ARGV handle:
# that opened the other file names of the command line with 2-argument
# open, so a file name like ' cmd|' was run as a shell command.
use strict;
use warnings;
use Cwd qw( getcwd );
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

plan tests => 4;

my $cwd = getcwd();
my $dir = tempdir( CLEANUP => 1 );
chdir($dir) or die "cannot chdir to '$dir': $!\n";

sub write_file {
    my ( $name, $text ) = @_;
    open( my $fh, '>', $name ) or die "cannot write '$name': $!\n";
    print {$fh} $text;
    close($fh) or die "cannot close '$name': $!\n";
    return;
}

# A file named '-' must not be read either: '-' means standard input
write_file( '-',    "my \$from_dash_file=0;\n" );
write_file( 'a.pl', "my \$from_a_pl=1;\n" );

# Replace STDIN with an in-memory file
my $stdin_text = "my \$from_stdin=2;\n";
open( my $saved_stdin, '<&', \*STDIN ) or die "cannot dup STDIN: $!\n";
close(STDIN);
open( STDIN, '<', \$stdin_text ) or die "cannot reopen STDIN: $!\n";

my $output;
my $stderr_string;
my $err = Perl::Tidy::perltidy(
    argv        => [ '-npro', '-se', 'a.pl', '-' ],
    destination => \$output,
    stderr      => \$stderr_string,
);

close(STDIN);
open( STDIN, '<&', $saved_stdin ) or die "cannot restore STDIN: $!\n";
chdir($cwd) or die "cannot chdir back to '$cwd': $!\n";

ok( !$err, 'perltidy ran without errors' )
  or diag("stderr: $stderr_string");
like( $output, qr/\$from_stdin = 2;/, "'-' is read from STDIN" );
unlike( $output, qr/\$from_a_pl/, "'-' does not read the other files" );
unlike( $output, qr/\$from_dash_file/, "'-' does not read a file named '-'" );
