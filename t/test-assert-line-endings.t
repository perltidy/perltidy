# Test that --assert-tidy and --assert-untidy, and the modification time
# kept by -b for an unchanged file, compare the output with the input as
# read: changes in line endings and in the final newline count (git #230).
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

my $tidy_lf   = "my \$x = 1;\nprint \$x;\n";
my $tidy_crlf = "my \$x = 1;\r\nprint \$x;\r\n";
my $tidy_nonl = "my \$x = 1;\nprint \$x;";
my $mixed     = "my \$x = 1;\r\nprint \$x;\n";
my $tidy_cr   = "my \$x = 1;\rprint \$x;\r";
my $cr_blank  = "my \$x = 1;\rprint \$x;\r\r";
my $cr_lf     = "my \$x = 1;\rprint \$x;\n";
my $untidy_1  = "my   \$x=1;\nprint \$x;\n";

# [ name, source, parameters, expected assertion failure ]
my @assert_cases = (
    [ 'CRLF converted to LF',    $tidy_crlf, '-ast',          1 ],
    [ 'CRLF preserved',          $tidy_crlf, '-ast -ple',     0 ],
    [ 'LF converted to CRLF',    $tidy_lf,   '-ast -ole=dos', 1 ],
    [ 'no final newline kept',   $tidy_nonl, '-ast -natnl',   0 ],
    [ 'CR preserved',            $tidy_cr,   '-ast -ple',     0 ],
    [ 'CR, final empty line',    $cr_blank,  '-ast -ple',     0 ],
    [ 'CR, final LF',            $cr_lf,     '-ast -ple',     1 ],
    [ 'mixed line endings',      $mixed,     '-ast -ple',     1 ],
    [ 'untidy outside range',    $untidy_1,  '-ast -lrt=2:2', 0 ],
    [ 'untidy: output equals',   $tidy_lf,   '-asu',          1 ],
    [ 'untidy: endings changed', $tidy_crlf, '-asu',          0 ],
);

plan tests => @assert_cases + 6;

foreach my $case (@assert_cases) {
    my ( $name, $source, $argv, $expect_failure ) = @{$case};
    my ( $output, $stderr_string, $errorfile_string );
    Perl::Tidy::perltidy(
        argv        => "-npro -nmem $argv",
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    my $messages = join q{}, grep { defined } $stderr_string, $errorfile_string;
    my $failure  = $messages =~ /assertion failure/ ? 1 : 0;
    is( $failure, $expect_failure, "$argv: $name" );
}

# -b writes the expected line endings, and keeps the modification time only
# if the file is unchanged.  The file is read as it is, even on Windows.
my $dir = tempdir( CLEANUP => 1 );
my $old = 946684800;                 # 2000-01-01
foreach my $case (
    [ 'CRLF converted to LF', $tidy_crlf, q{},      $tidy_lf,   1 ],
    [ 'CRLF preserved',       $tidy_crlf, '-ple',   $tidy_crlf, 0 ],
    [ 'no final newline',     $tidy_nonl, '-natnl', $tidy_nonl, 0 ],
  )
{
    my ( $name, $source, $argv, $expect, $expect_new_time ) = @{$case};
    my $file = "$dir/test.pl";
    open( my $fh, '>', $file ) or die "cannot write '$file': $!\n";
    binmode($fh);
    print {$fh} $source;
    close($fh)                 or die "cannot close '$file': $!\n";
    utime( $old, $old, $file ) or die "cannot set time of '$file': $!\n";
    my $stderr_string;
    Perl::Tidy::perltidy(
        argv   => [ '-npro', '-nmem', '-b', '-bext=/', $argv || (), $file ],
        stderr => \$stderr_string,
    );
    open( $fh, '<', $file ) or die "cannot read '$file': $!\n";
    binmode($fh);
    my $output = do { local $/ = undef; <$fh> };
    close($fh);
    my $new_time = ( stat($file) )[9] != $old ? 1 : 0;
    my $options  = join q{ }, grep { length } '-b', $argv;
    is( $output,   $expect,          "$options: $name: output" );
    is( $new_time, $expect_new_time, "$options: $name: modification time" );
}
