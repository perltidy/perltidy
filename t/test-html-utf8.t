# Test that the html output of a decoded (utf8) input is written in UTF-8:
# the characters which are not replaced by entities (all of them with -nhent
# or without HTML::Entities, and sub names in the table of contents) were
# written as Latin-1 bytes, or as UTF-8 with 'Wide character' warnings.
# File names are decoded for this output, not encoded twice.
use strict;
use warnings;
use Encode     ();
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

my $dir = tempdir( CLEANUP => 1 );

# A file name with non-ASCII characters is not tested on Windows
my @names = ('input.pl');
if ( $^O !~ /^(?:MSWin32|cygwin|msys)$/ ) {
    push @names, "caf\xc3\xa9.pl";
}

my @cases = (
    [qw( -html -nhent )], [qw( -html -nhent -pre )], [qw( -html -nhent -frm )],
    [qw( -html -frm )],   [qw( -html )],
);

# The file name is not in the output of -pre
my $cases_with_name = grep { "@{$_}" !~ /-pre/ } @cases;
plan tests => 3 * @names * @cases + ( @names - 1 ) * $cases_with_name;

my $source = "my \$s = \"caf\xc3\xa9\";    # \xe2\x82\xac\n"
  . "sub na\xc3\xafve { return 1 }\n";

# The html files in $dir (glob would read the backslashes of a Windows path
# as escapes)
sub html_files {
    opendir( my $dh, $dir ) or die "cannot read '$dir': $!\n";
    my @files = map { "$dir/$_" } sort grep { /\.html$/ } readdir($dh);
    closedir($dh);
    return @files;
} ## end sub html_files

sub slurp_bytes {
    my ($file) = @_;
    open( my $fh, '<', $file ) or return;
    binmode $fh;
    local $/ = undef;
    my $bytes = <$fh>;
    close($fh);
    return $bytes;
} ## end sub slurp_bytes

foreach my $name (@names) {
    my $file = "$dir/$name";
    open( my $fh, '>', $file ) or die "cannot write '$file': $!\n";
    binmode $fh;
    print {$fh} $source;
    close($fh) or die "cannot close '$file': $!\n";

    foreach my $case (@cases) {
        my @opts = @{$case};
        unlink( html_files() );
        my @warnings;
        local $SIG{__WARN__} = sub { push @warnings, @_ };
        my $stderr_string = q{};
        my $err           = Perl::Tidy::perltidy(
            argv   => [ '-npro', @opts, $file ],
            stderr => \$stderr_string,
        );
        my @html_files = html_files();
        my @invalid;
        my $all_text = q{};

        foreach my $html_file (@html_files) {
            my $bytes = slurp_bytes($html_file);
            my $text;
            if (
                !defined($bytes)
                || !eval {
                    $text = Encode::decode( 'UTF-8', $bytes,
                        Encode::FB_CROAK | Encode::LEAVE_SRC );
                    1;
                }
              )
            {
                push @invalid, $html_file;
                next;
            }
            $all_text .= $text;
        }
        my $label = "$name @opts";
        ok(
            !$err && @html_files && !@invalid && !@warnings,
            "$label: valid UTF-8, without warnings"
          )
          or diag( "error flag: $err; files: @html_files; invalid: @invalid;"
              . " warnings: @warnings; stderr: $stderr_string" );

        my $e_acute = qr/(?:\x{e9}|&eacute;)/;
        like( $all_text, qr/caf$e_acute&quot;/,     "$label: code" );
        like( $all_text, qr/na(?:\x{ef}|&iuml;)ve/, "$label: sub name" );
        if ( $name ne 'input.pl' && "@opts" !~ /-pre/ ) {
            like( $all_text, qr/caf$e_acute\.pl/, "$label: file name" );
        }
    }
}
